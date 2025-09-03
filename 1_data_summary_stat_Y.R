# -------------------- 5) MODEL-FREE EVIDENCE: stats + boxplots --------------------
# 要求：对 Trump / Kamala / Both；按 misinfo_group 比较 Likes & Retweets
# 输出：均值/中位数表 + 箱线图（Likes, Retweets）
df_norm <- df_norm %>%
  mutate(
    primary_category = case_when(
      misinformation == 1 ~ "misinformation",
      disinformation == 1 ~ "disinformation",
      misleading     == 1 ~ "misleading",
      exaggeration   == 1 ~ "exaggeration",
      opinion        == 1 ~ "opinion",
      TRUE               ~ "other"
    ),
    # Misinfo flag: any of the 3 categories
    is_misinfo = as.integer((misinformation==1) | (disinformation==1) | (misleading==1)),
    misinfo_group = if_else(is_misinfo==1, "Misinformation (3 cats)", "No Misinformation")
  )

t_norm <- df_norm[df_norm$user_id=="Donald Trump",]
k_norm <- df_norm[df_norm$user_id=="Harris Kamala",]

summarize_engagement <- function(data, label) {
  data %>%
    group_by(misinfo_group) %>%
    summarise(
      n = n(),
      mean_likes = mean(like, na.rm = TRUE),
      median_likes = median(like, na.rm = TRUE),
      mean_retweets = mean(retweet, na.rm = TRUE),
      median_retweets = median(retweet, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(sample = label)
}

stats_t <- summarize_engagement(t_norm, "Trump")
stats_k <- summarize_engagement(k_norm, "Kamala")
stats_b <- summarize_engagement(df_norm, "Both")

stats_all <- bind_rows(stats_t, stats_k, stats_b) %>%
  select(sample, misinfo_group, n, mean_likes, median_likes, mean_retweets, median_retweets) %>%
  arrange(sample, misinfo_group)

message("=== Model-free stats: mean/median of likes & retweets by Misinfo vs No-Misinfo ===")
print(stats_all)

# -------------------- 2) PLOTS: boxplots for Likes & Retweets --------------------
# 需求：Trump / Kamala / Both 各自画一张 Likes 的箱线图 & 一张 Retweets 的箱线图
# 横轴：misinfo_group（“Misinformation (3 cats)” vs “No Misinformation”）

t_norm <- t_norm %>%
  mutate(likes = like/1000, retweets = retweet/1000)
k_norm <- k_norm %>%
  mutate(likes = like/100, retweets = retweet/100)

# 2) Standardize group labels and order
rename_groups <- function(df) {
  df %>%
    mutate(
      misinfo_group = case_when(
        misinfo_group %in% c("Misinfo (3 cats)", "Misinfo (general)",
                             "Misinformation (3 cats)", "Misinformation", "Misinfo") ~
          "Misinformation (General)",
        misinfo_group %in% c("No Misinfo", "No-Misinfo", "No Misinformation",
                             "Factual/Other", "Other") ~
          "No Misinformation",
        TRUE ~ as.character(misinfo_group)
      ),
      misinfo_group = factor(misinfo_group,
                             levels = c("Misinformation (General)", "No Misinformation"))
    )
}
t_norm <- rename_groups(t_norm)
k_norm <- rename_groups(k_norm)

# 3) Plot function with custom colors and labels
plot_box <- function(data, label, yvar = c("likes","retweets")) {
  yvar <- match.arg(yvar)
  ylab <- ifelse(yvar == "likes", "Likes (×1,000)", "Retweets (×1,000)")
  ggplot(data, aes(x = misinfo_group, y = .data[[yvar]], fill = misinfo_group)) +
    geom_boxplot(outlier.alpha = 0.4, color = "grey30") +
    scale_fill_manual(values = c("Misinformation (General)" = "#F7B2B0",   # light red
                                 "No Misinformation"        = "#C7E9C0")) + # light green
    labs(
      title = paste0(label, " — ", str_to_title(yvar),
                     " by Misinformation (General) vs No Misinformation"),
      x = NULL,
      y = ylab
    ) +
    theme_minimal(base_size = 12) +
    theme(
      legend.position = "none",
      plot.title = element_text(face = "bold"),
      panel.grid.minor = element_blank(),
      axis.text.x = element_text(size = 11)
    )
}

# 4) Make the plots
p_likes_t <- plot_box(t_norm, "Trump", "likes")
p_rts_t   <- plot_box(t_norm, "Trump", "retweets")
p_likes_k <- plot_box(k_norm, "Kamala", "likes")
p_rts_k   <- plot_box(k_norm, "Kamala", "retweets")

library(cowplot)
 
combined_plot <- plot_grid(
  p_likes_t, p_rts_t, p_likes_k,
  p_rts_k,  p_likes_b, p_rts_b,
  ncol = 3, nrow = 2, align = "hv"
)
##############################################################################


library(dplyr)
library(ggplot2)
library(stringr)
library(forcats)

# 1) Scale (your lines kept as-is)
t_norm <- t_norm %>%
  mutate(likes = like/1000, retweets = retweet/1000)
k_norm <- k_norm %>%
  mutate(likes = like/100,  retweets = retweet/100)

# 2) Standardize group labels and order
rename_groups <- function(df) {
  df %>%
    mutate(
      misinfo_group = case_when(
        misinfo_group %in% c("Misinfo (3 cats)", "Misinfo (general)",
                             "Misinformation (3 cats)", "Misinformation", "Misinfo") ~
          "Misinformation (General)",
        misinfo_group %in% c("No Misinfo", "No-Misinfo", "No Misinformation",
                             "Factual/Other", "Other") ~
          "No Misinformation",
        TRUE ~ as.character(misinfo_group)
      ),
      misinfo_group = factor(misinfo_group,
                             levels = c("Misinformation (General)", "No Misinformation"))
    )
}
t_norm <- rename_groups(t_norm)
k_norm <- rename_groups(k_norm)

# 3) Helper: p-value formatter
fmt_p <- function(p) ifelse(is.na(p), "p = NA",
                            ifelse(p < 0.001, "p < 0.001", paste0("p = ", sprintf("%.3f", p))))

# 4) Plot function: adds vertical median-diff line + p-value label
plot_box <- function(data, label, yvar = c("likes","retweets"), test = c("wilcox","t")) {
  yvar <- match.arg(yvar)
  test <- match.arg(test)
  
  # unit label depends on which dataset you pass (we use 'label' to switch)
  unit_tag <- if (tolower(label) == "kamala") "(×100)" else "(×1,000)"
  ylab <- ifelse(yvar == "likes", paste("Likes", unit_tag), paste("Retweets", unit_tag))
  
  # medians by group
  df2 <- data %>% filter(!is.na(.data[[yvar]]), !is.na(misinfo_group)) %>% droplevels()
  med_df <- df2 %>%
    group_by(misinfo_group) %>%
    summarise(med = median(.data[[yvar]], na.rm = TRUE), .groups = "drop")
  m_mis  <- med_df$med[med_df$misinfo_group == "Misinformation (General)"]
  m_nom  <- med_df$med[med_df$misinfo_group == "No Misinformation"]
  
  # p-value (two-sided)
  g_mis <- df2 %>% filter(misinfo_group == "Misinformation (General)") %>% pull({{ yvar }})
  g_nom <- df2 %>% filter(misinfo_group == "No Misinformation")        %>% pull({{ yvar }})
  pval <- tryCatch({
    if (test == "wilcox") wilcox.test(g_mis, g_nom)$p.value else t.test(g_mis, g_nom)$p.value
  }, error = function(e) NA_real_)
  
  # positioning for the annotation line + text
  yrng <- range(df2[[yvar]], na.rm = TRUE)
  y_low  <- min(m_mis, m_nom)
  y_high <- max(m_mis, m_nom)
  x_mid  <- 1.5
  y_text <- y_high + 0.04 * diff(yrng)  # a bit above the higher median
  
  ggplot(df2, aes(x = misinfo_group, y = .data[[yvar]], fill = misinfo_group)) +
    geom_boxplot(outlier.alpha = 0.4, color = "grey30") +
    # Difference between medians: vertical line at x=1.5
    annotate("segment", x = x_mid, xend = x_mid, y = y_low, yend = y_high,
             colour = "black", linewidth = 0.6) +
    # p-value label
    annotate("text", x = x_mid, y = y_text, label = fmt_p(pval), size = 3.6) +
    scale_fill_manual(values = c("Misinformation (General)" = "#F7B2B0",   # light red
                                 "No Misinformation"        = "#C7E9C0")) + # light green
    labs(
      title = paste0(label, " — ", str_to_title(yvar),
                     " by Misinformation (General) vs No Misinformation"),
      x = NULL,
      y = ylab
    ) +
    theme_minimal(base_size = 12) +
    theme(
      legend.position = "none",
      plot.title = element_text(face = "bold"),
      panel.grid.minor = element_blank(),
      axis.text.x = element_text(size = 11)
    )
}

# 5) Make plots
p_likes_t <- plot_box(t_norm, "Trump",  "likes")     # units ×1,000
p_rts_t   <- plot_box(t_norm, "Trump",  "retweets")  # units ×1,000
p_likes_k <- plot_box(k_norm, "Kamala", "likes")     # units ×100
p_rts_k   <- plot_box(k_norm, "Kamala", "retweets")  # units ×100


library(cowplot)

plot_grid(
  p_likes_t, p_likes_k,
  p_rts_t,   p_rts_k,
  ncol = 2, nrow = 2, align = "hv"
)

###########################################################################


library(dplyr)
library(ggplot2)
library(stringr)
library(forcats)
library(scales)

# --- assumes you've already done your scaling & renaming above ---

fmt_p <- function(p) ifelse(is.na(p), "p = NA",
                            ifelse(p < 0.001, "p < 0.001", paste0("p = ", sprintf("%.3f", p))))

plot_box_enhanced <- function(data, label, yvar = c("likes","retweets"),
                              cap_q = 0.99, show_log = FALSE) {
  yvar <- match.arg(yvar)
  unit_tag <- if (tolower(label) == "kamala") "(×100)" else "(×1,000)"
  ylab <- ifelse(yvar == "likes", paste("Likes", unit_tag), paste("Retweets", unit_tag))
  
  df2 <- data %>% filter(!is.na(.data[[yvar]]), !is.na(misinfo_group)) %>% droplevels()
  
  # medians & counts
  med_df <- df2 %>% group_by(misinfo_group) %>%
    summarise(med = mean(.data[[yvar]]), n = n(), .groups = "drop")
  m_mis <- med_df$med[med_df$misinfo_group == "Misinformation (General)"]
  m_nom <- med_df$med[med_df$misinfo_group == "No Misinformation"]
  delta <- m_mis - m_nom
  
  # Wilcoxon p-value
  g_mis <- df2 %>% filter(misinfo_group == "Misinformation (General)") %>% pull({{ yvar }})
  g_nom <- df2 %>% filter(misinfo_group == "No Misinformation")        %>% pull({{ yvar }})
  pval <- tryCatch(wilcox.test(g_mis, g_nom)$p.value, error = function(e) NA_real_)
  
  # cap top for readability (view only)
  y_upper <- quantile(df2[[yvar]], probs = cap_q, na.rm = TRUE)
  y_lower <- min(df2[[yvar]], na.rm = TRUE)
  y_brace <- y_upper * 0.95
  txt <- sprintf("\u0394 mean = %.2f, %s", delta, fmt_p(pval))
  
  p <- ggplot(df2, aes(x = misinfo_group, y = .data[[yvar]], fill = misinfo_group)) +
    geom_boxplot(notch = FALSE, outlier.alpha = 0.25, color = "grey30") +
    # Horizontal bracket and ticks
    annotate("segment", x = 1, xend = 2, y = y_brace, yend = y_brace, size = 0.5) +
    annotate("segment", x = 1, xend = 1, y = y_brace, yend = y_brace - 0.02*y_upper, size = 0.5) +
    annotate("segment", x = 2, xend = 2, y = y_brace, yend = y_brace - 0.02*y_upper, size = 0.5) +
    annotate("text", x = 1.5, y = y_brace + 0.03*y_upper, label = txt, size = 3.6) +
    # n labels near the top of each box
    geom_text(data = med_df, aes(x = misinfo_group, y = y_upper * 0.88,
                                 label = paste0("n=", n)),
              inherit.aes = FALSE, size = 3.4) +
    scale_fill_manual(values = c("Misinformation (General)" = "#F7B2B0",
                                 "No Misinformation"        = "#C7E9C0")) +
    labs(title = paste0(label, " — ", str_to_title(yvar),
                        ""),
         x = NULL, y = ylab) +
    theme_minimal(base_size = 12) +
    theme(legend.position = "none",
          plot.title = element_text(face = "bold"),
          panel.grid.minor = element_blank(),
          axis.text.x = element_text(size = 11)) +
    coord_cartesian(ylim = c(y_lower, y_upper * 1.08), clip = "off")
  
  if (show_log) {
    p <- p + scale_y_continuous(trans = "log10",
                                labels = label_number(accuracy = 0.1))
  }
  p
}

# Make the 4 panels (same scaling you already applied earlier)
p_likes_t <- plot_box_enhanced(t_norm, "Trump",  "likes")     # ×1,000
p_rts_t   <- plot_box_enhanced(t_norm, "Trump",  "retweets")  # ×1,000
p_likes_k <- plot_box_enhanced(k_norm, "Kamala", "likes")     # ×100
p_rts_k   <- plot_box_enhanced(k_norm, "Kamala", "retweets")  # ×100


plot_grid(
  p_likes_t, p_likes_k,
# p_rts_t,   p_rts_k,
  ncol = 2, nrow = 1, align = "hv"
)


plot_grid(
  p_rts_t,   p_rts_k,
  ncol = 2, nrow = 1, align = "hv"
)
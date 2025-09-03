library(dplyr)
library(tidyr)
library(stringr)
library(ggplot2)
library(purrr)
library(readr)


required_dummies <- c("misinformation","disinformation","misleading","exaggeration","opinion", "fact")
has_dummies <- all(required_dummies %in% names(df))
has_category <- "category" %in% names(df)

stopifnot("df must have candidate, likes, retweets" = all(c("user_id","like","retweet") %in% names(df)))
stopifnot("df$candidate must be Trump/Kamala" = all(df$user_id %in% c("Donald Trump","Harris Kamala")))

# Define the 3 misinfo categories the PI指的“三类”
misinfo_three <- c("misinformation","disinformation","misleading")

df_norm <- df %>%
  mutate(
    # Build per-category dummy columns (if you only have 'category', create dummies)
    across(.cols = everything(), .fns = ~ ., .names = "{.col}")  # no-op, keeps df pipes readable
  )

if (!has_dummies & has_category) {
  # make dummies from 'category'
  df_norm <- df_norm %>%
    mutate(category = tolower(category)) %>%
    mutate(
      misinformation = as.integer(category == "misinformation"),
      disinformation = as.integer(category == "disinformation"),
      misleading     = as.integer(category == "misleading"),
      exaggeration   = as.integer(category == "exaggeration"),
      opinion        = as.integer(category == "opinion")
    )
} else if (!has_dummies & !has_category) {
  stop("Provide either dummy columns (misinformation/disinformation/misleading/exaggeration/opinion) OR a 'category' column.")
}

# Primary category assignment with a fixed priority
# Priority: misinformation > disinformation > misleading > exaggeration > opinion > other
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
    misinfo_group = if_else(is_misinfo==1, "Misinformation (general)", "No Misinformation")
  )

# -------------------- 3) FULL-SAMPLE CLASSIFICATION TABLE --------------------
# 要求：sum等于样本总量；清楚显示“5类之外(other)”数量
N_total <- nrow(df_norm)

tab_full <- df_norm %>%
  count(primary_category, name = "n") %>%
  mutate(share = n / sum(n)) %>%
  arrange(desc(n))

stopifnot("Classification table must sum to dataset size" = sum(tab_full$n) == N_total)

# 额外表：把“三类误导”合并为 Misinfo vs No-misinfo（便于后续核对）
tab_misinfo_vs_rest <- df_norm %>%
  count(misinfo_group, name = "n") %>%
  mutate(share = n / sum(n))

# 可打印核对
message("=== FULL SAMPLE SIZE ===")
print(N_total)
message("=== Full Classification (primary_category) ===")
print(tab_full)
message("=== Misinfo vs No-Misinfo ===")
print(tab_misinfo_vs_rest)

# -------------------- 4) SUBSAMPLES: Trump (t), Kamala (k), Both (full) --------------------
t <- df_norm %>% filter(user_id == "Donald Trump")
k <- df_norm %>% filter(user_id == "Harris Kamala")
both <- df_norm  # full sample
 
# 校验：子样本合计应回到全样本
stopifnot(nrow(t) + nrow(k) == N_total)

#######
sub_1 <- subset(df, retweeted == FALSE & replied_to == FALSE) #1760

N_total <- nrow(df)
N_original <- nrow(sub_1)
N_nonoriginal <- N_total - N_original

# Quick table
tab_origin <- data.frame(
  Type = c("Original tweets", "Retweeted / Replied"),
  Count = c(N_original, N_nonoriginal),
  Share = c(100 * N_original/N_total,
            100 * N_nonoriginal/N_total)
)
tab_origin

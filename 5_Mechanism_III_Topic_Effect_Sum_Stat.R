library(dplyr)
library(tidyr)
library(stringr)
library(ggplot2)
library(scales)

############# Misinformation in General Summary Stat ############


topic_cols  <- c("pluralist_values", "disagreement", "republican", "democratic", "health_exp", "public_assist", 
                 "immigration_boarder", "abortion", "LGBTQ", "international_relation", "domestic_crime", 
                 "inflation_live_exp", "religion", "unemployment", "income_tax", "middle_class", 
                 "state_name", "competitor_name", "supporter_name")

# --- 2) Denormalize to long: one row per tweet-topic ---
df_topics <- sub_1 %>%
  mutate(tweet_id = row_number()) %>%                    
  pivot_longer(all_of(topic_cols),
               names_to = "topic",
               values_to = "in_topic") %>%
  filter(in_topic == 1)

# --- 3) Totals per topic (denominator for percentages) ---
topic_totals <- df_topics %>%
  count(topic, name = "n_total")

# --- 4) Count labeled tweets per topic (only misinformation_general3) ---
topic_labels <- df_topics %>%
  group_by(topic) %>%
  summarise(n_label = sum(misinformation_general3 == 1, na.rm = TRUE), .groups = "drop") %>%
  mutate(label = "Misinformation (general)")

# --- 5) Combine and compute percentages ---
summary_by_topic <- topic_labels %>%
  left_join(topic_totals, by = "topic") %>%
  mutate(pct = n_label / n_total) %>%
  mutate(topic_clean = str_to_title(str_remove(topic, "^topic_"))) %>%
  group_by(topic) %>%
  mutate(topic_lab = paste0(first(topic_clean), " (N=", first(n_total), ")")) %>%
  ungroup()

topic_names <- c(
  "pluralist_values"  = "Pluralist Values", 
  "disagreement"  = "Disagreement",
  "republican" = "Republican", 
  "democratic" = "Democratic", 
  "health_exp" = "Health Expenditures", 
  "public_assist" = "Public Aid Programs", 
  "immigration_boarder" = "Immigration & Boarder", 
  "abortion" = "Abortion",              
  "LGBTQ" = "LGBTQ", 
  "international_relation" = "International Issues", 
  "domestic_crime" = "Domestic Crimes", 
  "inflation_live_exp" = "Inflation Issues", 
  "religion" = "Religion", 
  "unemployment" = "Unemployment", 
  "income_tax" = "Income Tax", 
  "middle_class" = "Middle Class Problems",          
  "state_name" = "States", 
  "competitor_name" = "Competitors", 
  "supporter_name" = "Supporters"
)

summary_by_topic <- summary_by_topic %>%
  mutate(
    topic_nice = coalesce(topic_names[topic], str_to_title(gsub("_", " ", topic))),
    axis_lab   = paste0(topic_nice, " (N=", n_total, ")")
  )

# --- 6) Plot ---
ggplot(summary_by_topic,
       aes(x = reorder(axis_lab, pct),
           y = pct, fill = label)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = percent(pct, accuracy = 0.1)),
            vjust = -0.2, size = 3) +
  coord_flip() +
  scale_fill_manual(values = c("Misinformation (general)" = "#66c2a5")) +
  labs(title = "Share of Misinformation (general) by Topic",
       subtitle = "",
       x = "Topic (N = tweets in topic)",
       y = "Percent of tweets",
       fill = "Label") +
  guides(fill = "none") + 
  theme_minimal() +
  theme(panel.grid.minor = element_blank())

###############################################################################

library(dplyr)
library(tidyr)
library(stringr)
library(scales)
library(ggplot2)

# --- 1) Denormalize to long: one row per tweet-topic (keeps all other cols incl. `candidate`) ---
sub_1 <- sub_1 %>%
  mutate(candidate_2 = case_when(
    user_id == "Donald Trump"  ~ "Trump",
    user_id == "Harris Kamala" ~ "Kamala",
    TRUE                      ~ NA_character_
  ))

# --- 2) Denormalize to long: one row per tweet-topic (keeps all other cols incl. `candidate`) ---
  df_topics <- sub_1 %>%
    mutate(tweet_id = row_number()) %>%
    pivot_longer(all_of(topic_cols),
                 names_to = "topic",
                 values_to = "in_topic") %>%
    filter(in_topic == 1)
  
  # (Optional) make sure candidate labels look nice
  # Expecting values like "Trump" / "Kamala"
  df_topics <- df_topics %>%
    mutate(candidate_2 = as.character(candidate_2))
  
  # --- Totals & labels: overall and by candidate ---
  # Overall totals/labels per topic
  overall <- df_topics %>%
    group_by(topic) %>%
    summarise(
      n_total   = n(),
      n_label   = sum(misinformation_general3 == 1, na.rm = TRUE),
      pct_total = n_label / n_total,
      .groups = "drop"
    )
  
  # By-candidate totals/labels per topic
  by_cand <- df_topics %>%
    group_by(topic, candidate_2) %>%
    summarise(
      n_total_cand = n(),
      n_label_cand = sum(misinformation_general3 == 1, na.rm = TRUE),
      pct_cand     = n_label_cand / n_total_cand,
      .groups = "drop"
    ) %>%
    select(topic, candidate_2, pct_cand) %>%
    # put candidate shares into separate columns
    pivot_wider(names_from = candidate_2, values_from = pct_cand, names_prefix = "pct_")
  
  # --- Join and prettify topic names ---
  summary_by_topic <- overall %>%
    left_join(by_cand, by = "topic") %>%
    mutate(
      topic_nice = coalesce(topic_names[topic], str_to_title(gsub("_", " ", topic))),
      # format percentages; show em dash if NA (no tweets by that candidate on this topic)
      pct_total_lab  = percent(pct_total, accuracy = 0.1),
      pct_trump_lab  = ifelse(is.na(pct_Trump), "—", percent(pct_Trump, accuracy = 0.1)),
      pct_kamala_lab = ifelse(is.na(pct_Kamala), "—", percent(pct_Kamala, accuracy = 0.1)),
      axis_lab = paste0(
        topic_nice, " (", pct_total_lab, "); ",
        "Trump ", pct_trump_lab, ", Kamala ", pct_kamala_lab
      )
    )
  
  # --- Plot: bar is TOTAL share; label shows Trump/Kamala shares too ---
  ggplot(summary_by_topic,
         aes(x = reorder(axis_lab, pct_total),
             y = pct_total)) +
    geom_col(width = 0.7, fill = "#66c2a5") +
    geom_text(aes(label = percent(pct_total, accuracy = 0.1)),
              vjust = -0.2, size = 3) +
    coord_flip() +
    labs(title = "Share of Misinformation (general) by Topic",
         subtitle = "Axis labels show Total; Trump; Kamala shares",
         x = "Topic (Total; Trump; Kamala)",
         y = "Percent of tweets") +
    theme_minimal() +
    theme(panel.grid.minor = element_blank())
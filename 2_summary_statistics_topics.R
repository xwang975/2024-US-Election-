

### Summary Stat between misinformation, disinformation... and Different Topics

library(dplyr)
library(tidyr)
library(stringr)
library(ggplot2)
library(scales)

# --- 1) Identify columns ---
label_cols  <- c("misinformation", "disinformation", "misleading", "exaggeration", "opinion")  # extend if needed
topic_cols  <- c("pluralist_values", "disagreement", "republican", "democratic", "health_exp", "public_assist", "immigration_boarder", "abortion",              
                  "LGBTQ", "international_relation", "domestic_crime", "inflation_live_exp", "religion", "unemployment", "income_tax", "middle_class",          
                  "state_name", "competitor_name", "supporter_name")

# --- 2) Denormalize to long: one row per tweet-topic ---
df_topics <- df %>%
  mutate(tweet_id = row_number()) %>%                    # ensure an id
  pivot_longer(all_of(topic_cols),
               names_to = "topic",
               values_to = "in_topic") %>%
  filter(in_topic == 1)

# --- 3) Totals per topic (denominator for percentages) ---
topic_totals <- df_topics %>%
  count(topic, name = "n_total")

# --- 4) Count labeled tweets per topic for each label type ---
topic_labels <- df_topics %>%
  pivot_longer(all_of(label_cols),
               names_to = "label",
               values_to = "is_label") %>%
  group_by(topic, label) %>%
  summarise(n_label = sum(is_label == 1, na.rm = TRUE), .groups = "drop")

# --- 5) Combine and compute percentages ---
summary_by_topic <- topic_labels %>%
  left_join(topic_totals, by = "topic") %>%
  mutate(pct = n_label / n_total) %>%
  # nicer labels
  mutate(topic_clean = str_to_title(str_remove(topic, "^topic_"))) %>%
  group_by(topic) %>%
  mutate(topic_lab = paste0(first(topic_clean), " (N=", first(n_total), ")")) %>%
  ungroup() %>%
  mutate(label = recode(label,
                        misinformation = "Misinformation",
                        disinformation = "Disinformation",
                        misleading = "Misleading",
                        exaggeration = "Exaggeration",
                        opinion = "Opinion"))

topic_names <- c(
  "pluralist_values"  = "Abortion", 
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
    # use lookup if provided; else Title Case the snake_case fallback
    topic_nice = coalesce(topic_names[topic],
                          str_to_title(gsub("_", " ", topic))),
    axis_lab   = paste0(topic_nice, " (N=", n_total, ")")
  )

# 6) Plot — rank by MISINFORMATION % directly in aes()
ggplot(
  summary_by_topic,
  aes(x = reorder(axis_lab, ifelse(label == "Misinformation", pct, NA), na.rm = TRUE),
      y = pct, fill = label)
) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_text(aes(label = percent(pct, accuracy = 0.1)),
            position = position_dodge(width = 0.8), vjust = -0.2, size = 3) +
  coord_flip() +
  scale_fill_manual(values = c("Misinformation" = "#4E79A7",
                               "Disinformation" = "#E15759",
                               "Misleading" = "#F28E2B",
                               "Exaggeration" =   "#59A14F",
                               "Opinion" = "grey60")) +
  labs(title = "Share of Misinformation vs. Disinformation by Topic",
       subtitle = "Percent = (# labeled) / (N tweets in topic). N shown in axis labels.",
       x = "Topic (N = tweets in topic)",
       y = "Percent of tweets",
       fill = "Label type") +
  theme_minimal() +
  theme(panel.grid.minor = element_blank())

############################################################################
###### 


############### 
#df$log_retweet <- log(df$retweet + 1)

df_topics <- df %>%
  mutate(tweet_id = row_number()) %>%
  pivot_longer(all_of(topic_cols), names_to = "topic", values_to = "in_topic") %>%
  filter(in_topic == 1)


# --- 2) Total tweets per topic & total retweets ---
topic_retweets <- df_topics %>%
  group_by(topic) %>%
  summarise(
    n_total = n(),
    total_retweets = sum(retweet, na.rm = TRUE),
    avg_retweets   = mean(retweet, na.rm = TRUE),
    .groups = "drop"
  )

# --- 3) Pretty topic names ---
topic_names <- c(
  "pluralist_values"      = "Pluralist Values",
  "disagreement"          = "Disagreement",
  "republican"            = "Republican Party",
  "democratic"            = "Democratic Party",
  "health_exp"            = "Healthcare Expenditure",
  "public_assist"         = "Public Assistance",
  "immigration_boarder"   = "Immigration & Border",
  "abortion"              = "Abortion",
  "LGBTQ"                 = "LGBTQ+",
  "international_relation"= "International Relations",
  "domestic_crime"        = "Domestic Crime",
  "inflation_live_exp"    = "Inflation & Living Costs",
  "religion"              = "Religion",
  "unemployment"          = "Unemployment",
  "income_tax"            = "Income Tax",
  "middle_class"          = "Middle Class",
  "state_name"            = "States",
  "competitor_name"       = "Competitors",
  "supporter_name"        = "Supporters"
)

topic_retweets <- topic_retweets %>%
  mutate(
    topic_nice = coalesce(topic_names[topic],
                          str_to_title(gsub("_", " ", topic))),
    axis_lab   = paste0(topic_nice, " (N=", n_total, ")")
  )

# --- 4) Plot: Topics ranked by average retweets ---
g_1 <- ggplot(topic_retweets,
              aes(x = reorder(axis_lab, avg_retweets), y = avg_retweets)) +
  geom_col(fill = "#4E79A7", width = 0.7) +
  geom_text(aes(label = round(avg_retweets, 1)),
            hjust = -0.1, size = 3) +
  coord_flip() +
  labs(
    title = "Average Retweets per Topic",
    subtitle = "N in parentheses shows total tweets in topic",
    x = "Topic (N = tweets in topic)",
    y = "Average retweets"
  ) +
  theme_minimal() +
  theme(panel.grid.minor = element_blank())

###############################################################################

#df$log_like <- log(df$like + 1)

df_topics <- df %>%
  mutate(tweet_id = row_number()) %>%
  pivot_longer(all_of(topic_cols), names_to = "topic", values_to = "in_topic") %>%
  filter(in_topic == 1)


# --- 2) Total tweets per topic & total retweets ---
topic_likes <- df_topics %>%
  group_by(topic) %>%
  summarise(
    n_total = n(),
    total_likes = sum(like, na.rm = TRUE),
    avg_likes   = mean(like, na.rm = TRUE),
    .groups = "drop"
  )

# --- 3) Pretty topic names ---
topic_names <- c(
  "pluralist_values"      = "Pluralist Values",
  "disagreement"          = "Disagreement",
  "republican"            = "Republican Party",
  "democratic"            = "Democratic Party",
  "health_exp"            = "Healthcare Expenditure",
  "public_assist"         = "Public Assistance",
  "immigration_boarder"   = "Immigration & Border",
  "abortion"              = "Abortion",
  "LGBTQ"                 = "LGBTQ+",
  "international_relation"= "International Relations",
  "domestic_crime"        = "Domestic Crime",
  "inflation_live_exp"    = "Inflation & Living Costs",
  "religion"              = "Religion",
  "unemployment"          = "Unemployment",
  "income_tax"            = "Income Tax",
  "middle_class"          = "Middle Class",
  "state_name"            = "States",
  "competitor_name"       = "Competitors",
  "supporter_name"        = "Supporters"
)

topic_likes <- topic_likes %>%
  mutate(
    topic_nice = coalesce(topic_names[topic],
                          str_to_title(gsub("_", " ", topic))),
    axis_lab   = paste0(topic_nice, " (N=", n_total, ")")
  )

# --- 4) Plot: Topics ranked by average retweets ---
g_2 <- ggplot(topic_likes,
              aes(x = reorder(axis_lab, avg_likes), y = avg_likes)) +
  geom_col(fill = "#59A14F", width = 0.7) +
  geom_text(aes(label = round(avg_likes, 1)),
            hjust = -0.1, size = 3) +
  coord_flip() +
  labs(
    title = "Average Likes per Topic",
    subtitle = "N in parentheses shows total tweets in topic",
    x = "Topic (N = tweets in topic)",
    y = "Average likes"
  ) +
  theme_minimal() +
  theme(panel.grid.minor = element_blank())


grid.arrange(g_1, g_2, nrow = 1, ncol = 2)



##########################################################################

### please list the top 5 retweeted tweets under immigration and boarders 
### subject, and also list its created time. 

##########################################################################
top5_immigration <- df %>%
  filter(immigration_boarder == 1) %>%       # keep only immigration & border tweets
  arrange(desc(retweet)) %>%                 # sort by retweet count (descending)
  slice_head(n = 5) %>%                       # take top 5
  select(created_time, retweet, text)         # choose columns to keep

top5_immigration

###
top5_immigration <- df %>%
  filter(immigration_boarder == 1) %>%       # keep only immigration & border tweets
  arrange(desc(like)) %>%                 # sort by retweet count (descending)
  slice_head(n = 5) %>%                       # take top 5
  select(created_time, like, text)         # choose columns to keep

top5_immigration






df$day <- format(df$created_at, "%d")     # Extracts day as "01", "02", ..., "31"
df$month <- format(df$created_at, "%m")  

df$day <- as.numeric(format(df$created_at, "%d"))
df$month <- as.numeric(format(df$created_at, "%m"))

df$ym <- format(df$created_at, "%Y-%m")
df$ymd <- format(df$created_at, "%Y-%m-%d")


# If created_time is string, parse it:
df <- df %>%
  mutate(
    created_time = ymd_hms(created_at),
    created_day = as.Date(created_at)
  )

# 1. Weekend (Saturday or Sunday)
df <- df %>%
  mutate(
    weekend = wday(created_day, label = TRUE) %in% c("Sat", "Sun")
  )

# 2. Time of day (e.g., morning, afternoon, evening, night)
df <- df %>%
  mutate(
    hour = hour(created_time),
    time_of_day = case_when(
      hour >= 5 & hour < 12 ~ "morning",
      hour >= 12 & hour < 17 ~ "afternoon",
      hour >= 17 & hour < 21 ~ "evening",
      TRUE ~ "night"
    )
  )


# 4. Voting period (example: US general election in Nov 2024)
# Define as, e.g., 2 weeks around Nov 5, 2024:
df <- df %>%
  mutate(
    voting_period = created_day >= as.Date("2024-10-05") &
      created_day <= as.Date("2024-11-05")
  )

df$weekend <- ifelse(df$weekend, 1, 0)
#sub$holiday <-ifelse(sub$holiday, 1, 0)
df$voting <- ifelse(df$voting_period,1,0)

# 5. Get tweet length
df$length <- sapply(strsplit(df$text, "\\s+"), length)



#summary stat
library(knitr)
library(kableExtra)
library(tidyr)

sub <- df
sub$candidate <- ifelse(sub$user_id == "Donald Trump",1,0)
sub$log_retweet <- log(sub$retweet + 1)
sub$log_like <- log(sub$like+1)
# deal with missing values 
sub_clean <- sub
sub_clean$mention_whom_1 <- ifelse(sub_clean$Mentions==0, 0, sub_clean$mention_whom_1)
sub_clean$mention_whom_1 <- ifelse(is.na(sub_clean$mention_whom_1), 0, sub_clean$mention_whom_1)
sub_clean$mention_whom_2 <- ifelse(sub_clean$Mentions==0, 0, sub_clean$mention_whom_2)
sub_clean$mention_whom_2 <- ifelse(is.na(sub_clean$mention_whom_2), 0, sub_clean$mention_whom_2)

missing <- sub_clean %>%
  summarise(across(everything(), ~ sum(is.na(.)))) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "missing_count") %>%
  arrange(desc(missing_count))

sub_clean$Mentions <- ifelse(is.na(sub_clean$Mentions), 0, sub_clean$Mentions)
sub_clean$video <- ifelse(is.na(sub_clean$video), 0, sub_clean$video)
sub_clean$image <- ifelse(is.na(sub_clean$image), 0, sub_clean$image)
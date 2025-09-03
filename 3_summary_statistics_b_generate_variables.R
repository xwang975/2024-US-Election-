

######### prepare for OLS ################
# Clean variables
df$candidate <- ifelse(df$user_id == "Donald Trump", 1, 0)

df$log_retweet <- log(df$retweet + 1)
df$log_like <- log(df$like+1)

df$mention_whom_1 <- ifelse(df$Mentions==0, 0, df$mention_whom_1)
df$mention_whom_1 <- ifelse(is.na(df$mention_whom_1), 0, df$mention_whom_1)
df$mention_whom_2 <- ifelse(df$Mentions==0, 0, df$mention_whom_2)
df$mention_whom_2 <- ifelse(is.na(df$mention_whom_2), 0, df$mention_whom_2)

df$Mentions <- ifelse(is.na(df$Mentions), 0, df$Mentions)
df$video <- ifelse(is.na(df$video), 0, df$video)
df$image <- ifelse(is.na(df$image), 0, df$image)


# Generate variables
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

# 3. National Holidays (US)
us_holidays <- as.Date(holidayNYSE(unique(year(df$created_day))))

df <- df %>%
  mutate(
    holiday = created_day %in% us_holidays
  )

# 4. Voting period (example: US general election in Nov 2024)
# Define as, e.g., 2 weeks around Nov 5, 2024:
df <- df %>%
  mutate(
    voting_period = created_day >= as.Date("2024-10-05") &
      created_day <= as.Date("2024-11-05")
  )

df$weekend <- ifelse(df$weekend, 1, 0)
df$holiday <-ifelse(df$holiday, 1, 0)
df$voting <- ifelse(df$voting_period,1,0)

# 5. Get tweet length
df$length <- sapply(strsplit(df$text, "\\s+"), length)

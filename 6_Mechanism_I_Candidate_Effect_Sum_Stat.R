library(dplyr)
library(lmtest)
library(sandwich)
library(modelsummary)  # For neat regression tables
library(fixest) 


## sum stat : candidate


c_plot_data <- sub_1 %>%
  group_by(misinformation_general3, candidate) %>%
  summarise(
    mean_retweet = mean(retweet, na.rm = TRUE),
    se = sd(retweet, na.rm = TRUE) / sqrt(n()),
    n = n()
  ) %>%
  ungroup()

# 2️⃣ Plot: interaction lines
blue <- c_plot_data %>% filter(candidate == 0)
slope_blue <- blue$mean_retweet[blue$misinformation_general3 == 1] - blue$mean_retweet[blue$misinformation_general3 == 0]

# 2️⃣ Get Trump’s starting point at misinformation = 0
orange <- c_plot_data %>% filter(candidate == 1)
orange_start <- orange$mean_retweet[orange$misinformation_general3 == 0]

# 3️⃣ Create dashed line: same slope as blue, starting at orange_start
dashed_line <- tibble(
  misinformation_general3 = c(0, 1),
  mean_retweet = c(
    orange_start,
    orange_start + slope_blue  # same slope, shifted intercept
  )
)

# 4️⃣ Plot it correctly: dashed line uses raw numeric x, not factor!
f_1a <- ggplot(c_plot_data, aes(
  x = factor(misinformation_general3),
  y = mean_retweet,
  group = factor(candidate),
  color = factor(candidate)
)) +
  geom_line(size = 1.2) +
  geom_point(size = 3) +
  geom_errorbar(
    aes(ymin = mean_retweet - se, ymax = mean_retweet + se),
    width = 0.1
  ) +
  geom_line(
    data = dashed_line,
    aes(x = factor(misinformation_general3), y = mean_retweet, group = 1),
    inherit.aes = FALSE,
    linetype = "dashed",
    color = "black",
    size = 1.2
  ) +
  scale_color_manual(
    values = c("0" = "#0072B2", "1" = "#D55E00"),
    labels = c("Kamala Harris", "Donald Trump")
  ) +
  labs(
    x = "Misinformation (0 = No, 1 = Yes)",
    y = "Retweets Received/Day",
    color = "Candidate"
  ) +
  theme_minimal()


c_plot_data <- sub_1 %>%
  group_by(misinformation_general3, candidate) %>%
  summarise(
    mean_like = mean(like, na.rm = TRUE),
    se = sd(like, na.rm = TRUE) / sqrt(n()),
    n = n()
  ) %>%
  ungroup()

# 2️⃣ Plot: interaction lines
blue <- c_plot_data %>% filter(candidate == 0)
slope_blue <- blue$mean_like[blue$misinformation_general3 == 1] - blue$mean_like[blue$misinformation_general3 == 0]

# 2️⃣ Get Trump’s starting point at misinformation = 0
orange <- c_plot_data %>% filter(candidate == 1)
orange_start <- orange$mean_like[orange$misinformation_general3 == 0]

# 3️⃣ Create dashed line: same slope as blue, starting at orange_start
dashed_line <- tibble(
  misinformation_general3 = c(0, 1),
  mean_like = c(
    orange_start,
    orange_start + slope_blue  # same slope, shifted intercept
  )
)

# 4️⃣ Plot it correctly: dashed line uses raw numeric x, not factor!
f_2a <- ggplot(c_plot_data, aes(
  x = factor(misinformation_general3),
  y = mean_like,
  group = factor(candidate),
  color = factor(candidate)
)) +
  geom_line(size = 1.2) +
  geom_point(size = 3) +
  geom_errorbar(
    aes(ymin = mean_like - se, ymax = mean_like + se),
    width = 0.1
  ) +
  geom_line(
    data = dashed_line,
    aes(x = factor(misinformation_general3), y = mean_like, group = 1),
    inherit.aes = FALSE,
    linetype = "dashed",
    color = "black",
    size = 1.2
  ) +
  scale_color_manual(
    values = c("0" = "#0072B2", "1" = "#D55E00"),
    labels = c("Kamala Harris", "Donald Trump")
  ) +
  labs(
    x = "Misinformation (0 = No, 1 = Yes)",
    y = "Likes Received/Day",
    color = "Candidate"
  ) +
  theme_minimal()

grid.arrange(f_1a, f_2a, nrow = 1, ncol = 2)
##############################################################################



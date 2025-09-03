## 2024 U.S. election: Misinformation, Disinformation, Exaggeration, Misleading.##
library(dplyr)
library(lmtest)
library(sandwich)
library(modelsummary)
library(fixest)  
library(tidyverse)
#install.packages("ggpattern")
library(ggpattern)
#install.packages("timeDate")
library(timeDate)

## I.  Sample Description
## We want to check misinformation and fake news during the 2024 U.S. election.##
# Look at unique values in the problematic columns
 

########################################################################
sum_candidates <- df %>%
  group_by(user_id) %>%
  summarise(across(c(retweet, like, misinformation, disinformation, 
                     misleading, exaggeration, opinion),
                   list(mean = ~mean(.x, na.rm = TRUE),
                        sd = ~sd(.x, na.rm = TRUE)))) 

sum_overall <- df %>%
  summarise(across(c(retweet, like, misinformation, disinformation, 
                     misleading, exaggeration, opinion),
                   list(mean = ~mean(.x, na.rm = TRUE),
                        sd = ~sd(.x, na.rm = TRUE))))

sum_candidates_ai <- df %>%
  group_by(user_id) %>%
  summarise(across(c(ai_misinformation, ai_disinformation, 
                     ai_misleading, ai_exaggeration, ai_opinion),
                   list(mean = ~mean(.x, na.rm = TRUE),
                        sd = ~sd(.x, na.rm = TRUE)))) 

sum_overall_ai <- df %>%
  summarise(across(c(ai_misinformation, ai_disinformation, 
                     ai_misleading, ai_exaggeration, ai_opinion),
                   list(mean = ~mean(.x, na.rm = TRUE),
                        sd = ~sd(.x, na.rm = TRUE))))

#########################################################################

sum_df <- bind_rows(sum_candidates, tibble(user_id = "Overall", sum_overall))
sum_df_ai <- bind_rows(sum_candidates_ai, tibble(user_id = "Overall", sum_overall_ai))

df_long <- sum_df %>%
  pivot_longer(
    cols = -user_id,
    names_to = c("variable", ".value"),
    names_sep = "_"
  )

df_long_ai <- sum_df_ai %>%
  pivot_longer(
    cols = -user_id,
    names_to = c("variable", ".value"),
    names_sep = "_(?!.*_)",  # splits at last underscore
    names_transform = list(variable = as.character),
    names_pattern = NULL
  )

# First group: retweet and like
df_fig1 <- df_long %>% filter(variable %in% c("retweet", "like"))

# Second group: the rest
df_fig2a <- df_long %>% filter(!variable %in% c("retweet", "like"))
df_fig2b <- df_long_ai

df_fig2 <- rbind(df_fig2a, df_fig2b)

df_plot <- df_fig2 %>%
  mutate(
    type = if_else(str_starts(variable, "ai"), "OpenAI Label", "Human Label"),
    variable_clean = str_remove(variable, "^ai_")  # remove "ref_" prefix for cleaner grouping
  )

############################################################################# X
ggplot(df_plot, aes(x = variable_clean, y = mean, fill = user_id, pattern = type, alpha = type)) +
  geom_col_pattern(position = position_dodge(width = 0.8),
                   width = 0.7,
                   pattern_fill = "black",
                   pattern_angle = 45,
                   pattern_density = 0.1,
                   pattern_spacing = 0.02) +
  scale_alpha_manual(
    values = c("Human Label" = 1, "OpenAI Label" = 0.4)  # solid for human, transparent for OpenAI
  ) +
  labs(title = "Human vs. OpenAI Labeling by Variables (2024)",
       x = "", y = "Mean",
       fill = "User ID", pattern = "Label Type", alpha = "Label Type") +
  theme_minimal()
############################################################################# Y
ggplot(df_fig1, aes(x = user_id, y = mean, fill = user_id)) +
  geom_col(position = position_dodge(width = 0.6), width = 0.5) +
  geom_errorbar(aes(ymin = mean - sd, ymax = mean + sd),
                position = position_dodge(width = 0.6), width = 0.2) +
  facet_wrap(~ variable, scales = "free_y") +  # Separate panel for each variable
  labs(x = "Candidate", y = "Mean ± SD") +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none"
  ) +
  scale_fill_brewer(palette = "Set1")
#############################################################################
prop.test(
  x = c(sum(df$disinformation[df$user_id == "Donald Trump"]),
        sum(df$disinformation[df$user_id == "Harris Kamala"])),
  n = c(sum(df$user_id == "Donald Trump"),
        sum(df$user_id == "Harris Kamala"))
)


lm(misinformation ~ user_id, data = df, weights = 1 / table(df$user_id)[df$user_id])

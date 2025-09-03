### Misinformation, Disinformation, Misleading, Exaggeration, and Opinion ###

## General Misinformation
library(fixest)
library(lubridate)

df$misinformation_general <- ifelse(df$misinformation==1 | df$disinformation==1 | df$misleading ==1 | df$exaggeration ==1, 1, 0)
df$ymd <- ymd(df$ymd)   # Convert to Date if not already

# Create week variable (start of the week, Monday by default)
df$week <- floor_date(df$ymd, unit = "week", week_start = 1)

# If you want the week as year-week format string:
df$week_str <- format(df$week, "%Y-%W")
  
table(df$week_str, df$misinformation_general)

# topics_* are 0/1 dummies; week is e.g. floor_date(created_time, "week")
m_logit  <- feglm(misinformation_general  ~ video + image + Mentions+ news + percent + date + money +  time_of_day +democracy + pluralist_values + disagreement + republican + democratic + health_exp + public_assist + immigration_boarder + abortion + LGBTQ + international_relation + domestic_crime + inflation_live_exp + religion + unemployment + income_tax + middle_class + state_name + competitor_name + supporter_name 
                    | user_id + week_str, family = "logit", data = df)

o_logit  <- feglm(opinion  ~ video + image + Mentions+ news + percent + date + money +  time_of_day + democracy + pluralist_values + disagreement + republican + democratic + health_exp + public_assist + immigration_boarder + abortion + LGBTQ + international_relation + domestic_crime + inflation_live_exp + religion + unemployment + income_tax + middle_class + state_name + competitor_name + supporter_name 
                  | user_id + week_str, family = "logit", data = df)

etable(m_logit, o_logit, dict = c(video="Video", image="Image", news="Cites news"))

exp(coef(m_logit))
exp(coef(o_logit))
library(broom)
library(dplyr)
library(ggplot2)

# 1) Tidy models and combine
m_df <- tidy(m_logit, conf.int = TRUE) %>% mutate(model = "Misinformation")
o_df <- tidy(o_logit, conf.int = TRUE) %>% mutate(model = "Opinion")
coef_df <- bind_rows(m_df, o_df)

# 2) Keep only significant terms (p < 0.05) and drop intercept if present
sig_df <- coef_df %>%
  filter(p.value < 0.05, term != "(Intercept)")

# 3) Optional: pretty labels for a few common terms (expand as you like)
pretty_names <- c(
  video = "Video", image = "Image", Mentions = "Mentions", news = "Cites news",
  percent = "Percent", date = "Date", money = "Money",
  time_of_dayevening = "Evening", time_of_daymorning = "Morning", time_of_daynight = "Night",
  democracy = "Democracy", pluralist_values = "Pluralist values", disagreement = "Disagreement",
  republican = "Republican", democratic = "Democratic", health_exp = "Health exp",
  public_assist = "Public assist", immigration_boarder = "Immigration/Border",
  abortion = "Abortion", LGBTQ = "LGBTQ", international_relation = "International relation",
  domestic_crime = "Domestic crime", inflation_live_exp = "Inflation/Live exp",
  religion = "Religion", unemployment = "Unemployment", income_tax = "Income tax",
  middle_class = "Middle class", state_name = "State name",
  competitor_name = "Competitor name", supporter_name = "Supporter name"
)

sig_df <- sig_df %>%
  mutate(var = recode(term, !!!pretty_names, .default = term))

# 4) Order variables within each model by effect size
sig_df <- sig_df %>%
  group_by(model) %>%
  mutate(var = fct_reorder(var, estimate)) %>%
  ungroup()

# ===== A) Log-odds plot =====
ggplot(sig_df, aes(x = var, y = estimate, color = model)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_point(position = position_dodge(width = 0.5)) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high),
                position = position_dodge(width = 0.5), width = 0.2) +
  coord_flip() +
  labs(title = "Significant Variables (p < 0.05)",
       subtitle = "Logit FE models; points = estimates, bars = 95% CIs",
       x = NULL, y = "Log-odds coefficient", color = "Model") +
  theme_minimal(base_size = 12)

##################################################################################


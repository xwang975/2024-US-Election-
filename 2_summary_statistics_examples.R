
### 

library(dplyr)
library(ggplot2)
library(stringr)
library(kableExtra)

top_misinfo_table <- df %>%
  filter(misinformation == 1) %>%
  arrange(desc(like)) %>%
  slice_head(n = 10) %>%
  ungroup() %>%
  select(user_id, like, text, ai_rationale, ai_evidence) %>%
  arrange(user_id, desc(like))


top_misinfo_table %>%
  kable(format = "latex", 
        booktabs = TRUE,
        caption = "Top 10 Most-Liked Misinformation Tweets by User",
        col.names = c("User", "Likes", "Text", "Rationale", "Evidence"),
        escape = TRUE) %>%
  kable_styling(latex_options = c("striped", "hold_position"), font_size = 9)

###
top_disinfo_table <- df %>%
  filter(disinformation == 1) %>%
  arrange(desc(like)) %>%
  slice_head(n = 10) %>%
  ungroup() %>%
  select(user_id, like, text, ai_rationale, ai_evidence) %>%
  arrange(user_id, desc(like))


top_disinfo_table %>%
  kable(format = "latex", 
        booktabs = TRUE,
        caption = "Top 10 Most-Liked Misinformation Tweets by User",
        col.names = c("User", "Likes", "Text", "Rationale", "Evidence"),
        escape = TRUE) %>%
  kable_styling(latex_options = c("striped", "hold_position"), font_size = 9)



###
top_mislead_table <- df %>%
  filter(misleading == 1) %>%
  arrange(desc(like)) %>%
  slice_head(n = 10) %>%
  ungroup() %>%
  select(user_id, like, text, ai_rationale, ai_evidence) %>%
  arrange(user_id, desc(like))


top_mislead_table %>%
  kable(format = "latex", 
        booktabs = TRUE,
        caption = "Top 10 Most-Liked Misleading Tweets by User",
        col.names = c("User", "Likes", "Text", "Rationale", "Evidence"),
        escape = TRUE) %>%
  kable_styling(latex_options = c("striped", "hold_position"), font_size = 9)



#### 

###
top_exaggeration_table <- df %>%
  filter(exaggeration == 1) %>%
  arrange(desc(like)) %>%
  slice_head(n = 10) %>%
  ungroup() %>%
  select(user_id, like, text, ai_rationale, ai_evidence) %>%
  arrange(user_id, desc(like))


top_exaggeration_table %>%
  kable(format = "latex", 
        booktabs = TRUE,
        caption = "Top 10 Most-Liked Misleading Tweets by User",
        col.names = c("User", "Likes", "Text", "Rationale", "Evidence"),
        escape = TRUE) %>%
  kable_styling(latex_options = c("striped", "hold_position"), font_size = 9)

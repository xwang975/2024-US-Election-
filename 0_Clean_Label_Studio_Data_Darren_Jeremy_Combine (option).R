### Not very useful here ###
t_a <- read_excel("C:/Users/xi.wang/NUS Dropbox/Xi Wang/5_gai/Project_1_misinformation_twitter/raw_data/sample_5_label_studio/July_Label_After_Sample_EXCEL/trump/darren.xlsx")
t_a$ra <- "darren"
t_b <- read_excel("C:/Users/xi.wang/NUS Dropbox/Xi Wang/5_gai/Project_1_misinformation_twitter/raw_data/sample_5_label_studio/July_Label_After_Sample_EXCEL/trump/jeremy.xlsx")
t_b$ra <- "jeremy" 

## 
clean_text <- function(x) {
  x <- tolower(x)
  x <- gsub("[[:punct:]]", "", x)
  x <- gsub("\\s+", " ", x)
  x <- trimws(x)
  return(x)
}

t_a$text_clean <- clean_text(t_a$text)
t_b$text_clean <- clean_text(t_b$text)

t <- stringdist_inner_join(
  t_a, t_b,
  by = c("text_clean" = "text_clean"),
  method = "jw",
  max_dist = 0.1,
  distance_col = "dist"
) %>%
  group_by(text_clean.x) %>%
  slice_min(order_by = dist, n = 1) %>%  # pick best match per row in k_a
  ungroup()

colnames(t)
t <- t[, !names(t) %in% c("annotation_id.x", "annotator.x", "comments.x", "id.x", 
                          "annotation_id.y", "annotator.y", "comments.y", "id.y", 
                          "ref_disinformation.x", "ref_evidence.x", "ref_exaggeration.x", "ref_misleading_flag.y", 
                          "ref_misinformation.x", "ref_misleading.x", "ref_misleading_flag.x", "ref_rationale.x", "text.x", "text_clean.x","text_clean.y", "dist")]


colnames(t)
t <- t %>%
  rename(
    ai_disinformation = ref_disinformation.y,
    ai_evidence = ref_evidence.y,
    ai_exaggeration = ref_exaggeration.y,
    ai_misinformation = ref_misinformation.y,
    ai_misleading = ref_misleading.y,
    ai_opinion = ref_opinion.y,
    ai_rationale =ref_rationale.y, text = text.y)


t$agree_disinfo <- t$disinformation.x == t$disinformation.y
t$agree_misinfo <- t$misinformation.x == t$misinformation.y
t$agree_mislead <- t$misleading.x == t$misleading.y
t$agree_exaggeration <- t$exaggeration.x == t$exaggeration.y
t$agree_opinion<- t$opinion.x == t$opinion.y

agree_t <- t[t$disinformation.x == t$disinformation.y &
               t$misinformation.x == t$misinformation.y &
               t$misleading.x == t$misleading.y &
               t$exaggeration.x == t$exaggeration.y &
               t$opinion.x == t$opinion.y, ]


disagree_t <- t[t$disinformation.x != t$disinformation.y |
                  t$misinformation.x != t$misinformation.y |
                  t$misleading.x != t$misleading.y|
                  t$exaggeration.x != t$exaggeration.y|
                  t$opinion.x != t$opinion.y, ]

agree_t <- agree_t[, c("text", 
                       "misinformation.x", "misinformation.y", "disinformation.x", "disinformation.y", "misleading.x", "misleading.y", "exaggeration.x", "exaggeration.y",
                       "opinion.x", "opinion.y", "ra.x", "ra.y", "ai_misinformation", "ai_disinformation", "ai_misleading", "ai_exaggeration", "ai_opinion", "ai_rationale","ai_evidence")]

disagree_t <- disagree_t[, c("text", 
                             "misinformation.x", "misinformation.y", "disinformation.x", "disinformation.y", "misleading.x", "misleading.y", "exaggeration.x", "exaggeration.y",
                             "opinion.x", "opinion.y", "ra.x", "ra.y", "ai_misinformation", "ai_disinformation", "ai_misleading", "ai_exaggeration", "ai_opinion", "ai_rationale","ai_evidence")]
library(writexl)

# Export the disagreement sample
write_xlsx(disagree_t, path = "disagreement_t.xlsx")
write_xlsx(agree_t, path = "agreement_t.xlsx")
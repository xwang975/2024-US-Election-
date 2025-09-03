install.packages("fuzzyjoin")  # Only once
install.packages("readxl")
library(fuzzyjoin)
library(dplyr)
library(readxl)
library(dplyr)


## Clean Label studio Data
## 2025/08/08

############################## Import Data: Trump (Darren and Jeremy) #####################################


t_a <- read_excel("C:/Users/xi.wang/NUS Dropbox/Xi Wang/5_gai/Project_1_misinformation_twitter/processed_data/sample_4_10k_misinformation/Trump_2024_tweet_sample.xlsx")
t_b1 <- read_excel("C:/Users/xi.wang/NUS Dropbox/Xi Wang/5_gai/Project_1_misinformation_twitter/processed_data/sample_4_10k_misinformation/agreement_t.xlsx")
t_b2 <- read_excel("C:/Users/xi.wang/NUS Dropbox/Xi Wang/5_gai/Project_1_misinformation_twitter/processed_data/sample_4_10k_misinformation/disagreement_t.xlsx")  


t_b1$misinformation <- t_b1$misinformation.x
t_b1$disinformation <- t_b1$disinformation.x
t_b1$misleading <- t_b1$misleading.x
t_b1$exaggeration <- t_b1$exaggeration.x
t_b1$opinion <- t_b1$opinion.x

t_b1 <- t_b1[, !names(t_b1) %in% c("misinformation.x", "misinformation.y", "disinformation.x", "disinformation.y", "misleading.x", "misleading.y",
                                   "exaggeration.x", "exaggeration.y", "opinion.x", "opinion.y", "ra.x", "ra.y")]

colnames(t_b1)

t_b2 <- t_b2[, !names(t_b2) %in% c("misinformation.x", "misinformation.y", "disinformation.x", "disinformation.y", "misleading.x", "misleading.y",
                                           "exaggeration.x", "exaggeration.y", "opinion.x", "opinion.y", "ra.x", "ra.y")]
colnames(t_b2)

t_b1 <- t_b1[, colnames(t_b2)]
t_b <- rbind(t_b1,t_b2)
colnames(t_b)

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
  group_by(`text_clean.x`) %>%
  slice_min(order_by = dist, n = 1, with_ties = FALSE) %>%  # keep only one match
  ungroup()



colnames(t)
t <- t[, !names(t) %in% c("text_clean.x", "id.y", "text.y", "text_clean.y", "dist")]
t <- t %>%
  rename(
    text = text.x)

colnames(t)


t$misinformation <- ifelse(t$misinformation=="yes", 1, 0)
t$disinformation <- ifelse(t$disinformation=="yes", 1, 0)
t$misleading <- ifelse(t$misleading=="yes", 1, 0)
t$exaggeration <- ifelse(t$exaggeration=="yes", 1, 0)
t$opinion <- ifelse(t$opinion=="yes", 1, 0)
colnames(t)

################################## Import Data: Kamala ###################################

## 
a1 <- read_excel("C:/Users/xi.wang/NUS Dropbox/Xi Wang/5_gai/Project_1_misinformation_twitter/raw_data/sample_5_label_studio/July_Label_After_Sample_EXCEL/nicole.xlsx")
a2 <- read_excel("C:/Users/xi.wang/NUS Dropbox/Xi Wang/5_gai/Project_1_misinformation_twitter/raw_data/sample_5_label_studio/July_Label_After_Sample_EXCEL/Daiyun.xlsx")
b1<- read_excel("C:/Users/xi.wang/NUS Dropbox/Xi Wang/5_gai/Project_1_misinformation_twitter/raw_data/sample_5_label_studio/July_Label_After_Sample_EXCEL/izzati.xlsx")
b2<- read_excel("C:/Users/xi.wang/NUS Dropbox/Xi Wang/5_gai/Project_1_misinformation_twitter/raw_data/sample_5_label_studio/July_Label_After_Sample_EXCEL/polly.xlsx")
c1<- read_excel("C:/Users/xi.wang/NUS Dropbox/Xi Wang/5_gai/Project_1_misinformation_twitter/raw_data/sample_5_label_studio/July_Label_After_Sample_EXCEL/diya.xlsx")
c2<- read_excel("C:/Users/xi.wang/NUS Dropbox/Xi Wang/5_gai/Project_1_misinformation_twitter/raw_data/sample_5_label_studio/July_Label_After_Sample_EXCEL/vijetha.xlsx")

clean_text <- function(x) {
  x <- tolower(x)
  x <- gsub("[[:punct:]]", "", x)
  x <- gsub("\\s+", " ", x)
  x <- trimws(x)
  return(x)
}

a1$text_clean <- clean_text(a1$text)
a2$text_clean <- clean_text(a2$text)

a <- stringdist_inner_join(
  a1, a2,
  by = c("text_clean" = "text_clean"),
  method = "jw",
  max_dist = 0.1,
  distance_col = "dist"
) %>%
  group_by(text_clean.x) %>%
  slice_min(order_by = dist, n = 1) %>%  # pick best match per row in k_a
  ungroup()

##
b1$text_clean <- clean_text(b1$text)
b2$text_clean <- clean_text(b2$text)

b <- stringdist_inner_join(
  b1, b2,
  by = c("text_clean" = "text_clean"),
  method = "jw",
  max_dist = 0.1,
  distance_col = "dist"
) %>%
  group_by(text_clean.x) %>%
  slice_min(order_by = dist, n = 1) %>%  # pick best match per row in k_a
  ungroup()

#
c1$text_clean <- clean_text(c1$text)
c2$text_clean <- clean_text(c2$text)

c <- stringdist_inner_join(
  c1, c2,
  by = c("text_clean" = "text_clean"),
  method = "jw",
  max_dist = 0.1,
  distance_col = "dist"
) %>%
  group_by(text_clean.x) %>%
  slice_min(order_by = dist, n = 1) %>%  # pick best match per row in k_a
  ungroup()

k_b <- rbind(a,b,c)

colnames(k_b)
# agreement
agree_k <- k_b[k_b$disinformation.x == k_b$disinformation.y &
                 k_b$misinformation.x == k_b$misinformation.y &
                 k_b$misleading.x == k_b$misleading.y &
                 k_b$exaggeration.x == k_b$exaggeration.y &
                 k_b$opinion.x == k_b$opinion.y, ]


disagree_k <- k_b[k_b$disinformation.x != k_b$disinformation.y |
                    k_b$misinformation.x != k_b$misinformation.y |
                    k_b$misleading.x != k_b$misleading.y|
                    k_b$exaggeration.x != k_b$exaggeration.y|
                    k_b$opinion.x != k_b$opinion.y, ]

agree_k <- agree_k[, !names(agree_k) %in% c("annotation_id.x", "annotator.x", "comments.x", "id.x", 
                                            "annotation_id.y", "annotator.y", "comments.y", "id.y", 
                                            "ref_disinformation.x", "ref_evidence.x", "ref_exaggeration.x", "ref_misleading_flag.y", 
                                            "ref_misinformation.x", "ref_misleading.x", "ref_misleading_flag.x", "ref_rationale.x", "text.x", "text_clean.x","text_clean.y", "dist")]



agree_k <- agree_k %>%
  rename(
    ai_disinformation = ref_disinformation.y,
    ai_evidence = ref_evidence.y,
    ai_exaggeration = ref_exaggeration.y,
    ai_misinformation = ref_misinformation.y,
    ai_misleading = ref_misleading.y,
    ai_opinion = ref_opinion.y,
    ai_rationale =ref_rationale.y, text = text.y)

disagree_k <- disagree_k[, !names(disagree_k) %in% c("annotation_id.x", "annotator.x", "comments.x", "id.x", 
                                                     "annotation_id.y", "annotator.y", "comments.y", "id.y", 
                                                     "ref_disinformation.x", "ref_evidence.x", "ref_exaggeration.x", "ref_misleading_flag.y", 
                                                     "ref_misinformation.x", "ref_misleading.x", "ref_misleading_flag.x", "ref_rationale.x", "text.x", "text_clean.x","text_clean.y", "dist")]



disagree_k <- disagree_k %>%
  rename(
    ai_disinformation = ref_disinformation.y,
    ai_evidence = ref_evidence.y,
    ai_exaggeration = ref_exaggeration.y,
    ai_misinformation = ref_misinformation.y,
    ai_misleading = ref_misleading.y,
    ai_opinion = ref_opinion.y,
    ai_rationale =ref_rationale.y, text = text.y)


agree_k <- agree_k[, c("text", 
                       "misinformation.x", "misinformation.y", "disinformation.x", "disinformation.y", "misleading.x", "misleading.y", "exaggeration.x", "exaggeration.y",
                       "opinion.x", "opinion.y", "ai_misinformation", "ai_disinformation", "ai_misleading", "ai_exaggeration", "ai_opinion", "ai_rationale","ai_evidence")]

agree_k$misinformation <- agree_k$misinformation.x
agree_k$disinformation <- agree_k$disinformation.x
agree_k$misleading <- agree_k$misleading.x
agree_k$exaggeration <- agree_k$exaggeration.x
agree_k$opinion <- agree_k$opinion.x


agree_k$misinformation <- ifelse(agree_k$misinformation == "Yes", 1, 0)
agree_k$disinformation <- ifelse(agree_k$misinformation == "Yes", 1, 0)
agree_k$misleading <- ifelse(agree_k$misleading == "Yes", 1, 0)
agree_k$exaggeration <- ifelse(agree_k$exaggeration == "Yes", 1, 0)
agree_k$opinion <- ifelse(agree_k$opinion == "Yes", 1, 0)

disagree_k <- disagree_k[, c("text", 
                             "misinformation.x", "misinformation.y", "disinformation.x", "disinformation.y", "misleading.x", "misleading.y", "exaggeration.x", "exaggeration.y",
                             "opinion.x", "opinion.y", "ai_misinformation", "ai_disinformation", "ai_misleading", "ai_exaggeration", "ai_opinion", "ai_rationale","ai_evidence")]

disagree_k$misinformation <- ifelse(disagree_k$misinformation.x== "No" | disagree_k$misinformation.y== "No", 0, 1)
disagree_k$disinformation <- ifelse(disagree_k$disinformation.x== "No" | disagree_k$disinformation.y== "No", 0, 1)
disagree_k$misleading <- ifelse(disagree_k$misleading.x== "No" | disagree_k$misleading.y== "No", 0, 1)
disagree_k$exaggeration <- ifelse(disagree_k$exaggeration.x== "No" | disagree_k$exaggeration.y== "No", 0, 1)
disagree_k$opinion <- ifelse(disagree_k$opinion.x== "No" | disagree_k$opinion.y== "No", 0, 1)

k_b <- rbind(agree_k, disagree_k)

## Import Data
k_a <- read_excel("C:/Users/xi.wang/NUS Dropbox/Xi Wang/5_gai/Project_1_misinformation_twitter/processed_data/sample_4_10k_misinformation/Kamala_2024_tweet_sample.xlsx")

################################################
clean_text <- function(x) {
  x <- tolower(x)
  x <- gsub("[[:punct:]]", "", x)
  x <- gsub("\\s+", " ", x)
  x <- trimws(x)
  return(x)
}

k_a$text_clean <- clean_text(k_a$text)
k_b$text_clean <- clean_text(k_b$text)

t_a$text_clean <- clean_text(t_a$text)
t_b$text_clean <- clean_text(t_b$text)

library(tidyr)
k <- stringdist_left_join(
  k_a, k_b,
  by = c("text_clean" = "text_clean"),
  method = "jw",
  max_dist = 0.1,
  distance_col = "dist"
) %>%
  mutate(dist = replace_na(dist, Inf)) %>%      # keep NAs when no match
  group_by(`text_clean.x`) %>%
  slice_min(order_by = dist, n = 1, with_ties = FALSE) %>%
  ungroup()

colnames(k)

k <- k[, !names(k) %in% c("text_clean.x","...44", "id.y", "text.y", "text_clean.y", "dist")]
k <- k %>%
  rename(
    text = text.x)

names(k) <- sub("^ref_", "ai_", names(k))


t$user_id <- "Donald Trump"
k$user_id <- "Harris Kamala"

colnames(k)
k<- k[, !names(k) %in% c( "misinformation.x","misinformation.y","disinformation.x","disinformation.y","misleading.x",          
                          "misleading.y","exaggeration.x","exaggeration.y","opinion.x","opinion.y" )]

k <- k[, colnames(t)]


k$opinion <-  ifelse(k$opinion=="Yes", 1, 0)

k$misinformation <- as.integer(k$misinformation)
k$disinformation <- as.integer(k$disinformation)
k$misleading <- as.integer(k$misleading)
k$exaggeration <- as.integer(k$exaggeration)
k$opinion <- as.integer(k$opinion)



colnames(k)
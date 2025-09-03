

## matching rates between RAs 

## t
example <- stringdist_inner_join(
  t_a, t_b,
  by = c("text_clean" = "text_clean"),
  method = "jw",
  max_dist = 0.1,
  distance_col = "dist"
) %>%
  group_by(text_clean.x) %>%
  slice_min(order_by = dist, n = 1) %>%  # pick best match per row in k_a
  ungroup()

t$misinformation <- ifelse(t$misinformation=="yes", 1, 0)
t$disinformation <- ifelse(t$disinformation=="yes", 1, 0)
t$misleading <- ifelse(t$misleading=="yes", 1, 0)
t$exaggeration <- ifelse(t$exaggeration=="yes", 1, 0)
t$opinion <- ifelse(t$opinion=="yes", 1, 0)



percent_matches <- mean(t$disinformation.x == t$disinformation.y, na.rm = TRUE) * 100
percent_matches

percent_matches <- mean(t$misinformation.x == t$misinformation.y, na.rm = TRUE) * 100
percent_matches


percent_matches <- mean(t$misleading.x == t$misleading.y, na.rm = TRUE) * 100
percent_matches

percent_matches <- mean(t$exaggeration.x == t$exaggeration.y, na.rm = TRUE) * 100
percent_matches

percent_matches <- mean(t$opinion.x == t$opinion.y, na.rm = TRUE) * 100
percent_matches

## a 
percent_matches <- mean(a$disinformation.x == a$disinformation.y, na.rm = TRUE) * 100
percent_matches

percent_matches <- mean(a$misinformation.x == a$misinformation.y, na.rm = TRUE) * 100
percent_matches


percent_matches <- mean(a$misleading.x == a$misleading.y, na.rm = TRUE) * 100
percent_matches

percent_matches <- mean(a$exaggeration.x == a$exaggeration.y, na.rm = TRUE) * 100
percent_matches

percent_matches <- mean(a$opinion.x == a$opinion.y, na.rm = TRUE) * 100
percent_matches


## b
percent_matches <- mean(b$disinformation.x == b$disinformation.y, na.rm = TRUE) * 100
percent_matches

percent_matches <- mean(b$misinformation.x == b$misinformation.y, na.rm = TRUE) * 100
percent_matches


percent_matches <- mean(b$misleading.x == b$misleading.y, na.rm = TRUE) * 100
percent_matches

percent_matches <- mean(b$exaggeration.x == b$exaggeration.y, na.rm = TRUE) * 100
percent_matches

percent_matches <- mean(b$opinion.x == b$opinion.y, na.rm = TRUE) * 100
percent_matches


## c
percent_matches <- mean(c$disinformation.x == c$disinformation.y, na.rm = TRUE) * 100
percent_matches

percent_matches <- mean(c$misinformation.x == c$misinformation.y, na.rm = TRUE) * 100
percent_matches


percent_matches <- mean(c$misleading.x == c$misleading.y, na.rm = TRUE) * 100
percent_matches

percent_matches <- mean(c$exaggeration.x == c$exaggeration.y, na.rm = TRUE) * 100
percent_matches

percent_matches <- mean(c$opinion.x == c$opinion.y, na.rm = TRUE) * 100
percent_matches

## matching rates between RA and LLM
percent_matches <- mean(df$misinformation == df$ai_misinformation, na.rm = TRUE) * 100
percent_matches

percent_matches <- mean(df$disinformation == df$ai_disinformation, na.rm = TRUE) * 100
percent_matches


percent_matches <- mean(df$misleading == df$ai_misleading, na.rm = TRUE) * 100
percent_matches


percent_matches <- mean(df$exaggeration == df$ai_exaggeration, na.rm = TRUE) * 100
percent_matches


percent_matches <- mean(df$opinion == df$ai_opinion, na.rm = TRUE) * 100
percent_matches


#############

sub_1 <- sub_1 %>%
  mutate(Text = if_else(video == 0 & image == 0 & URL == 0 & Mentions == 0, 1, 0))

# 1️⃣ Create summary for each feature, including misinfo share
features <- sub_1 %>%
  summarise(
    Mentions_mean  = mean(Mentions),
    Mentions_se    = sd(Mentions)/sqrt(n()),
    Mentions_mis   = mean(Mentions * (misinformation_general3 == 1)),
    video_mean     = mean(video),
    video_se       = sd(video)/sqrt(n()),
    video_mis      = mean(video * (misinformation_general3 == 1)),
    image_mean     = mean(image),
    image_se       = sd(image)/sqrt(n()),
    image_mis      = mean(image * (misinformation_general3 == 1)),
    URL_mean       = mean(URL),
    URL_se         = sd(URL)/sqrt(n()),
    URL_mis        = mean(URL * (misinformation_general3 == 1)),
    Text_mean      = mean(Text),
    Text_se        = sd(Text)/sqrt(n()),
    Text_mis       = mean(Text * (misinformation_general3 == 1))
  ) %>%
  pivot_longer(cols = everything(),
               names_to = c("feature", ".value"),
               names_sep = "_")

features_long <- features %>%
  mutate(non_mis = mean - mis) %>%
  select(feature, mis, non_mis) %>%
  pivot_longer(cols = c(mis, non_mis), names_to = "type", values_to = "value")

f_a <- ggplot(features_long, aes(x = feature, y = value, fill = interaction(feature, type))) +
  geom_bar(stat = "identity", width = 0.6) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  scale_fill_manual(
    values = c(
      "Mentions.mis"  = "#338368",
      "Mentions.non_mis"  = "#66c2a5",
      "video.mis"     = "#c05c42",
      "video.non_mis" = "#fc8d62",
      "image.mis"     = "#5c6b9b",
      "image.non_mis" = "#8da0cb",
      "URL.mis"       = "#98446a",
      "URL.non_mis"   = "#e78ac3",
      "Text.mis"      = "#5b8c38",
      "Text.non_mis"  = "#a6d854"
    )
  ) +
  labs(x = "Feature", y = "Percentage") +
  theme_minimal() +
  theme(legend.position = "none")
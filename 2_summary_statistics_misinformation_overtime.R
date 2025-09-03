## Before that, I want to check the density of misinformation and disinformation in the above several periods, by us candidates.

#3. Summary Stat Comparisons

# Distribution of number of retweets/day
df$misinformation_general <- ifelse(df$misinformation == 1 | df$disinformation == 1 | df$exaggeration == 1 | df$misleading == 1 | df$opinion==1, 1, 0)
sum <- df %>%
  group_by(user_id, ymd) %>%
  summarise(misinformation = mean(misinformation_general), .groups = 'drop')

## we need to know the unique number year month
ymd <- as.data.frame(unique(df$ymd))
names(ymd)[1] <- "ymd"
# Define the user IDs
user_ids <- c("Donald Trump", "Harris Kamala")

# Generate the user_id variable by repeating the values cyclically
ymd_expand <- data.frame(
  ymd = rep(ymd$ymd, times = length(user_ids)),  # Repeat each ym 6 times
  user_id = rep(user_ids, each = nrow(ymd))    # Each user gets all 111 ym values
)

sum_ymd <- merge(ymd_expand, sum, by = c("ymd","user_id"), all = TRUE)
sum_ymd[is.na(sum_ymd)] <- 0

# 4. Draw a figure here
# Define shading intervals with descriptive labels
shading_intervals <- data.frame(
  xmin = c("2024-07-01", "2024-07-15", "2024-08-05"),
  xmax = c("2024-07-07", "2024-08-04", "2024-08-11"),
  event = c("Survey 1", "Survey 2", "Survey 3"),  # Custom labels
  fill_color = c("lightblue", "lightgray", "lightpink")  # Colors for each period
)

# Define annotation positions for event labels
event_labels <- data.frame(
  x = c("2024-07-01", "2024-07-15", "2024-08-05"),  # Midpoint of the shaded region for 2016 Election
  y = max(sum_ymd$misinformation, na.rm = TRUE) * 0.85,  # Position at 90% of max value
  label = c("Survey I","Survey II", "Survey III")
)



# Plot 
ggplot(sum_ymd, aes(x = ymd, y = misinformation, color = user_id, group = user_id)) +
  geom_line() + 
  geom_point() +
  labs(title = "",
       x = "Year-Month-Day",
       y = "Misinformation Ratio") +
  theme_minimal()+
  geom_rect(data = shading_intervals, 
            aes(xmin = xmin, xmax = xmax, fill = event), 
            ymin = -Inf, ymax = Inf, 
            alpha = 0.3, inherit.aes = FALSE)+ theme(axis.text.x = element_text(angle = 90, hjust = 1), legend.position = "bottom")


geom_text(data = event_labels, aes(x = x, y = y, label = label), 
          inherit.aes = FALSE, size = 3, fontface = "bold") +
  theme(axis.text.x = element_text(angle = 90, hjust = 1), legend.position = "bottom")+
  scale_x_discrete(breaks = unique(sum_ymd$ymd)[seq(1, length(unique(sum_ymd$ymd)), by = 6)]) + 
  guides(fill = "none") + 
  scale_fill_manual(values = setNames(shading_intervals$fill_color, shading_intervals$event)) +
  scale_size_manual(values = line_sizes) +  
  scale_color_manual(values = line_colors) 


########


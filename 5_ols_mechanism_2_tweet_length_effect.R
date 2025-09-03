
########### Tweet Length Effect ####################
df$long_length <- ifelse(df$length >=37,1,0)
m1 <- feols(
  log(retweet) ~ misinformation_general*long_length | week_str, cluster = ~week_str, data = df)

m2 <- feols(
  log(retweet) ~ misinformation_general*long_length + candidate |week_str, cluster = ~week_str, data = df)

m3 <- feols(
  log(retweet) ~ misinformation_general*long_length + candidate + time_of_day|week_str, cluster = ~week_str, data = df)

m4 <- feols(
  log(retweet) ~ misinformation_general*long_length + candidate + time_of_day + video + image+ URL |week_str, cluster = ~week_str, data = df)

m5 <- feols(
  log(retweet) ~ misinformation_general*long_length + candidate + time_of_day + video + image+ URL + impression  + quoted |week_str, cluster = ~week_str, data = df)


m6 <- feols(
  log(retweet) ~ misinformation_general*long_length + candidate + time_of_day + video + image+ URL + impression + quoted  + Mentions|week_str, cluster = ~week_str, data = df)

m7<- feols(
  log(retweet) ~ misinformation_general*long_length + candidate + time_of_day + video + image+ URL + impression + quoted  + Mentions + percent+date+money |week_str, cluster = ~week_str, data = df)


m8<- feols(
  log(retweet) ~ misinformation_general*long_length + candidate + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df)


library(modelsummary)
modelsummary(
  list(
    "Baseline" = m1,
    "+ Candidate" = m2,
    "Model 3: + Video" = m3, 
    "Model 4: + Image" =m4,
    "Model 5: + URL" = m5,
    "Model 6: + News" = m6,
    "Model 7: + Mentions" = m7, 
    "Model 8: + Time of Day" = m8
  ),
  stars = TRUE,
  fmt = 3,
  output = "regression_results.tex"
)


m1 <- feols(
  log_like ~ misinformation_general*long_length | week_str, cluster = ~week_str, data = df)

m2 <- feols(
  log_like ~ misinformation_general*long_length + candidate |week_str, cluster = ~week_str, data = df)

m3 <- feols(
  log_like ~ misinformation_general*long_length + candidate + time_of_day|week_str, cluster = ~week_str, data = df)

m4 <- feols(
  log_like ~ misinformation_general*long_length + candidate + time_of_day + video + image+ URL |week_str, cluster = ~week_str, data = df)

m5 <- feols(
  log_like ~ misinformation_general*long_length + candidate + time_of_day + video + image+ URL + impression  + quoted |week_str, cluster = ~week_str, data = df)


m6 <- feols(
  log_like ~ misinformation_general*long_length + candidate + time_of_day + video + image+ URL + impression + quoted  + Mentions|week_str, cluster = ~week_str, data = df)

m7<- feols(
  log_like  ~ misinformation_general*long_length + candidate + time_of_day + video + image+ URL + impression + quoted  + Mentions + percent+date+money |week_str, cluster = ~week_str, data = df)


m8<- feols(
  log_like ~ misinformation_general*long_length + candidate + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df)


library(modelsummary)
modelsummary(
  list(
    "Baseline" = m1,
    "+ Candidate" = m2,
    "Model 3: + Video" = m3, 
    "Model 4: + Image" =m4,
    "Model 5: + URL" = m5,
    "Model 6: + News" = m6,
    "Model 7: + Mentions" = m7, 
    "Model 8: + Time of Day" = m8
  ),
  stars = TRUE,
  fmt = 3,
  output = "regression_results.tex"
)

########################################################################


m1 <- feols(
  log(retweet) ~ misinformation_general*competitor_name + length | week_str, cluster = ~week_str, data = df)

m2 <- feols(
  log(retweet) ~ misinformation_general*competitor_name + length+ candidate |week_str, cluster = ~week_str, data = df)

m3 <- feols(
  log(retweet) ~ misinformation_general*competitor_name + length + candidate + time_of_day|week_str, cluster = ~week_str, data = df)

m4 <- feols(
  log(retweet) ~ misinformation_general*competitor_name + length + candidate + time_of_day + video + image+ URL |week_str, cluster = ~week_str, data = df)

m5 <- feols(
  log(retweet) ~ misinformation_general*competitor_name + length + candidate + time_of_day + video + image+ URL + impression  + quoted |week_str, cluster = ~week_str, data = df)


m6 <- feols(
  log(retweet) ~ misinformation_general*competitor_name + length + candidate + time_of_day + video + image+ URL + impression + quoted  + Mentions|week_str, cluster = ~week_str, data = df)

m7<- feols(
  log(retweet) ~ misinformation_general*competitor_name + length + candidate + time_of_day + video + image+ URL + impression + quoted  + Mentions + percent+date+money |week_str, cluster = ~week_str, data = df)


m8<- feols(
  log(retweet) ~ misinformation_general*competitor_name + length + candidate + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df)


library(dplyr)
library(lmtest)
library(sandwich)
library(modelsummary)  # For neat regression tables
library(fixest) 


 sub_1$video_image <- ifelse(sub_1$video==1|sub_1$image==1, 1, 0)
############################ using sub1 ##############################
m1 <- feols(
  log(retweet) ~ misinformation_general3*video_image    + candidate| week_str, cluster = ~week_str, data = sub_1)

m2 <- feols(
  log(retweet) ~ misinformation_general3*video_image   + candidate  + length |week_str, cluster = ~week_str, data = sub_1)

m3 <- feols(
  log(retweet) ~ misinformation_general3*video_image  + candidate + length  + time_of_day |week_str, cluster = ~week_str, data = sub_1)

m4 <- feols(
  log(retweet) ~ misinformation_general3*video_image  + candidate + length  + time_of_day + URL  |week_str, cluster = ~week_str, data = sub_1)


m5 <- feols(
  log(retweet) ~ misinformation_general3*video_image  + candidate + length  + time_of_day + URL  + impression + quoted+ Mentions|week_str, cluster = ~week_str, data = sub_1)

m6 <- feols(
  log(retweet) ~ misinformation_general3*video_image  + candidate + length  + time_of_day + URL  + impression + quoted  + Mentions + percent+date+money |week_str, cluster = ~week_str, data = sub_1)


m7 <- feols(
  log(retweet) ~ misinformation_general3*video_image + candidate + length  + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = sub_1)


m8 <- feols(
  log(retweet) ~ misinformation_general3*video_image + candidate + length  + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news + competitor_name + supporter_name + religion + unemployment + income_tax + middle_class + state_name +
    immigration_boarder + abortion + LGBTQ + international_relation + domestic_crime + inflation_live_exp + democracy +  pluralist_values + disagreement + republican +democratic + health_exp + public_assist|week_str, cluster = ~week_str, data = sub_1)


library(modelsummary)
modelsummary(
  list(
    "Baseline" = m1,
    "Model 2:+ Candidate" = m2,
    "Model 3: + Video" = m3, 
    "Model 4: + Image" =m4,
    "Model 5: + URL" = m5,
    "Model 6: + News" = m6,
    "Model 7: + Mentions" = m7,
    "Model 8" = m8
  ),
  stars = TRUE,
  fmt = 3,
  output = "regression_results.tex"
)


m1 <- feols(
  log_like ~ misinformation_general3*video_image    + candidate| week_str, cluster = ~week_str, data = sub_1)

m2 <- feols(
  log_like ~ misinformation_general3*video_image   + candidate  + length |week_str, cluster = ~week_str, data = sub_1)

m3 <- feols(
  log_like ~ misinformation_general3*video_image  + candidate + length  + time_of_day |week_str, cluster = ~week_str, data = sub_1)

m4 <- feols(
  log_like ~ misinformation_general3*video_image  + candidate + length  + time_of_day + URL  |week_str, cluster = ~week_str, data = sub_1)


m5 <- feols(
  log_like ~ misinformation_general3*video_image  + candidate + length  + time_of_day + URL  + impression + quoted+ Mentions|week_str, cluster = ~week_str, data = sub_1)

m6 <- feols(
  log_like ~ misinformation_general3*video_image  + candidate + length  + time_of_day + URL  + impression + quoted  + Mentions + percent+date+money |week_str, cluster = ~week_str, data = sub_1)


m7 <- feols(
  log_like ~ misinformation_general3*video_image + candidate + length  + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = sub_1)


m8 <- feols(
  log_like ~ misinformation_general3*video_image + candidate + length  + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news + competitor_name + supporter_name + religion + unemployment + income_tax + middle_class + state_name +
    immigration_boarder + abortion + LGBTQ + international_relation + domestic_crime + inflation_live_exp + democracy +  pluralist_values + disagreement + republican +democratic + health_exp + public_assist|week_str, cluster = ~week_str, data = sub_1)


library(modelsummary)
modelsummary(
  list(
    "Baseline" = m1,
    "Model 2:+ Candidate" = m2,
    "Model 3: + Video" = m3, 
    "Model 4: + Image" =m4,
    "Model 5: + URL" = m5,
    "Model 6: + News" = m6,
    "Model 7: + Mentions" = m7,
    "Model 8" = m8
  ),
  stars = TRUE,
  fmt = 3,
  output = "regression_results.tex"
)

####################################################################################################


m1 <- feols(
  log(retweet) ~ misinformation_general3*URL  + candidate| week_str, cluster = ~week_str, data = sub_1)

m2 <- feols(
  log(retweet) ~ misinformation_general3*URL   + candidate  + length |week_str, cluster = ~week_str, data = sub_1)

m3 <- feols(
  log(retweet) ~ misinformation_general3*URL  + candidate + length  + time_of_day |week_str, cluster = ~week_str, data = sub_1)

m4 <- feols(
  log(retweet) ~ misinformation_general3*URL  + candidate + length  + time_of_day + video +image + Mentions |week_str, cluster = ~week_str, data = sub_1)


m5 <- feols(
  log(retweet) ~ misinformation_general3*URL  + candidate + length  + time_of_day + impression + quoted + video + image + Mentions|week_str, cluster = ~week_str, data = sub_1)

m6 <- feols(
  log(retweet) ~ misinformation_general3*URL  + candidate + length  + time_of_day + impression + quoted + percent+date+money+ video + image + Mentions |week_str, cluster = ~week_str, data = sub_1)


m7 <- feols(
  log(retweet) ~ misinformation_general3*URL  + candidate + length  + time_of_day + impression + quoted + percent+date+money+ video + image + Mentions +  news |week_str, cluster = ~week_str, data = sub_1)


m8 <- feols(
  log(retweet) ~  misinformation_general3*URL  + candidate + length  + time_of_day + impression + quoted + percent+date+money+ video + image + Mentions +  news + competitor_name + supporter_name + religion + unemployment + income_tax + middle_class + state_name +
    immigration_boarder + abortion + LGBTQ + international_relation + domestic_crime + inflation_live_exp + democracy +  pluralist_values + disagreement + republican +democratic + health_exp + public_assist|week_str, cluster = ~week_str, data = sub_1)


library(modelsummary)
modelsummary(
  list(
    "Baseline" = m1,
    "Model 2:+ Candidate" = m2,
    "Model 3: + Video" = m3, 
    "Model 4: + Image" =m4,
    "Model 5: + URL" = m5,
    "Model 6: + News" = m6,
    "Model 7: + Mentions" = m7,
    "Model 8" = m8
  ),
  stars = TRUE,
  fmt = 3,
  output = "regression_results.tex"
)


m1 <- feols(
  log_like ~ misinformation_general3*URL  + candidate| week_str, cluster = ~week_str, data = sub_1)

m2 <- feols(
  log_like ~ misinformation_general3*URL   + candidate  + length |week_str, cluster = ~week_str, data = sub_1)

m3 <- feols(
  log_like ~ misinformation_general3*URL  + candidate + length  + time_of_day |week_str, cluster = ~week_str, data = sub_1)

m4 <- feols(
  log_like ~ misinformation_general3*URL  + candidate + length  + time_of_day + video +image + Mentions |week_str, cluster = ~week_str, data = sub_1)


m5 <- feols(
  log_like ~ misinformation_general3*URL  + candidate + length  + time_of_day + impression + quoted + video + image + Mentions|week_str, cluster = ~week_str, data = sub_1)

m6 <- feols(
  log_like~ misinformation_general3*URL  + candidate + length  + time_of_day + impression + quoted + percent+date+money+ video + image + Mentions |week_str, cluster = ~week_str, data = sub_1)


m7 <- feols(
  log_like ~ misinformation_general3*URL  + candidate + length  + time_of_day + impression + quoted + percent+date+money+ video + image + Mentions +  news |week_str, cluster = ~week_str, data = sub_1)


m8 <- feols(
  log_like ~  misinformation_general3*URL  + candidate + length  + time_of_day + impression + quoted + percent+date+money+ video + image + Mentions +  news + competitor_name + supporter_name + religion + unemployment + income_tax + middle_class + state_name +
    immigration_boarder + abortion + LGBTQ + international_relation + domestic_crime + inflation_live_exp + democracy +  pluralist_values + disagreement + republican +democratic + health_exp + public_assist|week_str, cluster = ~week_str, data = sub_1)

library(modelsummary)
modelsummary(
  list(
    "Baseline" = m1,
    "Model 2:+ Candidate" = m2,
    "Model 3: + Video" = m3, 
    "Model 4: + Image" =m4,
    "Model 5: + URL" = m5,
    "Model 6: + News" = m6,
    "Model 7: + Mentions" = m7,
    "Model 8" = m8
  ),
  stars = TRUE,
  fmt = 3,
  output = "regression_results.tex"
)
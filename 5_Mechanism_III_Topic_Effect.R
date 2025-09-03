install.packages("syuzhet")
library(syuzhet)

sub_1$sentiment_scores <- get_sentiment(sub_1$text, method = "syuzhet")
summary(sub_1$sentiment_scores)

# Get emotion categories
sub_1$emotion_scores <- get_nrc_sentiment(sub_1$text)
summary(sub_1$emotion_scores)
############################ using sub1 ############################## (-)
m1 <- feols(
  log(retweet) ~ misinformation_general3*(abortion + competitor_name + supporter_name + religion + unemployment + income_tax + middle_class + state_name +
                                            immigration_boarder  + LGBTQ + international_relation + domestic_crime + inflation_live_exp + democracy +  
                                            pluralist_values + disagreement + republican +democratic + health_exp + public_assist)  + length| week_str, cluster = ~week_str, data = sub_1)

m2 <- feols(
  log(retweet) ~ misinformation_general3*(abortion + competitor_name + supporter_name + religion + unemployment + income_tax + middle_class + state_name +
                                            immigration_boarder  + LGBTQ + international_relation + domestic_crime + inflation_live_exp + democracy +  
                                            pluralist_values + disagreement + republican +democratic + health_exp + public_assist) + length  + candidate |week_str, cluster = ~week_str, data = sub_1)

m3 <- feols(
  log(retweet) ~ misinformation_general3*(abortion + competitor_name + supporter_name + religion + unemployment + income_tax + middle_class + state_name +
                                            immigration_boarder  + LGBTQ + international_relation + domestic_crime + inflation_live_exp + democracy +  
                                            pluralist_values + disagreement + republican +democratic + health_exp + public_assist) + length  + candidate + time_of_day |week_str, cluster = ~week_str, data = sub_1)

m4 <- feols(
  log(retweet) ~ misinformation_general3*(abortion + competitor_name + supporter_name + religion + unemployment + income_tax + middle_class + state_name +
                                            immigration_boarder  + LGBTQ + international_relation + domestic_crime + inflation_live_exp + democracy +  
                                            pluralist_values + disagreement + republican +democratic + health_exp + public_assist) + length  + candidate + time_of_day + sentiment_scores  |week_str, cluster = ~week_str, data = sub_1)


m5 <- feols(
  log(retweet) ~ misinformation_general3*(abortion + competitor_name + supporter_name + religion + unemployment + income_tax + middle_class + state_name +
                                            immigration_boarder  + LGBTQ + international_relation + domestic_crime + inflation_live_exp + democracy +  
                                            pluralist_values + disagreement + republican +democratic + health_exp + public_assist) + length  + candidate + time_of_day + sentiment_scores  + video+image + URL|week_str, cluster = ~week_str, data = sub_1)

m6 <- feols(
  log(retweet) ~ misinformation_general3*(abortion + competitor_name + supporter_name + religion + unemployment + income_tax + middle_class + state_name +
                                            immigration_boarder  + LGBTQ + international_relation + domestic_crime + inflation_live_exp + democracy +  
                                            pluralist_values + disagreement + republican +democratic + health_exp + public_assist) + length  + candidate + time_of_day + sentiment_scores  + video+image + URL + impression + quoted+ Mentions |week_str, cluster = ~week_str, data = sub_1)


m7 <- feols(
  log(retweet) ~ misinformation_general3*(abortion + competitor_name + supporter_name + religion + unemployment + income_tax + middle_class + state_name +
                                            immigration_boarder  + LGBTQ + international_relation + domestic_crime + inflation_live_exp + democracy +  
                                            pluralist_values + disagreement + republican +democratic + health_exp + public_assist) + length  + candidate + time_of_day + sentiment_scores  + video+image + URL + impression + quoted+ Mentions  + percent+date+money|week_str, cluster = ~week_str, data = sub_1)

m8 <- feols(
  log(retweet) ~ misinformation_general3*(abortion + competitor_name + supporter_name + religion + unemployment + income_tax + middle_class + state_name +
                                            immigration_boarder  + LGBTQ + international_relation + domestic_crime + inflation_live_exp + democracy +  
                                            pluralist_values + disagreement + republican +democratic + health_exp + public_assist) + length  + candidate + time_of_day + sentiment_scores  + video+image + URL + impression + quoted+ Mentions  + percent+date+money + news|week_str, cluster = ~week_str, data = sub_1)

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
  log_like ~ misinformation_general3*(abortion + competitor_name + supporter_name + religion + unemployment + income_tax + middle_class + state_name +
                                            immigration_boarder  + LGBTQ + international_relation + domestic_crime + inflation_live_exp + democracy +  
                                            pluralist_values + disagreement + republican +democratic + health_exp + public_assist)  + length| week_str, cluster = ~week_str, data = sub_1)

m2 <- feols(
  log_like ~ misinformation_general3*(abortion + competitor_name + supporter_name + religion + unemployment + income_tax + middle_class + state_name +
                                            immigration_boarder  + LGBTQ + international_relation + domestic_crime + inflation_live_exp + democracy +  
                                            pluralist_values + disagreement + republican +democratic + health_exp + public_assist) + length  + candidate |week_str, cluster = ~week_str, data = sub_1)

m3 <- feols(
  log_like ~ misinformation_general3*(abortion + competitor_name + supporter_name + religion + unemployment + income_tax + middle_class + state_name +
                                            immigration_boarder  + LGBTQ + international_relation + domestic_crime + inflation_live_exp + democracy +  
                                            pluralist_values + disagreement + republican +democratic + health_exp + public_assist) + length  + candidate + time_of_day |week_str, cluster = ~week_str, data = sub_1)

m4 <- feols(
  log_like ~ misinformation_general3*(abortion + competitor_name + supporter_name + religion + unemployment + income_tax + middle_class + state_name +
                                            immigration_boarder  + LGBTQ + international_relation + domestic_crime + inflation_live_exp + democracy +  
                                            pluralist_values + disagreement + republican +democratic + health_exp + public_assist) + length  + candidate + time_of_day + sentiment_scores  |week_str, cluster = ~week_str, data = sub_1)


m5 <- feols(
  log_like ~ misinformation_general3*(abortion + competitor_name + supporter_name + religion + unemployment + income_tax + middle_class + state_name +
                                            immigration_boarder  + LGBTQ + international_relation + domestic_crime + inflation_live_exp + democracy +  
                                            pluralist_values + disagreement + republican +democratic + health_exp + public_assist) + length  + candidate + time_of_day + sentiment_scores  + video+image + URL|week_str, cluster = ~week_str, data = sub_1)

m6 <- feols(
  log_like ~ misinformation_general3*(abortion + competitor_name + supporter_name + religion + unemployment + income_tax + middle_class + state_name +
                                            immigration_boarder  + LGBTQ + international_relation + domestic_crime + inflation_live_exp + democracy +  
                                            pluralist_values + disagreement + republican +democratic + health_exp + public_assist) + length  + candidate + time_of_day + sentiment_scores  + video+image + URL + impression + quoted+ Mentions |week_str, cluster = ~week_str, data = sub_1)


m7 <- feols(
  log_like ~ misinformation_general3*(abortion + competitor_name + supporter_name + religion + unemployment + income_tax + middle_class + state_name +
                                            immigration_boarder  + LGBTQ + international_relation + domestic_crime + inflation_live_exp + democracy +  
                                            pluralist_values + disagreement + republican +democratic + health_exp + public_assist) + length  + candidate + time_of_day + sentiment_scores  + video+image + URL + impression + quoted+ Mentions  + percent+date+money|week_str, cluster = ~week_str, data = sub_1)

m8 <- feols(
  log_like ~ misinformation_general3*(abortion + competitor_name + supporter_name + religion + unemployment + income_tax + middle_class + state_name +
                                            immigration_boarder  + LGBTQ + international_relation + domestic_crime + inflation_live_exp + democracy +  
                                            pluralist_values + disagreement + republican +democratic + health_exp + public_assist) + length  + candidate + time_of_day + sentiment_scores  + video+image + URL + impression + quoted+ Mentions  + percent+date+money + news|week_str, cluster = ~week_str, data = sub_1)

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

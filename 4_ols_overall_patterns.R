library(dplyr)
library(lmtest)
library(sandwich)
library(modelsummary)  # For neat regression tables
library(fixest) 


##################################################### Clean our sample #########################################
### Regressions: Main Findings
df$misinformation_general <- ifelse(df$misinformation==1 | df$misleading ==1 | df$exaggeration ==1| df$disinformation==1, 1, 0)
df$misinformation_general2 <- ifelse(df$misinformation==1 | df$misleading ==1 , 1, 0)
df$misinformation_general3 <- ifelse(df$misinformation==1 | df$misleading ==1 | df$disinformation==1, 1, 0)
###################################   


m1 <- feols(
  log(retweet) ~ misinformation_general3 + length| week_str, cluster = ~week_str, data = sub_1)

m2 <- feols(
  log(retweet) ~ misinformation_general3  + length+ candidate |week_str, cluster = ~week_str, data = sub_1)

m3 <- feols(
  log(retweet) ~ misinformation_general3 + length+ candidate + time_of_day|week_str, cluster = ~week_str, data = sub_1)

m4 <- feols(
  log(retweet) ~ misinformation_general3 + length+ candidate + time_of_day + video + image+ URL |week_str, cluster = ~week_str, data = sub_1)

m5 <- feols(
  log(retweet) ~ misinformation_general3 + length+ candidate + time_of_day + video + image+ URL + impression  + quoted |week_str, cluster = ~week_str, data = sub_1)


m6 <- feols(
  log(retweet) ~ misinformation_general3 + length+ candidate + time_of_day + video + image+ URL + impression + quoted  + Mentions|week_str, cluster = ~week_str, data = sub_1)

m7<- feols(
  log(retweet) ~ misinformation_general3 + length+ candidate + time_of_day + video + image+ URL + impression + quoted  + Mentions + percent+date+money |week_str, cluster = ~week_str, data = sub_1)


m8<- feols(
  log(retweet) ~ misinformation_general3 + length+ candidate + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = sub_1)


m9<- feols(
  log(retweet) ~ misinformation_general3 + length+ candidate + time_of_day + video + image+ URL + impression + retweeted + quoted + replied_to + Mentions + percent+date+money + news + competitor_name + supporter_name + religion + unemployment + income_tax + middle_class + state_name +
    immigration_boarder + abortion + LGBTQ + international_relation + domestic_crime + inflation_live_exp + democracy +  pluralist_values + disagreement + republican +democratic + health_exp + public_assist|week_str, cluster = ~week_str, data = df)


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
  log_like ~ misinformation_general3 + length| week_str, cluster = ~week_str, data = sub_1)

m2 <- feols(
  log_like ~ misinformation_general3 + length+ candidate|week_str, cluster = ~week_str, data = sub_1)

m3 <- feols(
  log_like ~ misinformation_general3 + length+ candidate + time_of_day|week_str, cluster = ~week_str, data = sub_1)

m4 <- feols(
  log_like ~ misinformation_general3 + length+ candidate + time_of_day + video + image+ URL |week_str, cluster = ~week_str, data = sub_1)

m5 <- feols(
  log_like ~ misinformation_general3 + length+ candidate + time_of_day + video + image+ URL + impression  + quoted |week_str, cluster = ~week_str, data = sub_1)


m6 <- feols(
  log_like ~ misinformation_general3 + length+ candidate + time_of_day + video + image+ URL + impression + quoted  + Mentions|week_str, cluster = ~week_str, data = sub_1)

m7<- feols(
  log_like ~ misinformation_general3 + length+ candidate + time_of_day + video + image+ URL + impression + quoted  + Mentions + percent+date+money |week_str, cluster = ~week_str, data = sub_1)


m8<- feols(
  log_like ~ misinformation_general3 + length+ candidate + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = sub_1)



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
############################################################################### 
### For their original tweets
sub_1 <- subset(df, retweeted == FALSE & replied_to == FALSE) #1767
sub_2 <- subset(df, retweeted == TRUE | replied_to == TRUE)

df_trump <- subset(sub_1, user_id == "Donald Trump")
df_kamala <- subset(sub_1, user_id == "Harris Kamala")

### Misinformation + Misleading
feols(log(retweet) ~ misinformation_general2 + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df)
feols(log(retweet) ~ misinformation_general2 + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df_trump)
feols(log(retweet) ~ misinformation_general2 + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df_kamala)

feols(log_like ~ misinformation_general2 + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df)
feols(log_like ~ misinformation_general2 + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df_trump)
feols(log_like ~ misinformation_general2 + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df_kamala)

### Misinformation + Misleading + Disinformation

feols(log(retweet) ~ misinformation_general3 + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df)
feols(log(retweet) ~ misinformation_general3 + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df_trump)
feols(log(retweet) ~ misinformation_general3 + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df_kamala)

feols(log_like ~ misinformation_general3 + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df)
feols(log_like ~ misinformation_general3 + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df_trump)
feols(log_like ~ misinformation_general3 + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df_kamala)


### Misinformation + Misleading + Disinformation + exaggeration

feols(log(retweet) ~ misinformation_general + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df)
feols(log(retweet) ~ misinformation_general + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df_trump)
feols(log(retweet) ~ misinformation_general + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df_kamala)

feols(log_like ~ misinformation_general + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df)
feols(log_like ~ misinformation_general + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df_trump)
feols(log_like ~ misinformation_general + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df_kamala)

### Misinformation  
feols(log(retweet) ~ misinformation + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df)
feols(log(retweet) ~ misinformation  + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df_trump)
feols(log(retweet) ~ misinformation  + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df_kamala)

feols(log_like ~ misinformation  + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df)
feols(log_like ~ misinformation  + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df_trump)
feols(log_like ~ misinformation  + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df_kamala)


### Disinformation  
feols(log(retweet) ~ disinformation + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df)
feols(log(retweet) ~ disinformation  + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df_trump)
feols(log(retweet) ~ disinformation  + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df_kamala)

feols(log_like ~ disinformation  + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df)
feols(log_like ~ disinformation  + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df_trump)
feols(log_like ~ disinformation  + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df_kamala)


### Misleading  
feols(log(retweet) ~ misleading + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df)
feols(log(retweet) ~ misleading  + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df_trump)
feols(log(retweet) ~ misleading  + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df_kamala)

feols(log_like ~ misleading  + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df)
feols(log_like ~ misleading  + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df_trump)
feols(log_like ~ misleading + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df_kamala)


### exaggeration
feols(log(retweet) ~ exaggeration + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df)
feols(log(retweet) ~ exaggeration  + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df_trump)
feols(log(retweet) ~ exaggeration  + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df_kamala)

feols(log_like ~ exaggeration  + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df)
feols(log_like ~ exaggeration  + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df_trump)
feols(log_like ~ exaggeration + length + time_of_day + video + image+ URL + impression  + quoted + Mentions + percent+date+money + news |week_str, cluster = ~week_str, data = df_kamala)



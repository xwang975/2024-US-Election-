

m1 <- feols(
  log_retweet ~ misinformation * candidate +length| ymd, cluster = ~ymd, data = sub_clean)

m2 <- feols(
  log_retweet ~ misinformation * candidate +length+ impression | ymd, cluster = ~ymd, data = sub_clean)

m3 <- feols(
  log_retweet ~ misinformation * candidate+length + impression + video | ymd, cluster = ~ymd, data = sub_clean)

m4 <- feols(
  log_retweet ~ misinformation * candidate +length+ impression + video + image | ymd, cluster = ~ymd, data = sub_clean)


m5 <- feols(
  log_retweet ~ misinformation * candidate+length + impression + video + image+ URL | ymd, cluster = ~ymd, data = sub_clean)


m6 <- feols(
  log_retweet ~ misinformation * candidate +length+ impression + video + image+ URL + news| ymd, cluster = ~ymd, data = sub_clean)

m7<- feols(
  log_retweet ~ misinformation * candidate +length+ impression + video + image+ URL + news + Mentions| ymd, cluster = ~ymd, data = sub_clean)


m8<- feols(
  log_retweet ~ misinformation * candidate +length+ impression + video + image+ URL + news + Mentions + time_of_day| ymd, cluster = ~ymd, data = sub_clean)


library(modelsummary)
modelsummary(
  list(
    "Model 1: Baseline" = m1,
    "Model 2: + Impression" = m2,
    "Model 3: + Video" = m3, 
    "Model 4: + Image" =m4,
    "Model 5: + URL" = m5,
    "Model 6: + News" = m6,
    "Model 7: + Mentions" = m7, 
    "Model 8: + Time of Day" =m8
  ),
  stars = TRUE,
  fmt = 3,
  output = "regression_results.tex"
)




m1 <- feols(
  log_retweet ~ disinformation * candidate +length| ymd, cluster = ~ymd, data = sub_clean)

m2 <- feols(
  log_retweet ~ disinformation * candidate +length+ impression | ymd, cluster = ~ymd, data = sub_clean)

m3 <- feols(
  log_retweet ~ disinformation * candidate+length + impression + video | ymd, cluster = ~ymd, data = sub_clean)

m4 <- feols(
  log_retweet ~ disinformation * candidate +length+ impression + video + image | ymd, cluster = ~ymd, data = sub_clean)


m5 <- feols(
  log_retweet ~ disinformation * candidate+length + impression + video + image+ URL | ymd, cluster = ~ymd, data = sub_clean)


m6 <- feols(
  log_retweet ~ disinformation * candidate +length+ impression + video + image+ URL + news| ymd, cluster = ~ymd, data = sub_clean)

m7<- feols(
  log_retweet ~ disinformation * candidate +length+ impression + video + image+ URL + news + Mentions| ymd, cluster = ~ymd, data = sub_clean)


m8<- feols(
  log_retweet ~ disinformation * candidate +length+ impression + video + image+ URL + news + Mentions + time_of_day| ymd, cluster = ~ymd, data = sub_clean)


library(modelsummary)
modelsummary(
  list(
    "Model 1: Baseline" = m1,
    "Model 2: + Impression" = m2,
    "Model 3: + Video" = m3, 
    "Model 4: + Image" =m4,
    "Model 5: + URL" = m5,
    "Model 6: + News" = m6,
    "Model 7: + Mentions" = m7, 
    "Model 8: + Time of Day" =m8
  ),
  stars = TRUE,
  fmt = 3,
  output = "regression_results.tex"
)



m1 <- feols(
  log_retweet ~ misleading * candidate +length| ymd, cluster = ~ymd, data = sub_clean)

m2 <- feols(
  log_retweet ~ misleading * candidate +length+ impression | ymd, cluster = ~ymd, data = sub_clean)

m3 <- feols(
  log_retweet ~ misleading * candidate+length + impression + video | ymd, cluster = ~ymd, data = sub_clean)

m4 <- feols(
  log_retweet ~ misleading * candidate +length+ impression + video + image | ymd, cluster = ~ymd, data = sub_clean)


m5 <- feols(
  log_retweet ~ misleading * candidate+length + impression + video + image+ URL | ymd, cluster = ~ymd, data = sub_clean)


m6 <- feols(
  log_retweet ~ misleading * candidate +length+ impression + video + image+ URL + news| ymd, cluster = ~ymd, data = sub_clean)

m7<- feols(
  log_retweet ~ misleading * candidate +length+ impression + video + image+ URL + news + Mentions| ymd, cluster = ~ymd, data = sub_clean)


m8<- feols(
  log_retweet ~ misleading * candidate +length+ impression + video + image+ URL + news + Mentions + time_of_day| ymd, cluster = ~ymd, data = sub_clean)


library(modelsummary)
modelsummary(
  list(
    "Model 1: Baseline" = m1,
    "Model 2: + Impression" = m2,
    "Model 3: + Video" = m3, 
    "Model 4: + Image" =m4,
    "Model 5: + URL" = m5,
    "Model 6: + News" = m6,
    "Model 7: + Mentions" = m7, 
    "Model 8: + Time of Day" =m8
  ),
  stars = TRUE,
  fmt = 3,
  output = "regression_results.tex"
)


m1 <- feols(
  log_retweet ~ exaggeration * candidate +length| ymd, cluster = ~ymd, data = sub_clean)

m2 <- feols(
  log_retweet ~ exaggeration * candidate +length+ impression | ymd, cluster = ~ymd, data = sub_clean)

m3 <- feols(
  log_retweet ~ exaggeration * candidate+length + impression + video | ymd, cluster = ~ymd, data = sub_clean)

m4 <- feols(
  log_retweet ~ exaggeration * candidate +length+ impression + video + image | ymd, cluster = ~ymd, data = sub_clean)


m5 <- feols(
  log_retweet ~ exaggeration * candidate+length + impression + video + image+ URL | ymd, cluster = ~ymd, data = sub_clean)


m6 <- feols(
  log_retweet ~ exaggeration * candidate +length+ impression + video + image+ URL + news| ymd, cluster = ~ymd, data = sub_clean)

m7<- feols(
  log_retweet ~ exaggeration * candidate +length+ impression + video + image+ URL + news + Mentions| ymd, cluster = ~ymd, data = sub_clean)


m8<- feols(
  log_retweet ~ exaggeration * candidate +length+ impression + video + image+ URL + news + Mentions + time_of_day| ymd, cluster = ~ymd, data = sub_clean)


library(modelsummary)
modelsummary(
  list(
    "Model 1: Baseline" = m1,
    "Model 2: + Impression" = m2,
    "Model 3: + Video" = m3, 
    "Model 4: + Image" =m4,
    "Model 5: + URL" = m5,
    "Model 6: + News" = m6,
    "Model 7: + Mentions" = m7, 
    "Model 8: + Time of Day" =m8
  ),
  stars = TRUE,
  fmt = 3,
  output = "regression_results.tex"
)


m1 <- feols(
  log_retweet ~ opinion * candidate +length| ymd, cluster = ~ymd, data = sub_clean)

m2 <- feols(
  log_retweet ~ opinion * candidate +length+ impression | ymd, cluster = ~ymd, data = sub_clean)

m3 <- feols(
  log_retweet ~ opinion * candidate+length + impression + video | ymd, cluster = ~ymd, data = sub_clean)

m4 <- feols(
  log_retweet ~opinion * candidate +length+ impression + video + image | ymd, cluster = ~ymd, data = sub_clean)


m5 <- feols(
  log_retweet ~ opinion * candidate+length + impression + video + image+ URL | ymd, cluster = ~ymd, data = sub_clean)


m6 <- feols(
  log_retweet ~ opinion * candidate +length+ impression + video + image+ URL + news| ymd, cluster = ~ymd, data = sub_clean)

m7<- feols(
  log_retweet ~ opinion * candidate +length+ impression + video + image+ URL + news + Mentions| ymd, cluster = ~ymd, data = sub_clean)


m8<- feols(
  log_retweet ~opinion * candidate +length+ impression + video + image+ URL + news + Mentions + time_of_day| ymd, cluster = ~ymd, data = sub_clean)


library(modelsummary)
modelsummary(
  list(
    "Model 1: Baseline" = m1,
    "Model 2: + Impression" = m2,
    "Model 3: + Video" = m3, 
    "Model 4: + Image" =m4,
    "Model 5: + URL" = m5,
    "Model 6: + News" = m6,
    "Model 7: + Mentions" = m7, 
    "Model 8: + Time of Day" =m8
  ),
  stars = TRUE,
  fmt = 3,
  output = "regression_results.tex"
)


m1 <- feols(
  log_retweet ~ fact * candidate +length| ymd, cluster = ~ymd, data = sub_clean)

m2 <- feols(
  log_retweet ~ fact * candidate +length+ impression | ymd, cluster = ~ymd, data = sub_clean)

m3 <- feols(
  log_retweet ~ fact * candidate+length + impression + video | ymd, cluster = ~ymd, data = sub_clean)

m4 <- feols(
  log_retweet ~ fact * candidate +length+ impression + video + image | ymd, cluster = ~ymd, data = sub_clean)


m5 <- feols(
  log_retweet ~ fact * candidate+length + impression + video + image+ URL | ymd, cluster = ~ymd, data = sub_clean)


m6 <- feols(
  log_retweet ~ fact * candidate +length+ impression + video + image+ URL + news| ymd, cluster = ~ymd, data = sub_clean)

m7<- feols(
  log_retweet ~ fact * candidate +length+ impression + video + image+ URL + news + Mentions| ymd, cluster = ~ymd, data = sub_clean)


m8<- feols(
  log_retweet ~ fact * candidate +length+ impression + video + image+ URL + news + Mentions + time_of_day| ymd, cluster = ~ymd, data = sub_clean)


library(modelsummary)
modelsummary(
  list(
    "Model 1: Baseline" = m1,
    "Model 2: + Impression" = m2,
    "Model 3: + Video" = m3, 
    "Model 4: + Image" =m4,
    "Model 5: + URL" = m5,
    "Model 6: + News" = m6,
    "Model 7: + Mentions" = m7, 
    "Model 8: + Time of Day" =m8
  ),
  stars = TRUE,
  fmt = 3,
  output = "regression_results.tex"
)

sub_clean$fake <- ifelse(sub_clean$misinformation==1|sub_clean$misleading==1|sub_clean$exaggeration==1|sub_clean$disinformation==1, 1, 0)
m1 <- feols(
  log_retweet ~ fake * candidate +length| ymd, cluster = ~ymd, data = sub_clean)

m2 <- feols(
  log_retweet ~ fake * candidate +length+ impression | ymd, cluster = ~ymd, data = sub_clean)

m3 <- feols(
  log_retweet ~ fake* candidate+length + impression + video | ymd, cluster = ~ymd, data = sub_clean)

m4 <- feols(
  log_retweet ~ fake * candidate +length+ impression + video + image | ymd, cluster = ~ymd, data = sub_clean)


m5 <- feols(
  log_retweet ~ fake * candidate+length + impression + video + image+ URL | ymd, cluster = ~ymd, data = sub_clean)


m6 <- feols(
  log_retweet ~ fake * candidate +length+ impression + video + image+ URL + news| ymd, cluster = ~ymd, data = sub_clean)

m7<- feols(
  log_retweet ~ fake * candidate +length+ impression + video + image+ URL + news + Mentions| ymd, cluster = ~ymd, data = sub_clean)


m8<- feols(
  log_retweet ~ fake * candidate +length+ impression + video + image+ URL + news + Mentions + time_of_day| ymd, cluster = ~ymd, data = sub_clean)


library(modelsummary)
modelsummary(
  list(
    "Model 1: Baseline" = m1,
    "Model 2: + Impression" = m2,
    "Model 3: + Video" = m3, 
    "Model 4: + Image" =m4,
    "Model 5: + URL" = m5,
    "Model 6: + News" = m6,
    "Model 7: + Mentions" = m7, 
    "Model 8: + Time of Day" =m8
  ),
  stars = TRUE,
  fmt = 3,
  output = "regression_results.tex"
)

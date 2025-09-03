install.packages("fuzzyjoin")  # Only once
install.packages("readxl")
library(fuzzyjoin)
library(dplyr)
library(readxl)


###################
############ Combine sample data together ##############
df <- rbind(k, t)


df$ai_disinformation <- as.integer(df$ai_disinformation)
df$ai_misinformation <- as.integer(df$ai_misinformation)
df$ai_misleading <- as.integer(df$ai_misleading)
df$ai_exaggeration <- as.integer(df$ai_exaggeration)
df$ai_opinion <- as.integer(df$ai_opinion)

df$fact <- ifelse(df$misinformation==0 & df$disinformation==0 & df$misleading==0 & df$exaggeration==0 & df$opinion==0, 1, 0)
df$ai_fact <- ifelse(df$ai_misinformation==0 & df$ai_disinformation==0 & df$ai_misleading==0 & df$ai_exaggeration==0 & df$ai_opinion==0, 1, 0)
## Deal with Missing Values

colSums(is.na(df[, c("misinformation", "disinformation", "misleading", "opinion", "exaggeration")]))
df[is.na(df$misinformation), "text"]
df$misinformation[is.na(df$misinformation)] <- 0

df[is.na(df$disinformation), "text"]
df$disinformation[is.na(df$disinformation) & df$text == "“KAMALA PUT VIOLENT ILLEGALS—CONVICTED FELONS BACK ONTO THE STREETS.” https://t.co/3kWQArj5it"] <- 1
df$disinformation[is.na(df$disinformation) & df$text == "Thank you for your endorsement, Joe Rogan—A great honor! https://t.co/0XQUtMgn9b"] <- 0
df$disinformation[is.na(df$disinformation) & df$text == "Thank you to the 16,000 Border Patrol Officers for your COMPLETE ENDORSEMENT and SUPPORT! https://t.co/JWt4sAC6jT"] <- 0

df[is.na(df$opinion), "text"]
df$opinion[is.na(df$opinion) & df$text == "HI REPUBLICANS! IF YOU’RE IN LINE—STAY IN LINE… https://t.co/5vEA2kXZXU"] <- 1
df$opinion[is.na(df$opinion) & df$text == "https://t.co/b4fRNCt5SM"] <- 0
df$opinion[is.na(df$opinion) & df$text == "I am so honored to receive the Fraternal Order of Police official endorsement for President of the United States. Thank you! https://t.co/WOqAQMcnNO"] <- 1

df$opinion[is.na(df$opinion) & df$text == "“KAMALA PUT VIOLENT ILLEGALS—CONVICTED FELONS BACK ONTO THE STREETS.” https://t.co/3kWQArj5it"] <- 1

df$opinion[is.na(df$opinion) & df$text == "TEXAS! Make a plan to vote early in-person! Tomorrow is the last day to do so! Let's make this #TooBigToRig! https://t.co/o5yOJtj10V https://t.co/ckk6RxAZvY"] <- 1

df$opinion[is.na(df$opinion) & df$text == "THANK YOU, GEORGIA! #TRUMP2024 https://t.co/9yf7vMUFpw"] <- 0
df$opinion[is.na(df$opinion) & df$text == "Thank you @MegynKelly, a great honor! https://t.co/8vIpEedd02"] <- 1

df$misinformation[df$text == "Thank you to the 16,000 Border Patrol Officers for your COMPLETE ENDORSEMENT and SUPPORT! https://t.co/JWt4sAC6jT"] <- 0


### 
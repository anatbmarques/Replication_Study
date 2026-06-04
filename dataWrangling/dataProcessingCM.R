library(tidyverse)
library(readxl)

#### Data Cleaning ####

# load participant data
participantClose <- read_csv("walkthroughData/Walkthrough CM- Close Replication_May 31, 2026_18.06-2.csv")
participantBallot <- read.csv("walkthroughData/Walkthrough CM- Ballot Maps_May 31, 2026_18.10.csv")

# remove columns and rows to just get the answers
participantClose <- participantClose[ -c(1:30,81) ] %>% slice(3:n()) %>% mutate(across(everything(), as.numeric))
participantBallot <- participantBallot[ -c(1:30,79) ] %>% slice(3:n()) %>% mutate(across(everything(), as.numeric))

# check values are numeric
glimpse(participantClose)
glimpse(participantBallot)

# load question data
metadata <- read.csv("walkthroughData/CMRep_PilotData.csv")

metadata <- metadata %>% 
  select(!c(X,imgURL, ImgName)) %>% # remove irrelevant columns
  select(c(
    studyType = 'Rep.St.Type', 
    judgement = 'Qualtrics.order', 
    chartType = 'Type', 
    trueRatio = 'ratio')) %>% # rename columns
  mutate(judgement = paste0("Q", judgement)) %>% # add 'Q' in front of number
  mutate(chartType = as.numeric(sub("^T", "", chartType))) %>% # remove 'T'
  mutate(trueRatio = round(trueRatio, 0)) # round ratios 
  
metaClose <- metadata %>% filter(studyType =='Close') %>% select(!c(studyType))
metaBallot <- metadata %>% filter(studyType =='Conceptual') %>% select(!c(studyType))

## CHANGE THIS FOR THE TWO DIFFERENT EXPERIMENTS 
estimates <- participantClose
trueVals <- metaClose



#### Errors and Midmeans ####

# Note: I've kept the estimates data in wide form since we need to 
# keep record of the participants/all their guesses for bootstrapping

# estimates <- read_excel("Documents/testDataCM.xlsx") 
# trueVals <- read_excel("Documents/testDataCM.xlsx", sheet="trueVals")

# I have changed the path based on where I have stored testDataCM in the repo - Sian
# estimates <- read_excel("dataWrangling/testDataCM.xlsx") 
# trueVals <- read_excel("dataWrangling/testDataCM.xlsx", sheet="trueVals")

# Since in wide form, need to be able to filter columns by chart type
T1trueVals <- filter(trueVals, trueVals$chartType == 1)
T1keep <-T1trueVals$judgement
type1 <- estimates[,(names(estimates) %in% T1keep)]

T2trueVals <- filter(trueVals, trueVals$chartType == 2)
T2keep <-T2trueVals$judgement
type2 <- estimates[,(names(estimates) %in% T2keep)]


# Calculate raw errors
calc_rawErrors <- function(df, trueVals) {
  errors <- matrix(, nrow = nrow(df), ncol = ncol(df)) # create blank matrix
  for(i in 1:nrow(df)) { # loop through rows
    for(j in 1:ncol(df)) { # loop through cols
    errors[[i, j]] <- df[[i, j]] - trueVals[[j,2]] # fill correct space in matrix with raw error value
  }}
  return(errors)
}
T1rawErrors <- calc_rawErrors(type1, T1trueVals)
T2rawErrors <- calc_rawErrors(type2, T2trueVals)

# Calculate log absolute errors
calcErrors <- function(df, trueVals) {
  errors <- matrix(, nrow = nrow(df), ncol = ncol(df))
  for(i in 1:nrow(df)) {
    for(j in 1:ncol(df)) {
      errors[[i, j]] <- log(abs(df[[i, j]] - trueVals[[j,2]]) + 0.125, base=2)  # fill correct space in matrix with log error value
    }}
  return(errors)
}
T1errors <- calcErrors(type1, T1trueVals)
T2errors <- calcErrors(type2, T2trueVals)

# Calculate the midmeans for each ratio (column)
calcMidmeans <- function(df) {
  midmean <- c() # create empty vector
  for(i in 1:ncol(df)) { # loop through columns (ratios)
    value <- mean(df[,i], trim = 0.25) # calculate midmean of column
    midmean <- c(midmean, value) # add midmean to vector
  }
  return(midmean)
}
T1midmeans <- calcMidmeans(T1errors)
T2midmeans <- calcMidmeans(T2errors)

# Calculate mean for each chart type
T1mean <- mean(T1midmeans)
T2mean <- mean(T2midmeans)

# Some tidying so in correct structure for plotting...
## Figure 13
T1fig13 <- data.frame(T1trueVals$trueRatio, T1midmeans) %>% 
  rename(truePercent = T1trueVals.trueRatio, midmeanLogError = T1midmeans)
T2fig13 <- data.frame(T2trueVals$trueRatio, T2midmeans) %>% 
  rename(truePercent = T2trueVals.trueRatio, midmeanLogError = T2midmeans)
allMidmeans <- bind_rows(T1fig13, T2fig13, .id = "chartType")

## Figure 16
allMeans <- data.frame(T1mean, T2mean) %>% 
  rename(t1 = T1mean, t2 = T2mean) %>%
  pivot_longer(everything(), names_to = "chartType", values_to = "mean")



#### Bootstrapping ####

# creates a blank matrix
# 1000 rows, one per bootstrap
# 2 columns, one per chart type
bootMeans <- matrix(NA, 1000, 2)

# repeat resampling process 1000 times
for(b in 1:1000){
  
  rows <- sample(
    1:nrow(T1errors), # choose from all participants (rows)
    size = nrow(T1errors), # choose the same number as their are participants 
    replace = TRUE # # allow repeats 
  )
  
  # apply resampling to both chart types
  # basically take the errors from the same rows i.e., participants, from the bootstrap 
  boot_T1 <- T1errors[rows, ] 
  boot_T2 <- T2errors[rows, ]
  
  # take midmeans across bootstrapped participants then take the mean of these midmeans
  bootMeans[b,1] <- mean(calcMidmeans(boot_T1))
  bootMeans[b,2] <- mean(calcMidmeans(boot_T2))
}

#### Bootstrapping for more than two types of chart ####

errorsList <- list(
  t1 = T1errors,
  t2 = T2errors
  # t3 =
  # t4 =
  # t5 =
)

n_types <- length(errorsList)
B <- 1000
bootMeans <- matrix(NA, B, n_types)

for(b in 1:B){
  
  rows <- sample(
    1:nrow(errorsList[[1]]), # choose from all participants (rows)
    size = nrow(errorsList[[1]]), # choose the same number as their are participants
    replace = TRUE # allow replacement
  )
  
  for(t in 1:n_types){
    
    boot_sample <- errorsList[[t]][rows, ] # apply resampling to all chart types
    
    bootMeans[b, t] <- mean(calcMidmeans(boot_sample)) # take midmeans across bootstrapped participants then take the mean of these midmeans
  }
}



#### Inference ####

# standard error
apply(bootMeans,2,sd)

# C.Is
apply(bootMeans,2,quantile,c(0.025,0.975)) # finding central 95% of bootstrap estimates 

T1mean
T2mean

cor(bootMeans) # calculate correlation coefficients



#### Checking if bootstrap distribution is approximately multivariate normal ####

# if doing what C&M describe ->
# check the marginal distributions (each column of bootMeans).

hist(bootMeans[,1])
hist(bootMeans[,2])

# QQ plots for each bootstrap mean
# if points lie roughly on the line, the marginal distribution is approximately normal
par(mfrow = c(1, 2))

qqnorm(bootMeans[,1], main = "T1 bootstrap means")
qqline(bootMeans[,1])

qqnorm(bootMeans[,2], main = "T2 bootstrap means")
qqline(bootMeans[,2])

# QQ plots of linear combinations
# if these also look approximately straight, that's evidence for multivariate normality
diff12 <- bootMeans[,1] - bootMeans[,2]
# sum12 <- bootMeans[,1] + bootMeans[,2]

qqnorm(diff12,
       main = "T1 - T2")
qqline(diff12)

# scatter plots
# for a multivariate normal distribution, points should be roughly elliptical
pairs(bootMeans)




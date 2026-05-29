library(tidyverse)
library(readxl)

# Note: I've kept the estimates data in wide form since we need to 
# keep record of the participants/all their guesses for bootstrapping

estimates <- read_excel("Documents/testDataCM.xlsx") 
trueVals <- read_excel("Documents/testDataCM.xlsx", sheet="trueVals")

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

############################################################  
##  Title: Data Wrangling for Graphical Perception study  ##
##  Date: 04/06/2026                                      ##
##  Authors:                                              ##
##    Katie Grive (Katie.Grieve@citystgeorges.ac.uk)      ##
##    Ana Marques (Ana.Marques@citystgeorges.ac.uk)       ##
##    Oluwatobiloba Oke (Tobi.Oke@citystgeorges.ac.uk)    ##
##    Siân Phillips (sian.phillips@city.ac.uk)            ##
##                                                        ##
############################################################

library(tidyverse)
library(readxl)

#### -------------------------- Data Cleaning ----------------------------- ####

# load participant data 
participantClose <- read.csv("data/study_data/participant_close.csv")
participantBallot <- read.csv("data/study_data/participant_ballot.csv")

# remove columns and rows to just get the answers
participantClose <- participantClose[ -c(1:30,81) ] %>% 
  slice(3:n()) %>% 
  mutate(across(everything(), as.numeric)) %>%
  rename(Q23 = Q23v) # weird thing that needs fixed

participantBallot <- participantBallot[ -c(1:30,79) ] %>% 
  slice(3:n()) %>% 
  mutate(across(everything(), as.numeric)) %>%
  rename(Q23 = Q23v) %>% # weird thing that needs fixed
  rename(Q36 = Q36.) %>%
  rename(Q34 = Q34.) %>%
  rename(Q29 = Q29.) %>%
  rename(Q4 = Q4.)

# check values and columns
glimpse(participantClose)
glimpse(participantBallot)


# load question data 
metadata <- read.csv("data/study_data/metadata_both.csv")

metaBallot <- metadata %>% 
  select(!c(X,imgURL, ImgName)) %>% # remove irrelevant columns
  select(c(
    studyType = 'Rep.St.Type', 
    judgement = 'Qualtrics.order', 
    chartType = 'Type', 
    trueRatio = 'ratio')) %>% # rename columns
  mutate(judgement = paste0("Q", judgement)) %>% # add 'Q' in front of number
  mutate(chartType = as.numeric(sub("^T", "", chartType))) %>% # remove 'T'
  mutate(trueRatio = round(trueRatio, 0)) %>% 
  filter(studyType =='Conceptual') %>% 
  select(!c(studyType))

# metaClose <- metadata %>% filter(studyType =='Close') %>% select(!c(studyType))

metaUpdated <- read.csv("data/study_data/metadata_close_updated.csv")

metaClose <- metaUpdated %>% select(!c(imgURL, ImgName)) %>% # remove irrelevant columns
  select(c(
    studyType = 'Rep.St.Type', 
    judgement = 'Qualtrics.order', 
    chartType = 'Type', 
    trueRatio = 'ratio')) %>% # rename columns
  mutate(judgement = paste0("Q", judgement)) %>% # add 'Q' in front of number
  mutate(chartType = as.numeric(sub("^T", "", chartType))) %>% # remove 'T'
  mutate(trueRatio = round(trueRatio, 0)) %>% # round ratios 
  arrange(as.numeric(sub("Q", "", judgement))) %>% 
  select(!c(studyType))

#### ---------------------------------------------------------------------- ####

## -------------- CHANGE THIS FOR THE TWO DIFFERENT EXPERIMENTS ------------- ## 
estimates <- participantBallot
trueVals <- metaBallot
## -------------------------------------------------------------------------- ## 


#### ------------------------- Errors and Midmeans ------------------------ ####

# Calculate raw errors
calc_rawErrors <- function(df, trueVals) {
  rawErrors <- matrix(, nrow = nrow(df), ncol = ncol(df)) # create blank matrix
  for(i in 1:nrow(df)) { # loop through rows
    for(j in 1:ncol(df)) { # loop through cols
      rawErrors[[i, j]] <- df[[i, j]] - trueVals[[j,3]] # fill correct space in matrix with raw error value
    }}
  return(rawErrors)
}

# Calculate log absolute errors
calcErrors <- function(df, trueVals) {
  errors <- matrix(, nrow = nrow(df), ncol = ncol(df))
  for(i in 1:nrow(df)) {
    for(j in 1:ncol(df)) {
      errors[[i, j]] <- log(abs(df[[i, j]] - trueVals[[j,3]]) + 0.125, base=2)  # fill correct space in matrix with log error value
    }}
  return(errors)
}

# Calculate the midmeans for each ratio (column)
calcMidmeans <- function(df) {
  midmean <- c() # create empty vector
  for(i in 1:ncol(df)) { # loop through columns (ratios)
    value <- mean(df[,i], trim = 0.25) # calculate midmean of column
    midmean <- c(midmean, value) # add midmean to vector
  }
  return(midmean)
}


# get all chart types
chartTypes <- sort(unique(trueVals$chartType))

trueValsList <- list()
estimatesList <- list()

for(ct in chartTypes){
  
  tv <- filter(trueVals, chartType == ct) # filter for chart type
  
  keep <- tv$judgement # judgements only for this chart type 
  
  est <- estimates[, names(estimates) %in% keep] # get all participant estimates for these judgements 
  
  trueValsList[[paste0("T", ct)]] <- tv # add true values to list 
  estimatesList[[paste0("T", ct)]] <- est # add estimates to list 
}

# calculate log absolute errors for all charts
errorList <- lapply(
  chartTypes,
  function(ct){
    
    calcErrors(
      estimatesList[[paste0("T", ct)]],
      trueValsList[[paste0("T", ct)]]
    )
    
  }
)

names(errorList) <- paste0("T", chartTypes)

# list of midmeans for each chart type 
midmeanList <- lapply(
  errorList,
  calcMidmeans
)

# vector of the mean for each chart type
meanVec <- sapply(
  midmeanList,
  mean
)

#### ---------------------------------------------------------------------- ####

#### -------------------------- Bootstrapping ----------------------------- ####

errorsList <- errorList

n_types <- length(errorsList) # this is either 5 or 8 

B <- 1000 # number of samples to draw

bootMeans <- matrix(NA, B, n_types) # create empty matrix 

for(b in 1:B){
  
  rows <- sample(
    1:nrow(errorsList[[1]]), # choose from all participant estimates 
    size = nrow(errorsList[[1]]), # choose same number as sample size
    replace = TRUE # with replacement
  )
  
  for(t in 1:n_types){
    
    boot_sample <- errorsList[[t]][rows, ] # place the selected rows into the boot sample
    
    # take mean of midmeans of boot sample and store
    bootMeans[b,t] <- mean(
      calcMidmeans(boot_sample)
    )
  }
}



#### Inference ####

# standard error
apply(bootMeans,2,sd)

# C.Is
ci <- apply(bootMeans,2,quantile,c(0.025,0.975)) # finding central 95% of bootstrap estimates 

cor(bootMeans) # calculate correlation coefficients


#### data for figures ####
# figure 13 data
allMidmeans <- bind_rows(
  lapply(seq_along(chartTypes), function(i){
    
    data.frame(
      chartType = paste0("T", chartTypes[i]),
      truePercent = trueValsList[[i]]$trueRatio,
      midmeanLogError = midmeanList[[i]]
    )
    
  })
)
# write.csv(allMidmeans, 'data/output_data/allMidmeans?.csv')

# figure 16 data
allMeans <- data.frame(
  chartType = names(meanVec),
  mean = meanVec,
  x1 = ci[1,],
  x2 = ci[2,]
)
# write.csv(allMeans, 'data/output_data/allMeans?.csv')



#### Checking if bootstrap distribution is approximately multivariate normal ####

# if doing what C&M describe ->
# check the marginal distributions (each column of bootMeans).

colnames(bootMeans) <- names(errorsList) # get names of chart types just for plots 

for(i in 1:n_types){
  hist(bootMeans[,i], main = colnames(bootMeans)[i])
  abline(v=meanVec[i], col=2)
}

## Q-Q plots for each bootstrap mean for all chart types
# if points lie roughly on the line, the marginal distribution is approximately normal
# par(mfrow = c(ceiling(n_types/2), 2))
for(i in 1:n_types){
  
  qqnorm(
    bootMeans[,i],
    main = colnames(bootMeans)[i]
  )
  
  qqline(bootMeans[,i])
}

# scatter plots
# for a multivariate normal distribution, points should be roughly elliptical
pairs(bootMeans)


#### Bootstrapping Raw Errors (Fig 20) ####

rawerrorList <- lapply(
  chartTypes,
  function(ct){
    
    calc_rawErrors(
      estimatesList[[paste0("T", ct)]],
      trueValsList[[paste0("T", ct)]]
    )
    
  }
)

names(rawerrorList) <- paste0("T", chartTypes)

# list of midmeans for each chart type 
rawmidmeanList <- lapply(
  rawerrorList,
  calcMidmeans
)

# vector of the mean for each chart type
rawmeanVec <- sapply(
  rawmidmeanList,
  mean
)

rawerrorsList <- rawerrorList

raw_n_types <- length(rawerrorsList) # this is either 5 or 8 

B <- 1000 # number of samples to draw

rawbootMeans <- matrix(NA, B, raw_n_types) # create empty matrix 

for(b in 1:B){
  
  rows <- sample(
    1:nrow(rawerrorsList[[1]]), # choose from all participant estimates 
    size = nrow(rawerrorsList[[1]]), # choose same number as sample size
    replace = TRUE # with replacement
  )
  
  for(t in 1:n_types){
    
    raw_boot_sample <- rawerrorsList[[t]][rows, ] # place the selected rows into the boot sample
    
    # take mean of midmeans of boot sample and store
    rawbootMeans[b,t] <- mean(
      calcMidmeans(raw_boot_sample)
    )
  }
}


# standard error
apply(rawbootMeans,2,sd)

# C.Is
rawci <- apply(rawbootMeans,2,quantile,c(0.025,0.975)) # finding central 95% of bootstrap estimates 

cor(rawbootMeans) # calculate correlation coefficients


#### data for figures ####
# figure 18 data
raw_allMidmeans <- bind_rows(
  lapply(seq_along(chartTypes), function(i){
    
    data.frame(
      chartType = paste0("T", chartTypes[i]),
      truePercent = trueValsList[[i]]$trueRatio,
      midmeanRawError = rawmidmeanList[[i]]
    )
    
  })
)
# write.csv(raw_allMidmeans, 'walkthroughData/raw_allMidmeans?.csv')

# figure 20 data
raw_allMeans <- data.frame(
  chartType = names(rawmeanVec),
  mean = rawmeanVec,
  x1 = rawci[1,],
  x2 = rawci[2,]
)
# write.csv(raw_allMeans, 'walkthroughData/raw_allMeans?.csv')



colnames(rawbootMeans) <- names(rawerrorsList) # get names of chart types just for plots 

for(i in 1:n_types){
  hist(rawbootMeans[,i], main = colnames(rawbootMeans)[i])
  abline(v=rawmeanVec[i], col=2)
}

## Q-Q plots for each bootstrap mean for all chart types
# if points lie roughly on the line, the marginal distribution is approximately normal
# par(mfrow = c(ceiling(n_types/2), 2))
for(i in 1:n_types){
  
  qqnorm(
    rawbootMeans[,i],
    main = colnames(rawbootMeans)[i]
  )
  
  qqline(rawbootMeans[,i])
}

# scatter plots
# for a multivariate normal distribution, points should be roughly elliptical
pairs(rawbootMeans)


#### Bootstrapping Mean Differences (Fig 21) ####

bootMeanDifference <- matrix(NA, B, n_comparisons)

# find differences for all bootstrap means
for(i in 1:B){
  row_vec <- as.numeric(bootMeans[i,]) # combn function needs numeric vector
  bootMeanDifference[i,] <- combn(row_vec, 2, function(x) (x[1] - x[2])) # creates matrix with pairs from row_vec, then applies function
  colnames(bootMeanDifference) <- combn(colnames(bootMeans), 2, function(x) paste0(x[1], "&", x[2])) # add column names to show which charts are being compared
}

# standard error
apply(bootMeanDifference,2,sd)

# C.Is
diff_ci <- apply(bootMeanDifference,2,quantile,c(0.025,0.975)) # finding central 95% of bootstrap estimates 


cor(bootMeanDifference) # calculate correlation coefficients

actual_meanDiff <- combn(meanVec, 2, function(x) (x[1] - x[2])) 
names(actual_meanDiff) <- combn(names(meanVec), 2, function(x) paste0(x[1], "&", x[2])) 


# fig 21 - without repeats
all_meanDiffs <- data.frame(
  first_chartType = substr(names(actual_meanDiff), 1,2),
  comparison_chartType = substr(names(actual_meanDiff), 4,5),
  mean_diffs = actual_meanDiff,
  x1 = diff_ci[1,],
  x2 = diff_ci[2,]
)
# write.csv(all_meanDiffs, 'walkthroughData/all_meanDiffs_noreps?.csv')

# fig 21 - with repeats (all combinations so each faceted plot has 4 comparisons)
# calculate reversed comparisons (e.g., type 2 with type 1)
all_meanDiffs_rev <- data.frame(
  first_chartType = all_meanDiffs$comparison_chartType, # reverse so comparison is now first
  comparison_chartType = all_meanDiffs$first_chartType,
  mean_diffs = -all_meanDiffs$mean_diffs, # negate difference (a-b now b-a)
  x1 = -all_meanDiffs$x2, # negating CIs (since mean now opposite difference, CI lower is now -upper and upper -lower)*
  x2 = -all_meanDiffs$x1
)

all_meanDiffs_full <- rbind(all_meanDiffs, all_meanDiffs_rev) # join original comparisons with reversed ones so have all comparisons
# write.csv(all_meanDiffs_full, 'walkthroughData/all_meanDiffs_reps?.csv')
#* e.g., CI of (-1, 5) for value of A-B = 5-2 = 3. B-A now -3, so CI (-5, 1).



# might not be a need to check normality of mean differences, since these are just bootstrap means (which have already been checked).
# also C&M don't report any normality checks. but for completeness:

n_combinations <- choose(length(bootMeans[1,]), 2)

for(i in 1:n_combinations){
  hist(bootMeanDifference[,i], main = colnames(bootMeanDifference)[i])
  abline(v=actual_meanDiff[i], col=2)
}

## Q-Q plots for each bootstrap mean for all chart types
# if points lie roughly on the line, the marginal distribution is approximately normal
# par(mfrow = c(ceiling(n_types/2), 2))
for(i in 1:n_combinations){
  
  qqnorm(
    bootMeanDifference[,i],
    main = colnames(bootMeanDifference)[i]
  )
  
  qqline(bootMeanDifference[,i])
}

# scatter plots
# for a multivariate normal distribution, points should be roughly elliptical
pairs(bootMeanDifference)









#----------------------OLD CODE-----------------------------------------------#

#### Errors and Midmeans  ####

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

#-----------------------------------------------------------------------------#
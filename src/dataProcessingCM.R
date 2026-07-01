############################################################  
##  Title: Data Wrangling for Graphical Perception study  ##
##  Date: 04/06/2026                                      ##
##  Authors:                                              ##
##    Katie Grieve (Katie.Grieve@citystgeorges.ac.uk)      ##
##    Ana Marques (Ana.Marques@citystgeorges.ac.uk)       ##
##    Oluwatobiloba Oke (Tobi.Oke@citystgeorges.ac.uk)    ##
##    Siân Phillips (sian.phillips@city.ac.uk)            ##
##                                                        ##
############################################################

library(tidyverse)
library(readxl)

#### -------------------------- Data Cleaning ----------------------------- ####

# load participant data 
participantClose <- read.csv("data/study_data/final_close.csv")
participantCloseExcludeS1 <- read.csv("data/study_data/final_s1exclude_close.csv")
participantBallot <- read.csv("data/study_data/final_conceptual.csv")

# remove columns and rows to just get the answers
participantClose <- participantClose[ -c(1:17) ] %>% 
  slice(3:n()) %>% 
  mutate(across(everything(), as.numeric))

participantCloseExcludeS1 <- participantCloseExcludeS1[ -c(1:17) ] %>% 
  slice(3:n()) %>% 
  mutate(across(everything(), as.numeric))

participantBallot <- participantBallot[ -c(1:17) ] %>% 
  slice(3:n()) %>% 
  mutate(across(everything(), as.numeric))

# check values and columns
glimpse(participantClose)
glimpse(participantCloseExcludeS1)
glimpse(participantBallot)


# load question data 
metaBallot <- read.csv("data/study_data/final_metadata_conceptual.csv")

metaBallot <- metaBallot %>% 
  select(!c(imgURL, ImgName)) %>% # remove irrelevant columns
  select(c(
    studyType = 'Rep.St.Type', 
    judgement = 'Qualtrics.order', 
    chartType = 'Type', 
    trueRatio = 'ratio')) %>% # rename columns
  mutate(judgement = paste0("Q", judgement)) %>% # add 'Q' in front of number
  mutate(chartType = as.numeric(sub("^T", "", chartType))) %>% # remove 'T'
  arrange(as.numeric(sub("Q", "", judgement))) %>% 
  select(!c(studyType))

metaClose <- read.csv("data/study_data/final_metadata_close.csv")

metaClose <- metaClose %>% select(!c(imgURL, ImgName)) %>% # remove irrelevant columns
  select(c(
    studyType = 'Rep.St.Type', 
    judgement = 'Qualtrics.order', 
    chartType = 'Type', 
    trueRatio = 'ratio')) %>% # rename columns
  mutate(judgement = paste0("Q", judgement)) %>% # add 'Q' in front of number
  mutate(chartType = as.numeric(sub("^T", "", chartType))) %>% # remove 'T'
  arrange(as.numeric(sub("Q", "", judgement))) %>% 
  select(!c(studyType))


## -------------------- CHANGE THIS TO SWITCH EXPERIMENTS ------------------- ## 

# ── CONFIG ──────────────────────────────────────────────────────────────────
EXPERIMENT <- "close_exclude"  # change to "close"/"ballot" to switch experiments
# ────────────────────────────────────────────────────────────────────────────

experiment_config <- list(
  close  = list(estimates = participantClose, trueVals = metaClose),
  ballot = list(estimates = participantBallot, trueVals = metaBallot),
  close_exclude  = list(estimates = participantCloseExcludeS1, trueVals = metaClose)
)

cfg     <- experiment_config[[EXPERIMENT]]
estimates <- cfg$estimates
trueVals  <- cfg$trueVals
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


#### Data for figures ####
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
write.csv(allMidmeans, paste0('data/output_data/final_allMidmeans_', EXPERIMENT, '.csv'))

# figure 16 data
allMeans <- data.frame(
  chartType = names(meanVec),
  mean = meanVec,
  x1 = ci[1,],
  x2 = ci[2,]
)
write.csv(allMeans, paste0('data/output_data/final_allMeans_', EXPERIMENT, '.csv'))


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


#### Data for figures ####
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
write.csv(raw_allMidmeans, paste0('data/output_data/final_raw_allMidmeans_', EXPERIMENT, '.csv'))

# figure 20 data
raw_allMeans <- data.frame(
  chartType = names(rawmeanVec),
  mean = rawmeanVec,
  x1 = rawci[1,],
  x2 = rawci[2,]
)
write.csv(raw_allMeans, paste0('data/output_data/final_raw_allMeans_', EXPERIMENT, '.csv'))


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

n_comparisons <- choose(length(bootMeans[1,]), 2)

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
write.csv(all_meanDiffs, paste0('data/output_data/final_all_meanDiffs_noreps_', EXPERIMENT, '.csv'))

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
write.csv(all_meanDiffs_full, paste0('data/output_data/final_all_meanDiffs_reps_', EXPERIMENT, '.csv'))
#* e.g., CI of (-1, 5) for value of A-B = 5-2 = 3. B-A now -3, so CI (-5, 1).



# might not be a need to check normality of mean differences, since these are just bootstrap means (which have already been checked).
# also C&M don't report any normality checks. but for completeness:

for(i in 1:n_comparisons){
  hist(bootMeanDifference[,i], main = colnames(bootMeanDifference)[i])
  abline(v=actual_meanDiff[i], col=2)
}

## Q-Q plots for each bootstrap mean for all chart types
# if points lie roughly on the line, the marginal distribution is approximately normal
# par(mfrow = c(ceiling(n_types/2), 2))
for(i in 1:n_comparisons){
  
  qqnorm(
    bootMeanDifference[,i],
    main = colnames(bootMeanDifference)[i]
  )
  
  qqline(bootMeanDifference[,i])
}

# scatter plots
# for a multivariate normal distribution, points should be roughly elliptical
pairs(bootMeanDifference)


#### Effect Sizes ####

library(effsize)

midmeanVecT1 <- allMidmeans %>%
  filter(allMidmeans$chartType == "T1")

midmeanVecT2 <- allMidmeans %>%
  filter(allMidmeans$chartType == "T2")

midmeanVecT3 <- allMidmeans %>%
  filter(allMidmeans$chartType == "T3")

midmeanVecT4 <- allMidmeans %>%
  filter(allMidmeans$chartType == "T4")

midmeanVecT5 <- allMidmeans %>%
  filter(allMidmeans$chartType == "T5")

cohen.d(midmeanVecT5$midmeanLogError, midmeanVecT1$midmeanLogError) ## largest difference
cohen.d(midmeanVecT4$midmeanLogError, midmeanVecT2$midmeanLogError) ## smallest position-length difference

### Repeat for raw absolute errors (to address any log interpretations) - first calculate abs vals

calc_raw_absErrors <- function(df, trueVals) {
  raw_absErrors <- matrix(, nrow = nrow(df), ncol = ncol(df)) # create blank matrix
  for(i in 1:nrow(df)) { # loop through rows
    for(j in 1:ncol(df)) { # loop through cols
      raw_absErrors[[i, j]] <- abs(df[[i, j]] - trueVals[[j,3]]) # fill correct space in matrix with raw error value
    }}
  return(raw_absErrors)
}

raw_abs_errorList <- lapply(
  chartTypes,
  function(ct){
    
    calc_raw_absErrors(
      estimatesList[[paste0("T", ct)]],
      trueValsList[[paste0("T", ct)]]
    )
    
  }
)

names(raw_abs_errorList) <- paste0("T", chartTypes)

raw_abs_midmeanList <- lapply(
  raw_abs_errorList,
  calcMidmeans
)

raw_abs_allMidmeans <- bind_rows(
  lapply(seq_along(chartTypes), function(i){
    
    data.frame(
      chartType = paste0("T", chartTypes[i]),
      truePercent = trueValsList[[i]]$trueRatio,
      midmean_absRawError = raw_abs_midmeanList[[i]]
    )
    
  })
)

raw_abs_meanVec <- sapply(
  raw_abs_midmeanList,
  mean
)

rawmidmeanVecT1 <-raw_abs_allMidmeans %>% 
  filter(raw_abs_allMidmeans$chartType == "T1")

rawmidmeanVecT2 <- raw_abs_allMidmeans %>%
  filter(raw_abs_allMidmeans$chartType == "T2")

rawmidmeanVecT3 <- raw_abs_allMidmeans %>%
  filter(raw_abs_allMidmeans$chartType == "T3")

rawmidmeanVecT4 <- raw_abs_allMidmeans %>%
  filter(raw_abs_allMidmeans$chartType == "T4")

rawmidmeanVecT5 <- raw_abs_allMidmeans %>%
  filter(raw_abs_allMidmeans$chartType == "T5")

cohen.d(rawmidmeanVecT5$midmean_absRawError, rawmidmeanVecT1$midmean_absRawError) ## largest difference
cohen.d(rawmidmeanVecT4$midmean_absRawError, rawmidmeanVecT2$midmean_absRawError) ## smallest position-length difference


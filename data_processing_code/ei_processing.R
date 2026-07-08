rm(list = ls())
library(wru)
library(tidyverse)
library(reshape)
library(readr)
library(purrr)

#################################################
##                  constants                  ##
#################################################

# focal election
focalElection <- 'General_2024_11_05' 
#'Primary_2022_06_07', 'General_2022_11_08', 'General_2024_11_05', 'Primary_2024_03_05'

# prediction variables
predVars <- c('Party', 'Gender', 'multiFamily',
              'pred.whi', 'pred.bla', 'pred.his', 'pred.asi',
              paste0('BallotType_', focalElection), 'Voters_Age')

# simplify age?
simplifyAge <- TRUE

# thresholds
voterThreshold <- 5

# construct suffix from focal election
if(focalElection == 'General_2022_11_08') {
  suffix <- '2022g'
  predVars <- c(predVars, c('General_2020_11_03', 'General_2018_11_06'))
  
} else if(focalElection == 'Primary_2022_06_07') {
  suffix <- '2022p'
  predVars <- c(predVars, c('General_2020_11_03', 'General_2018_11_06'))
  
} else if(focalElection == 'General_2024_11_05') {
  suffix <- '2024g'
  predVars <- c(predVars, c('General_2022_11_08', 'General_2020_11_03'))
  
} else if(focalElection == 'Primary_2024_03_05') {
  suffix <- '2024p'
  predVars <- c(predVars, c('General_2022_11_08', 'General_2020_11_03'))
}

# derived constants
year <- substr(suffix, 0, 4)
PREC <- paste0("Agg_Precinct_", suffix)

#################################################
##                  data prep                  ##
#################################################

# load the voter file 
setwd("~/Dropbox/Active Research/LA Reform Measures/JRSS-A Final Analysis")
load(paste0("processed_data/la_data_", year, ".RData"))
laData <- get(paste0("laData_", year))

# filter to voters
voters <- laData[!is.na(laData[[focalElection]]),]
voters[[paste0("BallotType_", focalElection)]] <- factor(ifelse(is.na(voters[[paste0("BallotType_", focalElection)]]) |
                                                                  voters[[paste0("BallotType_", focalElection)]] != "Absentee", 
                                                                "In-Person", "Absentee"))

# simplify party and age
voters$Party <- factor(ifelse(voters$Parties_Description == "Democratic", "D",
                              ifelse(voters$Parties_Description == "Republican", "R", "I")))
voters$Gender <- factor(ifelse(is.na(voters$Voters_Gender) | voters$Voters_Gender == 'F', 'F', 'M'))

# simplify elections
for(election in predVars[grep('^General', predVars)]) {
  voters[[election]] <- ifelse(is.na(voters[[election]]), 0, 1)
}

# simplify age
if(simplifyAge) {
  voters$Voters_Age <- cut(voters$Voters_Age, c(17, 29, 39, 49, 59, 69, 79, Inf))
  voters$Voters_Age[is.na(voters$Voters_Age)] <- '(49,59]'
}

# add multi family predictor
regex_simple <- "(?i)\\b(?:apt|unit|suite|ste|bldg|fl|floor)\\b|\\B#\\s*\\w+"
voters$multiFamily <- as.numeric(grepl(regex_simple, 
                                       voters$Residence_Addresses_AddressLine, perl = TRUE))

########################################################
##                 build the datasets                 ##
########################################################

# get unique precinct lists
allPrecincts <- names((t <- table(voters[[PREC]]))[t > voterThreshold])

# iterate through precincts
cntr <- 1
eiData <- lapply(allPrecincts, FUN = function(precinct) {
  
  if(cntr %% 100 == 0)
    print(paste0(round(100*cntr/length(allPrecincts)), '% complete'))
  cntr <<- cntr + 1
  
  # build the VBM grouping 
  vbmRows <- voters[voters[[PREC]] == precinct & 
                      voters[[paste0("BallotType_", focalElection)]] == "Absentee",]
  vbmData <- model.matrix(as.formula(paste("~ ", paste(predVars, collapse = ' + '))), data = vbmRows)
  vbmEntry <- list(mm = vbmData, ids = vbmRows$LALVOTERID, 
                   precinct = precinct, method = 'vbm', district = vbmRows$district)
  
  # build the voted-in-person grouping 
  vipRows <- voters[voters[[PREC]] == precinct & 
                      voters[[paste0("BallotType_", focalElection)]] == "In-Person",]
  vipData <- model.matrix(as.formula(paste("~ ", paste(predVars, collapse = ' + '))), data = vipRows)
  vipEntry <- list(mm = vipData, ids = vipRows$LALVOTERID, 
                   precinct = precinct, method = 'vip', district = vipRows$district)
  
  # return the data
  return(list(vbmEntry, vipEntry))
})
eiData <- unlist(eiData, recursive = FALSE)
eiData <- eiData[sapply(eiData, FUN = function(x) {nrow(x$mm) > voterThreshold})]

# save the data
save(eiData, file = paste0("processed_data/eiData_", suffix, ".RData"))


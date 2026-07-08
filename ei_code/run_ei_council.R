rm(list = ls())
library(wru)
library(tidyverse)
library(reshape)
library(readr)
library(purrr)
library(readr)

setwd("~/Dropbox/Active Research/LA Reform Measures/JRSS-A Final Analysis/")
source("ei_code/helper_functions.R")
source("ei_code/helper_functions_2.R")

# constants
elections <- c('2022p', '2022g', '2024p', '2024g')

# pull in the election results 
allFiles <- list.files("external_data/election_data/")

################################################
##     iterate through the four elections     ##
################################################

summary <- lapply(elections, FUN = function(election) {
  
  print(election)
  
  # load the relevant ei data
  load(paste0("processed_data/eiData_", election, ".RData"))

  # extract the relevant results files 
  resultsFiles <- allFiles[grepl(paste0("CD.+", election), allFiles)]
  electionResults <- read_csv(paste0("external_data/election_data/", resultsFiles[1]))
  
  for(f in resultsFiles[-1]) {
    council <- read_csv(paste0("external_data/election_data/", f))
    electionResults <- full_join(electionResults, council, by = c("Precinct", "Type", "Ballots"))
  }
  
  # append the relevant vote tallies to the EI Data
  eiData <- lapply(eiData, FUN = function(x) {
    
    # pull the vote tallies
    if(x$method == 'vbm')
      tallies <- electionResults[electionResults$Precinct == x$precinct &
                                   electionResults$Type == 'VBM PORTION',]
    else if(x$method == 'vip')
      tallies <- electionResults[electionResults$Precinct == x$precinct &
                                   electionResults$Type == 'POLLING PLACE',]
    
    # append the appropriate values
    i <- seq(4, ncol(tallies), by = 2)
    shares <- setNames(as.data.frame(Map(function(a,b) a/(a+b) * nrow(x$mm), 
                                         tallies[i], tallies[i+1])), names(tallies)[i])
    
    x$shares <- shares
    x
    
  })
  eiData <- eiData[sapply(eiData, FUN = function(x) {nrow(x$shares)}) == 1]
  
  # build a data frame
  df <- bind_rows(lapply(eiData, \(x) {
    tibble(
      id = x$id,
      district = as.numeric(x$district)
    ) %>%
      bind_cols(as.data.frame(x$mm))
  }))
  
  for(race in names(eiData[[1]]$shares)) {
    df[[race]] <- fit_ei_model(eiData, race)
  }
  
  df$winnerProb <- do.call(coalesce, as.list(df[,names(eiData[[1]]$shares)]))
  df[,grep('id|district|pred|winnerProb', names(df))]
})

####################################################
##          extract aggregate statistics          ##
####################################################

winnerElectorate <- do.call(rbind, summary)

# dedup
winnerElectorate <- winnerElectorate %>%
  distinct(id, .keep_all = TRUE)
dim(winnerElectorate)

# % of voters selecting winning candidate
winnerElectorate %>%
  summarize(
    across(pred.whi:pred.asi, mean, na.rm = TRUE)
  )

# % of voters selecting winning candidate
winnerElectorate %>%
  group_by(district) %>% 
  summarize(
    across(pred.whi:pred.asi, mean, na.rm = TRUE)
  )

winnerElectorate %>%
  group_by(district) %>%
  summarise(
    asiPerc = mean(pred.asi),
    blaPerc = mean(pred.bla),
    across(pred.whi:pred.asi,
           \(x) sum(x * winnerProb) / sum(x))
  ) %>%
  arrange(-asiPerc)

winnerElectorate %>%
  summarise(
    across(pred.whi:pred.asi,
           \(x) sum(x * winnerProb) / sum(x))
  )


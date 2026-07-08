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

electionSet <- '2022g'

#################################################
##                preliminaries                ##
#################################################

# load the EI Data
load(paste0("processed_data/eiData_", electionSet, ".RData"))

# pull in the election results 
allFiles <- list.files("external_data/election_data/")
resultsFile <- allFiles[grepl(paste0("Citywide", ".+", electionSet), allFiles)]
electionResults <- read_csv(file = paste0("external_data/election_data/", resultsFile))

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

##################################################
##              fit the EI models               ##
##################################################

df <- data.frame(do.call(rbind, lapply(eiData, FUN = function(x) {
  
  cbind(x$mm, district = as.numeric(x$district))
})))

# add the scores
df$Bass <- fit_ei_model(eiData, 'Mayor_Bass')
df$Newsom <- fit_ei_model(eiData, 'Gov_Newsom')
df$Padilla <- fit_ei_model(eiData, 'Sen_Padilla')
df$Prop1 <- fit_ei_model(eiData, 'Prop1_Yes')
df$Feldstein_Soto <- fit_ei_model(eiData, 'CityAtt_Feldstein_Soto')
df$Mejia <- fit_ei_model(eiData, 'Controller_Mejia')
df$ULA <- fit_ei_model(eiData, 'ULA_Yes')

###################################################
##         support by race for key races         ##
###################################################

races <- c("Bass", "Feldstein_Soto", "ULA")
race_cols <- c("pred.whi", "pred.his", "pred.asi", "pred.bla")

support_by_race <- map_dfr(races, \(r) {
  tibble(
    contest = r,
    across_race = race_cols,
    support = map_dbl(race_cols, \(g)
                      sum(df[[g]] * df[[r]], na.rm = TRUE) / sum(df[[g]], na.rm = TRUE)
    )
  )
})
support_by_race %>%
  pivot_wider(names_from = contest,
              values_from = support)

support_by_race_by_district <- map_dfr(races, \(r) {
  df %>%
    group_by(district) %>%
    summarise(
      contest = r,
      across(all_of(race_cols),
             \(g) sum(g * .data[[r]], na.rm = TRUE) / sum(g, na.rm = TRUE)),
      .groups = "drop"
    )
})

support_by_race_by_district %>%
  filter(contest == "Bass")

###################################################
##         support by race for key races         ##
###################################################

winner_support <- map_dfr(races, \(r) {
  
  tmp <- df %>%
    group_by(district) %>%
    mutate(
      winner_is_dem = mean(.data[[r]], na.rm = TRUE) >= .5,
      winner_support = ifelse(winner_is_dem, .data[[r]], 1 - .data[[r]])
    ) %>%
    ungroup()
  
  tibble(
    race = r,
    pred.whi = sum(tmp$pred.whi * tmp$winner_support) / sum(tmp$pred.whi),
    pred.his = sum(tmp$pred.his * tmp$winner_support) / sum(tmp$pred.his),
    pred.asi = sum(tmp$pred.asi * tmp$winner_support) / sum(tmp$pred.asi),
    pred.bla = sum(tmp$pred.bla * tmp$winner_support) / sum(tmp$pred.bla)
  )
})
winner_support

winner_support %>%
  pivot_longer(-race,
               names_to = "group",
               values_to = "support") %>%
  ggplot(aes(x = race, y = support)) +
  geom_col() +
  facet_wrap(~group, ncol = 2) +
  theme_bw() +
  coord_flip() +
  labs(x = NULL,
       y = "Support for district winner")

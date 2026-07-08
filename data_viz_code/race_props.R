rm(list = ls())
library(wru)
library(tidyverse)
library(reshape)

#################################################
##                preliminaries                ##
#################################################

# set the working directory
setwd("~/Dropbox/Active Research/LA Reform Measures/JRSS-A Final Analysis")

# load the census data
load("external_data/caCensusData_2020.rdata")

# load the 2022 and 2024 voter files 
load("processed_data/la_data_2022.RData")
load("processed_data/la_data_2024.RData")

######################################################
##              get the city aggregates             ##
######################################################

# get unique block-district combos
laCityBlocks <- laData_2022 %>%
  group_by(tract = as.character(tract), 
           block = as.character(block)) %>%
  summarise(n_in_district = n(), .groups = "drop")

# match to the census data
laCityBlocks <- left_join(laCityBlocks, caData_2020$CA$block, by = c('tract', 'block'))

# what are the racial distributions?
laRacialDistributions <- laCityBlocks %>%
  summarise(white = sum(P12I_001N, na.rm = TRUE), 
            black = sum(P12J_001N, na.rm = TRUE), 
            his = sum(P12H_001N, na.rm = TRUE), 
            asi = sum((P12L_001N + P12M_001N), na.rm = TRUE), 
            other = sum((P12K_001N + P12N_001N + P12O_001N), na.rm = TRUE)) %>%
  mutate(total = rowSums(across(c(white, black, his, asi, other)))) %>%
  summarise(category = 'residents',
            white = white/total, black = black/total,
            his = his/total, asi = asi/total, other = other/total)

#######################################################
##              get the 2022 aggregates              ##
#######################################################

# let's combine all the data
regVoters22 <- laData_2022 %>%
  summarise(white = sum(pred.whi, na.rm = TRUE), black = sum(pred.bla, na.rm = TRUE), 
            his = sum(pred.his, na.rm = TRUE), asi = sum(pred.asi, na.rm = TRUE), 
            other = sum(pred.oth, na.rm = TRUE)) %>%
  mutate(total = rowSums(across(c(white, black, his, asi, other)))) %>%
  summarise(category = 'reg\nvoters\n2022',
            white = white/total, black = black/total,
            his = his/total, asi = asi/total, other = other/total)

genVoters22 <- laData_2022 %>%
  filter(!is.na(General_2022_11_08)) %>%
  summarise(white = sum(pred.whi, na.rm = TRUE), black = sum(pred.bla, na.rm = TRUE), 
            his = sum(pred.his, na.rm = TRUE), asi = sum(pred.asi, na.rm = TRUE), 
            other = sum(pred.oth, na.rm = TRUE)) %>%
  mutate(total = rowSums(across(c(white, black, his, asi, other)))) %>%
  summarise(category = 'general\nvoters\n2022',
            white = white/total, black = black/total,
            his = his/total, asi = asi/total, other = other/total)

primaryVoters22 <- laData_2022 %>%
  filter(!is.na(Primary_2022_06_07)) %>%
  summarise(white = sum(pred.whi, na.rm = TRUE), black = sum(pred.bla, na.rm = TRUE), 
            his = sum(pred.his, na.rm = TRUE), asi = sum(pred.asi, na.rm = TRUE), 
            other = sum(pred.oth, na.rm = TRUE)) %>%
  mutate(total = rowSums(across(c(white, black, his, asi, other)))) %>%
  summarise(category = 'primary\nvoters\n2022',
            white = white/total, black = black/total,
            his = his/total, asi = asi/total, other = other/total)

#######################################################
##              get the 2024 aggregates              ##
#######################################################

# let's combine all the data
regVoters24 <- laData_2024 %>%
  summarise(white = sum(pred.whi, na.rm = TRUE), black = sum(pred.bla, na.rm = TRUE), 
            his = sum(pred.his, na.rm = TRUE), asi = sum(pred.asi, na.rm = TRUE), 
            other = sum(pred.oth, na.rm = TRUE)) %>%
  mutate(total = rowSums(across(c(white, black, his, asi, other)))) %>%
  summarise(category = 'reg\nvoters\n2024',
            white = white/total, black = black/total,
            his = his/total, asi = asi/total, other = other/total)

genVoters24 <- laData_2024 %>%
  filter(!is.na(General_2024_11_05)) %>%
  summarise(white = sum(pred.whi, na.rm = TRUE), black = sum(pred.bla, na.rm = TRUE), 
            his = sum(pred.his, na.rm = TRUE), asi = sum(pred.asi, na.rm = TRUE), 
            other = sum(pred.oth, na.rm = TRUE)) %>%
  mutate(total = rowSums(across(c(white, black, his, asi, other)))) %>%
  summarise(category = 'general\nvoters\n2024',
            white = white/total, black = black/total,
            his = his/total, asi = asi/total, other = other/total)

primaryVoters24 <- laData_2024 %>%
  filter(!is.na(Primary_2024_03_05)) %>%
  summarise(white = sum(pred.whi, na.rm = TRUE), black = sum(pred.bla, na.rm = TRUE), 
            his = sum(pred.his, na.rm = TRUE), asi = sum(pred.asi, na.rm = TRUE), 
            other = sum(pred.oth, na.rm = TRUE)) %>%
  mutate(total = rowSums(across(c(white, black, his, asi, other)))) %>%
  summarise(category = 'primary\nvoters\n2024',
            white = white/total, black = black/total,
            his = his/total, asi = asi/total, other = other/total)

################################################
##              make the dataset              ##
################################################

# build the dataset
finalData <- bind_rows(laRacialDistributions, 
                       regVoters22, genVoters22, primaryVoters22,
                       genVoters24, primaryVoters24 ) %>%
  pivot_longer(cols = c('white', 'black', 'his', 'asi', 'other'),
               names_to = 'race', values_to = 'proportion')
names(finalData)[1] <- c('group')

# replace the race names
finalData$race <- ifelse(finalData$race == 'white', 'White',
                         ifelse(finalData$race == 'black', 'Black',
                                ifelse(finalData$race == 'his', 'Hispanic',
                                       ifelse(finalData$race == 'asi', 'Asian', 'Other'))))

finalData$race <- factor(finalData$race,
                         levels = c('Hispanic', 'White', 'Asian',
                                    'Black', 'Other'))
finalData$group[finalData$group == 'residents'] <- 'residents\n2020'
finalData$group <- factor(finalData$group, 
                          c('residents\n2020', 'reg\nvoters\n2022', 
                            'general\nvoters\n2024', 'general\nvoters\n2022',
                            'primary\nvoters\n2024', 'primary\nvoters\n2022'))

###############################################
##              plot everything              ##
###############################################

finalData %>%
  ggplot(aes(fill = race, x = group, y = 100 * proportion)) + 
  geom_bar(stat = "identity") +
  geom_text(aes(label = scales::percent(proportion, accuracy = 1)),
            position = position_stack(vjust = 0.5), 
            size = 5, color = "black") +  # bigger labels
  xlab("Group") + 
  ylab("Proportion of Group (%)") + 
  labs(fill = "Racial Group") +
  scale_fill_brewer(palette = "Set2") +
  theme_minimal(base_size = 16) +   # makes all text bigger
  ggtitle("LA City Electoral Racial Distributions") +
  theme(axis.text.x = element_text(angle = 0, hjust = 0.5))

ggsave("la_city_electoral_racial_distributions.pdf",
       width = 8,
       height = 5,
       units = "in")

#######################################################
##         electorates that chose councilors         ## 
#######################################################

# create numeric council district variable
laData_2022$CD <- as.numeric(gsub("LOS ANGELES CITY CNCL ", "", 
                                  laData_2022$City_Council_Commissioner_District))

laData_2024$CD <- as.numeric(gsub("LOS ANGELES CITY CNCL ", "", 
                                  laData_2024$City_Council_Commissioner_District))

# voters who selected councilors
councilSelectors <- bind_rows(
  laData_2022 %>%
    filter(CD %in% c(1, 3, 7, 9),
           !is.na(Primary_2022_06_07)),
  
  laData_2022 %>%
    filter(CD %in% c(5, 11, 13, 15),
           !is.na(General_2022_11_08)),
  
  laData_2024 %>%
    filter(CD %in% c(4, 6, 8, 12),
           !is.na(Primary_2024_03_05)),
  
  laData_2024 %>%
    filter(CD %in% c(2, 10, 14),
           !is.na(General_2024_11_05))
)

# drop duplicate voters, which also removes people observed in both files
# e.g., people who may have moved districts between 2022 and 2024
councilSelectors <- councilSelectors %>%
  distinct(LALVOTERID, .keep_all = TRUE)

# aggregate demographics of council-selecting electorate
councilSelectorDemographics <- councilSelectors %>%
  summarise(
    white = sum(pred.whi, na.rm = TRUE),
    black = sum(pred.bla, na.rm = TRUE),
    his   = sum(pred.his, na.rm = TRUE),
    asi   = sum(pred.asi, na.rm = TRUE),
    other = sum(pred.oth, na.rm = TRUE)
  ) %>%
  mutate(total = rowSums(across(c(white, black, his, asi, other)))) %>%
  summarise(
    category = "council\nselectors",
    white = white / total,
    black = black / total,
    his   = his / total,
    asi   = asi / total,
    other = other / total
  )

# make the table
table1 <- tibble(
  `Demographic Group` = c("Total", "Hispanic", "White", "Asian", "Black"),
  `LA Population (2020)` = c(
    scales::comma(round(sum(laCityBlocks$P12H_001N +
                              laCityBlocks$P12I_001N +
                              laCityBlocks$P12J_001N +
                              laCityBlocks$P12K_001N +
                              laCityBlocks$P12L_001N +
                              laCityBlocks$P12M_001N +
                              laCityBlocks$P12N_001N +
                              laCityBlocks$P12O_001N))),
    scales::percent(laRacialDistributions$his, accuracy = 1),
    scales::percent(laRacialDistributions$white, accuracy = 1),
    scales::percent(laRacialDistributions$asi, accuracy = 1),
    scales::percent(laRacialDistributions$black, accuracy = 1)
  ),
  `City Council Electorates (2022, 2024)` = c(
    scales::comma(nrow(councilSelectors)),
    scales::percent(councilSelectorDemographics$his, accuracy = 1),
    scales::percent(councilSelectorDemographics$white, accuracy = 1),
    scales::percent(councilSelectorDemographics$asi, accuracy = 1),
    scales::percent(councilSelectorDemographics$black, accuracy = 1)
  )
)

table1

rm(list = ls())
library(wru)
library(tidyverse)
library(reshape)
library(cvap)

#################################################
##                 constants                   ##
#################################################

# choose which columns to include in table1
# options: "population", "cvap", "registered_voters", "council_electorates"
table1_cols <- c(
  "population",
  "cvap",
  "registered_voters",
  "council_electorates"
)

#################################################
##                preliminaries                ##
#################################################

setwd("~/Dropbox/Active Research/LA Reform Measures/JRSS-A Final Analysis")

load("external_data/caCensusData_2020.rdata")
load("processed_data/la_data_2022.RData")
load("processed_data/la_data_2024.RData")

######################################################
##              get the city aggregates             ##
######################################################

laCityBlocks <- laData_2022 %>%
  group_by(
    tract = as.character(tract),
    block = as.character(block)
  ) %>%
  summarise(n_in_district = n(), .groups = "drop")

laCityBlocks <- left_join(
  laCityBlocks,
  caData_2020$CA$block,
  by = c("tract", "block")
)

laRacialDistributions <- laCityBlocks %>%
  summarise(
    white = sum(P12I_001N, na.rm = TRUE),
    black = sum(P12J_001N, na.rm = TRUE),
    his   = sum(P12H_001N, na.rm = TRUE),
    asi   = sum(P12L_001N + P12M_001N, na.rm = TRUE),
    other = sum(P12K_001N + P12N_001N + P12O_001N, na.rm = TRUE)
  ) %>%
  mutate(total = rowSums(across(c(white, black, his, asi, other)))) %>%
  summarise(
    category = "residents",
    white = white / total,
    black = black / total,
    his   = his / total,
    asi   = asi / total,
    other = other / total
  )

la_population_total <- laCityBlocks %>%
  summarise(
    total = sum(
      P12H_001N + P12I_001N + P12J_001N +
        P12K_001N + P12L_001N + P12M_001N +
        P12N_001N + P12O_001N,
      na.rm = TRUE
    )
  ) %>%
  pull(total)

######################################################
##              get city CVAP aggregate             ##
######################################################

ca_places_cvap <- cvap_get(
  state = "CA",
  year = 2022,
  geography = "place"
)

la_cvap <- ca_places_cvap %>%
  filter(GEOID == "0644000")

la_cvap_total <- la_cvap$cvap

laCVAPRacialDistributions <- tibble(
  category = "cvap",
  white = la_cvap$cvap_white / la_cvap$cvap,
  black = la_cvap$cvap_black / la_cvap$cvap,
  his   = la_cvap$cvap_hisp / la_cvap$cvap,
  asi   = (la_cvap$cvap_asian + la_cvap$cvap_nhpi) / la_cvap$cvap,
  other = (la_cvap$cvap_aian + la_cvap$cvap_two + la_cvap$cvap_other) / la_cvap$cvap
)

#######################################################
##              get the 2022 aggregates              ##
#######################################################

regVoters22 <- laData_2022 %>%
  summarise(
    white = sum(pred.whi, na.rm = TRUE),
    black = sum(pred.bla, na.rm = TRUE),
    his   = sum(pred.his, na.rm = TRUE),
    asi   = sum(pred.asi, na.rm = TRUE),
    other = sum(pred.oth, na.rm = TRUE)
  ) %>%
  mutate(total = rowSums(across(c(white, black, his, asi, other)))) %>%
  summarise(
    category = "reg\nvoters\n2022",
    white = white / total,
    black = black / total,
    his   = his / total,
    asi   = asi / total,
    other = other / total
  )

genVoters22 <- laData_2022 %>%
  filter(!is.na(General_2022_11_08)) %>%
  summarise(
    white = sum(pred.whi, na.rm = TRUE),
    black = sum(pred.bla, na.rm = TRUE),
    his   = sum(pred.his, na.rm = TRUE),
    asi   = sum(pred.asi, na.rm = TRUE),
    other = sum(pred.oth, na.rm = TRUE)
  ) %>%
  mutate(total = rowSums(across(c(white, black, his, asi, other)))) %>%
  summarise(
    category = "general\nvoters\n2022",
    white = white / total,
    black = black / total,
    his   = his / total,
    asi   = asi / total,
    other = other / total
  )

primaryVoters22 <- laData_2022 %>%
  filter(!is.na(Primary_2022_06_07)) %>%
  summarise(
    white = sum(pred.whi, na.rm = TRUE),
    black = sum(pred.bla, na.rm = TRUE),
    his   = sum(pred.his, na.rm = TRUE),
    asi   = sum(pred.asi, na.rm = TRUE),
    other = sum(pred.oth, na.rm = TRUE)
  ) %>%
  mutate(total = rowSums(across(c(white, black, his, asi, other)))) %>%
  summarise(
    category = "primary\nvoters\n2022",
    white = white / total,
    black = black / total,
    his   = his / total,
    asi   = asi / total,
    other = other / total
  )

#######################################################
##              get the 2024 aggregates              ##
#######################################################

regVoters24 <- laData_2024 %>%
  summarise(
    white = sum(pred.whi, na.rm = TRUE),
    black = sum(pred.bla, na.rm = TRUE),
    his   = sum(pred.his, na.rm = TRUE),
    asi   = sum(pred.asi, na.rm = TRUE),
    other = sum(pred.oth, na.rm = TRUE)
  ) %>%
  mutate(total = rowSums(across(c(white, black, his, asi, other)))) %>%
  summarise(
    category = "reg\nvoters\n2024",
    white = white / total,
    black = black / total,
    his   = his / total,
    asi   = asi / total,
    other = other / total
  )

genVoters24 <- laData_2024 %>%
  filter(!is.na(General_2024_11_05)) %>%
  summarise(
    white = sum(pred.whi, na.rm = TRUE),
    black = sum(pred.bla, na.rm = TRUE),
    his   = sum(pred.his, na.rm = TRUE),
    asi   = sum(pred.asi, na.rm = TRUE),
    other = sum(pred.oth, na.rm = TRUE)
  ) %>%
  mutate(total = rowSums(across(c(white, black, his, asi, other)))) %>%
  summarise(
    category = "general\nvoters\n2024",
    white = white / total,
    black = black / total,
    his   = his / total,
    asi   = asi / total,
    other = other / total
  )

primaryVoters24 <- laData_2024 %>%
  filter(!is.na(Primary_2024_03_05)) %>%
  summarise(
    white = sum(pred.whi, na.rm = TRUE),
    black = sum(pred.bla, na.rm = TRUE),
    his   = sum(pred.his, na.rm = TRUE),
    asi   = sum(pred.asi, na.rm = TRUE),
    other = sum(pred.oth, na.rm = TRUE)
  ) %>%
  mutate(total = rowSums(across(c(white, black, his, asi, other)))) %>%
  summarise(
    category = "primary\nvoters\n2024",
    white = white / total,
    black = black / total,
    his   = his / total,
    asi   = asi / total,
    other = other / total
  )

################################################
##              make the dataset              ##
################################################

finalData <- bind_rows(
  laRacialDistributions,
  regVoters22, genVoters22, primaryVoters22,
  genVoters24, primaryVoters24
) %>%
  pivot_longer(
    cols = c("white", "black", "his", "asi", "other"),
    names_to = "race",
    values_to = "proportion"
  )

names(finalData)[1] <- c("group")

finalData$race <- ifelse(
  finalData$race == "white", "White",
  ifelse(
    finalData$race == "black", "Black",
    ifelse(
      finalData$race == "his", "Hispanic",
      ifelse(finalData$race == "asi", "Asian", "Other")
    )
  )
)

finalData$race <- factor(
  finalData$race,
  levels = c("Hispanic", "White", "Asian", "Black", "Other")
)

finalData$group[finalData$group == "residents"] <- "residents\n2020"

finalData$group <- factor(
  finalData$group,
  c(
    "residents\n2020",
    "reg\nvoters\n2022",
    "general\nvoters\n2024",
    "general\nvoters\n2022",
    "primary\nvoters\n2024",
    "primary\nvoters\n2022"
  )
)

################################################
##           make the LA-wide plots           ##
################################################

finalData %>%
  ggplot(aes(fill = race, x = group, y = 100 * proportion)) +
  geom_bar(stat = "identity") +
  geom_text(
    aes(label = scales::percent(proportion, accuracy = 1)),
    position = position_stack(vjust = 0.5),
    size = 5,
    color = "black"
  ) +
  xlab("Group") +
  ylab("Proportion of Group (%)") +
  labs(fill = "Racial Group") +
  scale_fill_brewer(palette = "Set2") +
  theme_minimal(base_size = 16) +
  ggtitle("LA City Electoral Racial Distributions") +
  theme(axis.text.x = element_text(angle = 0, hjust = 0.5))

ggsave(
  "../JRSS-A Submission/fig/la_city_electoral_racial_distributions.pdf",
  width = 8,
  height = 5.5,
  units = "in"
)

######################################################
##         make the district-specific plots         ##
######################################################

# district-specific data prep
districtData <- bind_rows(
  laData_2022 %>%
    mutate(group = "reg\nvoters\n2022") %>%
    group_by(district = district, group) %>%
    summarise(
      white = sum(pred.whi, na.rm = TRUE),
      black = sum(pred.bla, na.rm = TRUE),
      his   = sum(pred.his, na.rm = TRUE),
      asi   = sum(pred.asi, na.rm = TRUE),
      other = sum(pred.oth, na.rm = TRUE),
      .groups = "drop"
    ),
  
  laData_2022 %>%
    filter(!is.na(General_2022_11_08)) %>%
    mutate(group = "general\nvoters\n2022") %>%
    group_by(district, group) %>%
    summarise(
      white = sum(pred.whi, na.rm = TRUE),
      black = sum(pred.bla, na.rm = TRUE),
      his   = sum(pred.his, na.rm = TRUE),
      asi   = sum(pred.asi, na.rm = TRUE),
      other = sum(pred.oth, na.rm = TRUE),
      .groups = "drop"
    ),
  
  laData_2022 %>%
    filter(!is.na(Primary_2022_06_07)) %>%
    mutate(group = "primary\nvoters\n2022") %>%
    group_by(district, group) %>%
    summarise(
      white = sum(pred.whi, na.rm = TRUE),
      black = sum(pred.bla, na.rm = TRUE),
      his   = sum(pred.his, na.rm = TRUE),
      asi   = sum(pred.asi, na.rm = TRUE),
      other = sum(pred.oth, na.rm = TRUE),
      .groups = "drop"
    ),
  
  laData_2024 %>%
    filter(!is.na(General_2024_11_05)) %>%
    mutate(group = "general\nvoters\n2024") %>%
    group_by(district, group) %>%
    summarise(
      white = sum(pred.whi, na.rm = TRUE),
      black = sum(pred.bla, na.rm = TRUE),
      his   = sum(pred.his, na.rm = TRUE),
      asi   = sum(pred.asi, na.rm = TRUE),
      other = sum(pred.oth, na.rm = TRUE),
      .groups = "drop"
    ),
  
  laData_2024 %>%
    filter(!is.na(Primary_2024_03_05)) %>%
    mutate(group = "primary\nvoters\n2024") %>%
    group_by(district, group) %>%
    summarise(
      white = sum(pred.whi, na.rm = TRUE),
      black = sum(pred.bla, na.rm = TRUE),
      his   = sum(pred.his, na.rm = TRUE),
      asi   = sum(pred.asi, na.rm = TRUE),
      other = sum(pred.oth, na.rm = TRUE),
      .groups = "drop"
    )
) %>%
  mutate(
    total = white + black + his + asi + other,
    white = white / total,
    black = black / total,
    his   = his / total,
    asi   = asi / total,
    other = other / total
  ) %>%
  pivot_longer(
    cols = c(white, black, his, asi, other),
    names_to = "race",
    values_to = "proportion"
  )


districtData <- districtData %>%
  mutate(
    group = factor(
      group,
      levels = c(
        "reg\nvoters\n2022",
        "general\nvoters\n2024",
        "general\nvoters\n2022",
        "primary\nvoters\n2024",
        "primary\nvoters\n2022"
      )
    ),
    race = recode(
      race,
      white = "White",
      black = "Black",
      his   = "Hispanic",
      asi   = "Asian",
      other = "Other"
    ),
    race = factor(
      race,
      levels = c("Hispanic", "White", "Asian", "Black", "Other")
    )
  )

# make the plot
districtData %>%
  mutate(
    label = ifelse(
      proportion >= 0.10,
      scales::percent(proportion, accuracy = 1),
      ""
    )
  ) %>%
  ggplot(aes(x = group, y = 100 * proportion, fill = race)) +
  geom_col() +
  geom_text(
    aes(label = label),
    position = position_stack(vjust = 0.5),
    size = 2.5
  ) +
  facet_wrap(
    ~district,
    nrow = 5,
    ncol = 3,
    labeller = labeller(district = function(x) paste("District", x))
  ) +
  scale_fill_brewer(palette = "Set2") +
  labs(
    x = "Group",
    y = "Proportion of Group (%)",
    fill = "Racial Group"
  ) +
  ggtitle("LA City Electoral Racial Distributions by Council District") +
  theme_minimal(base_size = 10) +
  theme(
    axis.text.x = element_text(angle = 0, hjust = 0.5),
    legend.position = "bottom",
    strip.text = element_text(face = "bold")
  )

ggsave(
  "../JRSS-A Submission/fig/la_city_electoral_racial_distributions_by_cd.pdf",
  width = 8,
  height = 9,
  units = "in"
)

#######################################################
##         electorates that chose councilors         ##
#######################################################

laData_2022$CD <- as.numeric(gsub(
  "LOS ANGELES CITY CNCL ", "",
  laData_2022$City_Council_Commissioner_District
))

laData_2024$CD <- as.numeric(gsub(
  "LOS ANGELES CITY CNCL ", "",
  laData_2024$City_Council_Commissioner_District
))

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

councilSelectors <- councilSelectors %>%
  distinct(LALVOTERID, .keep_all = TRUE)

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

#######################################################
##       registered voter demographics, 2022         ##
#######################################################

registeredVoterDemographics22 <- laData_2022 %>%
  summarise(
    white = sum(pred.whi, na.rm = TRUE),
    black = sum(pred.bla, na.rm = TRUE),
    his   = sum(pred.his, na.rm = TRUE),
    asi   = sum(pred.asi, na.rm = TRUE),
    other = sum(pred.oth, na.rm = TRUE)
  ) %>%
  mutate(total = rowSums(across(c(white, black, his, asi, other)))) %>%
  summarise(
    total = nrow(laData_2022),
    white = white / total,
    black = black / total,
    his   = his / total,
    asi   = asi / total,
    other = other / total
  )

#######################################################
##                  make table 1                     ##
#######################################################

table1_base <- tibble(
  `Demographic Group` = c("Total", "Hispanic", "White", "Asian", "Black", "Other")
)

table1_population <- tibble(
  `LA Population (2020)` = c(
    scales::comma(round(la_population_total)),
    scales::percent(laRacialDistributions$his, accuracy = 1),
    scales::percent(laRacialDistributions$white, accuracy = 1),
    scales::percent(laRacialDistributions$asi, accuracy = 1),
    scales::percent(laRacialDistributions$black, accuracy = 1),
    scales::percent(laRacialDistributions$other, accuracy = 1)
  )
)

table1_cvap <- tibble(
  `LA CVAP (2022)` = c(
    scales::comma(round(la_cvap_total)),
    scales::percent(laCVAPRacialDistributions$his, accuracy = 1),
    scales::percent(laCVAPRacialDistributions$white, accuracy = 1),
    scales::percent(laCVAPRacialDistributions$asi, accuracy = 1),
    scales::percent(laCVAPRacialDistributions$black, accuracy = 1),
    scales::percent(laCVAPRacialDistributions$other, accuracy = 1)
  )
)

table1_registered <- tibble(
  `Registered Voters (2022)` = c(
    scales::comma(nrow(laData_2022)),
    scales::percent(registeredVoterDemographics22$his, accuracy = 1),
    scales::percent(registeredVoterDemographics22$white, accuracy = 1),
    scales::percent(registeredVoterDemographics22$asi, accuracy = 1),
    scales::percent(registeredVoterDemographics22$black, accuracy = 1),
    scales::percent(registeredVoterDemographics22$other, accuracy = 1)
  )
)

table1_council <- tibble(
  `City Council Electorates (2022, 2024)` = c(
    scales::comma(nrow(councilSelectors)),
    scales::percent(councilSelectorDemographics$his, accuracy = 1),
    scales::percent(councilSelectorDemographics$white, accuracy = 1),
    scales::percent(councilSelectorDemographics$asi, accuracy = 1),
    scales::percent(councilSelectorDemographics$black, accuracy = 1),
    scales::percent(councilSelectorDemographics$other, accuracy = 1)
  )
)

table1_pieces <- list(
  population = table1_population,
  cvap = table1_cvap,
  registered_voters = table1_registered,
  council_electorates = table1_council
)

stopifnot(all(table1_cols %in% names(table1_pieces)))

table1 <- bind_cols(
  table1_base,
  table1_pieces[table1_cols]
)

table1

########################################################
##            district-specific majorities            ##
########################################################

laData_2022 %>%
  group_by(district) %>%
  summarise(regWhi = mean(pred.whi),
            regHis = mean(pred.his),
            genWhi = mean(pred.whi[!is.na(General_2022_11_08)]),
            genHis = mean(pred.his[!is.na(General_2022_11_08)]),
            priWhi = mean(pred.whi[!is.na(Primary_2022_06_07)]),
            priHis = mean(pred.his[!is.na(Primary_2022_06_07)])
  ) %>%
  arrange(-regHis)

laData_2024 %>%
  group_by(district) %>%
  summarise(regWhi = mean(pred.whi),
            regHis = mean(pred.his),
            genWhi = mean(pred.whi[!is.na(General_2024_11_05)]),
            genHis = mean(pred.his[!is.na(General_2024_11_05)]),
            priWhi = mean(pred.whi[!is.na(Primary_2024_03_05)]),
            priHis = mean(pred.his[!is.na(Primary_2024_03_05)])
  ) %>%
  arrange(-regHis)
            

laData_2022 %>%
  group_by(district) %>%
  summarise(regAsi22 = mean(pred.asi),
            genAsi22 = mean(pred.asi[!is.na(General_2022_11_08)]),
            priAsi22 = mean(pred.asi[!is.na(Primary_2022_06_07)])
  ) %>%
  left_join( 
    laData_2024 %>%
      group_by(district) %>%
      summarise(regAsi24 = mean(pred.asi),
                genAsi24 = mean(pred.asi[!is.na(General_2024_11_05)]),
                priAsi24 = mean(pred.asi[!is.na(Primary_2024_03_05)])
      ),
    by = 'district') %>%
  arrange(-priAsi22)

laData_2022 %>%
  group_by(district) %>%
  summarise(regBla22 = mean(pred.bla),
            genBla22 = mean(pred.bla[!is.na(General_2022_11_08)]),
            priBla22 = mean(pred.bla[!is.na(Primary_2022_06_07)])
  ) %>%
  left_join( 
    laData_2024 %>%
      group_by(district) %>%
      summarise(regBla24 = mean(pred.bla),
                genBla24 = mean(pred.bla[!is.na(General_2024_11_05)]),
                priBla24 = mean(pred.bla[!is.na(Primary_2024_03_05)])
      ),
    by = 'district') %>%
  arrange(-priBla22)

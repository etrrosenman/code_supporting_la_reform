rm(list = ls())
library(wru)
library(tidyverse)
library(reshape)
library(tidygeocoder)

#################################################
##                preliminaries                ##
#################################################

# set the working directory
setwd("~/Dropbox/Active Research/LA Reform Measures/")

# load the data
load("Processed L2 Data/la_voterfile_2024.rdata")
load("JRSS-A Final Analysis/external_data/caCensusData_2020.rdata")

#############################################
##                constants                ##
#############################################

keepCols <- c("LALVOTERID", "Voters_Active", 
              "Voters_LastName", "Voters_FirstName", "Voters_MiddleName",
              "Residence_Addresses_AddressLine", "Residence_Addresses_ApartmentType", 
              "Residence_Addresses_CensusBlock", "Residence_Addresses_CensusTract",
              "Residence_Addresses_Latitude", "Residence_Addresses_Longitude", 
              "Voters_Gender", "Voters_Age", "Parties_Description", 
              "Voters_CalculatedRegDate", 
              "Voters_PlaceOfBirth", "AbsenteeTypes_Description", "City",
              "City_Council_Commissioner_District", "Precinct", 
              "General_2024_11_05", "Primary_2024_03_05",
              "General_2022_11_08", "Primary_2022_06_07", 
              "General_2020_11_03", "Primary_2020_03_03", 
              "General_2018_11_06", "Primary_2018_06_05",
              "BallotType_General_2024_11_05", "BallotType_Primary_2024_03_05",
              "BallotType_General_2022_11_08", "BallotType_Primary_2022_06_07", 
              "BallotType_General_2020_11_03", "BallotType_Primary_2020_03_03", 
              "BallotType_General_2018_11_06", "BallotType_Primary_2018_06_05")

#################################################
##                race tagging                 ##
#################################################

# add state and county to the file
laData_2024 <- laData_2024[, keepCols]
laData_2024$state <- 'CA'
laData_2024$county <- '037'

# rename columns to match wru names
names(laData_2024)[names(laData_2024) == "Residence_Addresses_CensusBlock"] <- 'block'
names(laData_2024)[names(laData_2024) == "Residence_Addresses_CensusTract"] <- 'tract'
names(laData_2024)[names(laData_2024) == "Voters_LastName"] <- 'surname'
names(laData_2024)[names(laData_2024) == "Voters_FirstName"] <- 'first'
names(laData_2024)[names(laData_2024) == "Voters_MiddleName"] <- 'middle'

# column name fix
names(laData_2024) <- gsub('c_', 'c.', names(laData_2024))

# run bisg at the block and tract level 
laData_2024.block <- predict_race(laData_2024, names.to.use = 'surname, first, middle', skip_bad_geos = TRUE, model = 'BISG',
                             census.geo = 'block', census.data = caData_2020, year = "2020")

laData_2024.missing <- laData_2024[!(laData_2024$LALVOTERID %in% laData_2024.block$LALVOTERID),]
laData_2024.na <- laData_2024.block[is.na(laData_2024.block$pred.whi) | is.na(laData_2024.block$pred.bla) | 
                            is.na(laData_2024.block$pred.his) | is.na(laData_2024.block$pred.asi) | 
                            is.na(laData_2024.block$pred.oth),]
laData_2024.missing <- rbind(laData_2024.missing, laData_2024.na[,1:ncol(laData_2024.missing)])

laData_2024.missing <- predict_race(laData_2024.missing, names.to.use = 'surname', skip_bad_geos = FALSE, model = 'BISG',
                               census.geo = 'county', census.data = caData_2020, year = "2020")

laData_2024 <- rbind(laData_2024.block[!(is.na(laData_2024.block$pred.whi) | is.na(laData_2024.block$pred.bla) | 
                                 is.na(laData_2024.block$pred.his) | is.na(laData_2024.block$pred.asi) | 
                                 is.na(laData_2024.block$pred.oth)), ], laData_2024.missing)

# null out the intermediate stuff 
laData_2024.block <- NA
laData_2024.missing <- NA
laData_2024.na <- NA
gc()

#################################################
##           impute missing lat-longs          ##
#################################################

# tag missing data
missing_latlong <- is.na(laData_2024$Residence_Addresses_Latitude) |
  is.na(laData_2024$Residence_Addresses_Longitude)

# geocode
geo <- laData_2024[missing_latlong, ] %>%
  tidygeocoder::geocode(
    street = Residence_Addresses_AddressLine,
    city = City,
    state = state,
    method = "census",
    lat = lat,
    long = long
  )

# fix missing values
laData_2024$Residence_Addresses_Latitude[missing_latlong]  <- geo$lat
laData_2024$Residence_Addresses_Longitude[missing_latlong] <- geo$long

#######################################################
##        map into registrar precincts (2024g)       ##
#######################################################

# read in general precincts
precincts_g24 <- sf::st_read(
  "JRSS-A Final Analysis/external_data/precinct_data/srprec_037_g24_v01_shp/srprec_037_g24_v01.shp"
)

names(precincts_g24)[1] <- "Agg_Precinct_2024g"
precincts_g24 <- sf::st_make_valid(precincts_g24)

# remove rows missing lat/long
laData_2024 <- laData_2024[!is.na(laData_2024$Residence_Addresses_Latitude) &
                             !is.na(laData_2024$Residence_Addresses_Longitude), ]

# convert voter file to sf object
laData_2024_sf <- sf::st_as_sf(
  laData_2024,
  coords = c("Residence_Addresses_Longitude", "Residence_Addresses_Latitude"),
  crs = 4326,
  remove = FALSE
)

# transform to match general precinct CRS
laData_2024_sf_g <- sf::st_transform(laData_2024_sf, sf::st_crs(precincts_g24))

# spatial join
laData_2024 <- sf::st_join(laData_2024_sf_g, 
                           precincts_g24[, c("Agg_Precinct_2024g", "geometry")], left = TRUE)
laData_2024 <- sf::st_drop_geometry(laData_2024)

#######################################################
##        map into registrar precincts (2024p)       ##
#######################################################

# read in primary precincts
precincts_p24 <- sf::st_read(
  "JRSS-A Final Analysis/external_data/precinct_data/srprec_037_p24_v01_shp/srprec_037_p24_v01.shp"
)

names(precincts_p24)[1] <- "Agg_Precinct_2024p"
precincts_p24 <- sf::st_make_valid(precincts_p24)

# convert voter file to sf object
laData_2024_sf <- sf::st_as_sf(
  laData_2024,
  coords = c("Residence_Addresses_Longitude", "Residence_Addresses_Latitude"),
  crs = 4326,
  remove = FALSE
)

# transform to match general precinct CRS
laData_2024_sf_p <- sf::st_transform(laData_2024_sf, sf::st_crs(precincts_p24))

# spatial join
old_s2 <- sf::sf_use_s2()
sf::sf_use_s2(FALSE)

laData_2024 <- sf::st_join(laData_2024_sf_p, 
                           precincts_p24[, c("Agg_Precinct_2024p", "geometry")], left = TRUE)
sf::sf_use_s2(old_s2)
laData_2024 <- sf::st_drop_geometry(laData_2024)

#################################################
##           remove missing precincts          ##
#################################################

laData_2024$district <- as.numeric(gsub("LOS ANGELES CITY CNCL ", "", 
                                        laData_2024$City_Council_Commissioner_District))

laData_2024 <- laData_2024[!is.na(laData_2024$Agg_Precinct_2024g), ]
laData_2024 <- laData_2024[!is.na(laData_2024$Agg_Precinct_2024p), ]
laData_2024 <- laData_2024[!is.na(laData_2024$district), ]

######################################
##          save the data           ##
######################################

save(
  laData_2024,
  file = "JRSS-A Final Analysis/processed_data/la_data_2024.RData"
)

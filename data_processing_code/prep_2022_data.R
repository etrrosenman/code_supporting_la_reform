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
load("Processed L2 Data/la_voterfile_2022.rdata")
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
              "General_2022_11_08", "Primary_2022_06_07", 
              "General_2020_11_03", "Primary_2020_03_03", 
              "General_2018_11_06", "Primary_2018_06_05",
              "General_2016_11_08", "Primary_2016_06_07", 
              "BallotType_General_2022_11_08", "BallotType_Primary_2022_06_07", 
              "BallotType_General_2020_11_03", "BallotType_Primary_2020_03_03", 
              "BallotType_General_2018_11_06", "BallotType_Primary_2018_06_05",
              "BallotType_General_2016_11_08", "BallotType_Primary_2016_06_07")

#################################################
##                race tagging                 ##
#################################################

# add state and county to the file
laData_2022 <- laData_2022[, keepCols]
laData_2022$state <- 'CA'
laData_2022$county <- '037'

# rename columns to match wru names
names(laData_2022)[names(laData_2022) == "Residence_Addresses_CensusBlock"] <- 'block'
names(laData_2022)[names(laData_2022) == "Residence_Addresses_CensusTract"] <- 'tract'
names(laData_2022)[names(laData_2022) == "Voters_LastName"] <- 'surname'
names(laData_2022)[names(laData_2022) == "Voters_FirstName"] <- 'first'
names(laData_2022)[names(laData_2022) == "Voters_MiddleName"] <- 'middle'

# column name fix
names(laData_2022) <- gsub('c_', 'c.', names(laData_2022))

# run bisg at the block and tract level 
laData_2022.block <- predict_race(laData_2022, names.to.use = 'surname, first, middle', skip_bad_geos = TRUE, model = 'BISG',
                             census.geo = 'block', census.data = caData_2020, year = "2020")

laData_2022.missing <- laData_2022[!(laData_2022$LALVOTERID %in% laData_2022.block$LALVOTERID),]
laData_2022.na <- laData_2022.block[is.na(laData_2022.block$pred.whi) | is.na(laData_2022.block$pred.bla) | 
                            is.na(laData_2022.block$pred.his) | is.na(laData_2022.block$pred.asi) | 
                            is.na(laData_2022.block$pred.oth),]
laData_2022.missing <- rbind(laData_2022.missing, laData_2022.na[,1:ncol(laData_2022.missing)])

laData_2022.missing <- predict_race(laData_2022.missing, names.to.use = 'surname', skip_bad_geos = FALSE, model = 'BISG',
                               census.geo = 'county', census.data = caData_2020, year = "2020")

laData_2022 <- rbind(laData_2022.block[!(is.na(laData_2022.block$pred.whi) | is.na(laData_2022.block$pred.bla) | 
                                 is.na(laData_2022.block$pred.his) | is.na(laData_2022.block$pred.asi) | 
                                 is.na(laData_2022.block$pred.oth)), ], laData_2022.missing)

# null out the intermediate stuff 
laData_2022.block <- NA
laData_2022.missing <- NA
laData_2022.na <- NA
gc()

#################################################
##           impute missing lat-longs          ##
#################################################

# tag missing data
missing_latlong <- is.na(laData_2022$Residence_Addresses_Latitude) |
  is.na(laData_2022$Residence_Addresses_Longitude)

# geocode
geo <- laData_2022[missing_latlong, ] %>%
  tidygeocoder::geocode(
    street = Residence_Addresses_AddressLine,
    city = City,
    state = state,
    method = "census",
    lat = lat,
    long = long
  )

# fix missing values
laData_2022$Residence_Addresses_Latitude[missing_latlong]  <- geo$lat
laData_2022$Residence_Addresses_Longitude[missing_latlong] <- geo$long

#######################################################
##        map into registrar precincts (2022g)       ##
#######################################################

# read in general precincts
precincts_g22 <- sf::st_read(
  "JRSS-A Final Analysis/external_data/precinct_data/srprec_037_g22_v01_shp/srprec_037_g22_v01.shp"
)

names(precincts_g22)[1] <- "Agg_Precinct_2022g"
precincts_g22 <- sf::st_make_valid(precincts_g22)

# remove rows missing lat/long
laData_2022 <- laData_2022[!is.na(laData_2022$Residence_Addresses_Latitude) &
                             !is.na(laData_2022$Residence_Addresses_Longitude), ]

# convert voter file to sf object
laData_2022_sf <- sf::st_as_sf(
  laData_2022,
  coords = c("Residence_Addresses_Longitude", "Residence_Addresses_Latitude"),
  crs = 4326,
  remove = FALSE
)

# transform to match general precinct CRS
laData_2022_sf_g <- sf::st_transform(laData_2022_sf, sf::st_crs(precincts_g22))

# spatial join
old_s2 <- sf::sf_use_s2()
sf::sf_use_s2(FALSE)

laData_2022 <- sf::st_join(
  laData_2022_sf_g,
  precincts_g22[, c("Agg_Precinct_2022g", "geometry")],
  left = TRUE
)

sf::sf_use_s2(old_s2)

laData_2022 <- sf::st_drop_geometry(laData_2022)

#######################################################
##        map into registrar precincts (2022p)       ##
#######################################################

# read in primary precincts
precincts_p22 <- sf::st_read(
  "JRSS-A Final Analysis/external_data/precinct_data/srprec_037_p22_v01_shp/srprec_037_p22_v01.shp"
)

names(precincts_p22)[1] <- "Agg_Precinct_2022p"
precincts_p22 <- sf::st_make_valid(precincts_p22)

# convert voter file to sf object
laData_2022_sf <- sf::st_as_sf(
  laData_2022,
  coords = c("Residence_Addresses_Longitude", "Residence_Addresses_Latitude"),
  crs = 4326,
  remove = FALSE
)

# transform to match primary precinct CRS
laData_2022_sf_p <- sf::st_transform(laData_2022_sf, sf::st_crs(precincts_p22))

# spatial join
old_s2 <- sf::sf_use_s2()
sf::sf_use_s2(FALSE)

laData_2022 <- sf::st_join(
  laData_2022_sf_p,
  precincts_p22[, c("Agg_Precinct_2022p", "geometry")],
  left = TRUE
)

sf::sf_use_s2(old_s2)
laData_2022 <- sf::st_drop_geometry(laData_2022)

#################################################
##       add council district and filter       ##
#################################################

laData_2022$district <- as.numeric(gsub("LOS ANGELES CITY CNCL ", "", 
                                        laData_2022$City_Council_Commissioner_District))

laData_2022 <- laData_2022[!is.na(laData_2022$Agg_Precinct_2022g), ]
laData_2022 <- laData_2022[!is.na(laData_2022$Agg_Precinct_2022p), ]
laData_2022 <- laData_2022[!is.na(laData_2022$district), ]

######################################
##          save the data           ##
######################################

save(
  laData_2022,
  file = "JRSS-A Final Analysis/processed_data/la_data_2022.RData"
)

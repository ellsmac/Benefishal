#Author: E MacLean
#Date Created: Nov 28, 2026
#Modified: None
###############
#purpose of this script is to pull socioeconomic data needed for social cost of bridge closure calcs

#clear enviro
rm(list = ls())

#load libraries
library(here)
library(tidycensus)
library(tidyverse)
library(janitor)

################

#need city level/ideally block level employment data, can use LEHD Location Origin Destination Employment Stats
#this is the dataset associated with OnTheMap
#data documentation accessible here: https://lehd.ces.census.gov/doc/help/onthemap/LODESTechDoc.pdf (pg 8 is WAC)

#install.packages("lehdr")

library(lehdr)
  #has a suggested citation in library loading message!

#loading in block list for study area
smr_blocks_geom <- st_read(here("Social_cost/mapping_data", 
                           "smr_study_area_blocks.gpkg"))
smr_blocks <- smr_blocks_geom |>
  st_drop_geometry()

#going to use their "wac", workplace area characteristics data (pg 8 in data documentation)
#this is jobs counted by what block they are located in
ca_wac <- grab_lodes(
  state      = "ca",
  year       = 2023,        #2024 isn't available :/, going to 2023
  lodes_type = "wac",
  job_type   = "JT00",      #all jobs
  segment    = "S000",      #all workers
  agg_geo    = "block"      
)

#cutting down to just the blocks we care about
smr_wac <- ca_wac |>
  filter(w_geocode %in% smr_blocks$geoid)
  #pulls 841 observations, smr_blocks has 1433
  #discrepancy is bc not all blocks in smr_blocks have jobs, those w/ no jobs not in ca_wac

#adding in smr_blocks zone/area designations
smr_wac <- smr_wac |>
  left_join(smr_blocks, by = c("w_geocode" = "geoid"))

#further df cleaning
smr_wac <- smr_wac |>
  select(-blkgrp_id, -tract_id, -block, -name) |>
  relocate(popultn:sd_unincorp, .after = C000)

smr_wac <- smr_wac |>
  relocate(popultn, .after = sd_unincorp) |>
  relocate(starts_with("zone"), .after = C000)

smr_wac <- smr_wac |>
  select(w_geocode:popultn)
  
#total employment by zones
zi_wac <- smr_wac |>
  filter(zone_i == 1)
sum(zi_wac$C000)  
  #7007 jobs in zone i in 2023

zj_wac <- smr_wac |>
  filter(zone_j == 1)
sum(zj_wac$C000)  
  #62774 jobs in zone j in 2023

#cleaning data for saving
smr_wac <- smr_wac |>
  rename(total_employment = C000)

smr_wac <- smr_wac |>
  rename(geoid = w_geocode)

#saving block level employment data for study area
write_csv(smr_wac, here("Social_cost/socioecon_data",
                        "smr_block_employment.csv"))

########
#recalcing county level employment using lodes wac data
ca_county_wac <- grab_lodes(
  state      = "ca",
  year       = 2023,        #2024 isn't available :/, going to 2023
  lodes_type = "wac",
  job_type   = "JT00",      #all jobs
  segment    = "S000",      #all workers
  agg_geo    = "county"      
)

r23_employment <- ca_county_wac$C000[ca_county_wac$w_county == "06065"]
r23_employment  
  #814,658 people employed in riverside county in 2023

sd23_employment <- ca_county_wac$C000[ca_county_wac$w_county == "06073"]
sd23_employment
  #1,516,991 people employed in sd county in 2023

#cleaning data for saving
county_wac <- ca_county_wac |>
  filter(w_county %in% c("06065", "06073")) |>
  select(year:C000) |>
  rename(total_employment = C000)

write_csv(county_wac, here("Social_cost/socioecon_data",
                           "county_employment.csv"))
  
############
#Getting population estimates for 2023, using ACS data

vars<- load_variables(2023, "acs1", cache = TRUE)
view(vars)
  #want to use B01003_001, total population estimate

#population estimate for Riverside County, 2023
pop_r23 <- get_acs(
  geography = "county",
  variables = "B01003_001",
  state = "CA",
  county = "Riverside",
  year = 2023,
  survey = "acs1",
  geometry = FALSE)

sum(pop_r23$estimate)
  #2,492,442 people in riverside county in 2023

#saving this data
  write_csv(pop_r23, here("Social_cost/socioecon_data",
                          "riverside_pop_2023.csv"))

#population estimate for San Diego County, 2023
pop_sd23 <- get_acs(
  geography = "county",
  variables = "B01003_001",
  state = "CA",
  county = "San Diego",
  survey = "acs1",
  year = 2023,
  geometry = FALSE)

sum(pop_sd23$estimate)
  #3,269,973 people in san diego county in 2023

#saving this data
  write_csv(pop_sd23, here("Social_cost/socioecon_data",
                           "sd_pop_2023.csv"))

#trying for block group level data
pop_sd_unincorp <- get_acs(
  geography = "block group",
  variables = "B01003_001",
  state = "CA",
  county = "San Diego",
  survey = "acs5",
  year = 2024,            #this is technically an average estimate from 2020-2024...
  geometry = FALSE)

pop_r_unincorp <- get_acs(
  geography = "block group",
  variables = "B01003_001",
  state = "CA",
  county = "Riverside",
  survey = "acs5",
  year = 2024,          #technically an average estimate from 2020-2024...
  geometry = FALSE)

#cutting down to blocks relevant to us!
pop_sd_unincorp <- pop_sd_unincorp |>
  filter(GEOID %in% smr_blocks$blkgrp_id)

pop_r_unincorp <- pop_r_unincorp |>
  filter(GEOID %in% smr_blocks$blkgrp_id)

sum(pop_sd_unincorp$estimate)
  #41110 people living in zone i

sum(pop_r_unincorp$estimate)
  #147977 people living in zone j

#saving this data
  write_csv(pop_r_unincorp, here("Social_cost/socioecon_data",
                                 "zone_j_pop_est.csv"))
  write_csv(pop_sd_unincorp, here("Social_cost/socioecon_data",
                                  "zone_i_pop_est.csv"))

#######################
#getting county gdp estimates
######################
#Bureau of Economic Analysis publishes these numbers
#can get from them using the following package

#install.packages("bea.R")

library(bea.R)

beaKey <- "5B72892A-3E9A-42A3-809B-44D46B52A8DA"

gdp_data <- list(
  "UserID" = beaKey,
  "Method" = "GetData",
  "Datasetname" = "Regional",  #this is the gdp data category
  "TableName" = "CAGDP2",      #telling it we want county level gdp data for all sectors
  "LineCode" = "1",            #telling it we just want sector totals
  "GeoFips" = "06065,06073",   #relevant counties, riverside and sd
  "Year" = "2023")

county_gdps <- beaGet(gdp_data, asWide = FALSE)
  #unit is thousands of dollars, adjust

county_gdps <- county_gdps |>
  mutate(gdp_dollars = DataValue * 1000)

rside_gdp <- county_gdps$gdp_dollars[county_gdps$GeoName == "Riverside"]
print(rside_gdp)
  #126,999,283,000 gdp of riverside county in 2023...

sd_gdp <- county_gdps$gdp_dollars[county_gdps$GeoName == "San Diego"]
print(sd_gdp)
  #315,273,188,000 gdp of san diego county in 2023

#saving this data
  write_csv(county_gdps, here("Social_cost/socioecon_data",
                              "county_gdps_2023.csv"))


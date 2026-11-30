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

#creating a function to get my bureau of labor stats data (their open access code)
qcewGetAreaData <- function(year, qtr, area) {
  url <- "http://data.bls.gov/cew/data/api/YEAR/QTR/area/AREA.csv"
  url <- sub("YEAR", year, url, ignore.case=FALSE)
  url <- sub("QTR", tolower(qtr), url, ignore.case=FALSE)
  url <- sub("AREA", toupper(area), url, ignore.case=FALSE)
  read.csv(url, header = TRUE, sep = ",", quote="\"", dec=".", na.strings=" ", skip=0)
}

#area level employment data for Rside County, 2024
riverside24 <- qcewGetAreaData("2024", "a", "06065")

r24_total <- subset(riverside24, own_code == 0 & industry_code == "10") #cutting down to just the total county row
r24_total$annual_avg_emplvl
  #840,433 total county level employment for riverside in 2024

#area level employment data for SD county, 2024
sd24 <- qcewGetAreaData("2024", "a", "06073")

sd24_total <- subset(sd24, own_code == 0 & industry_code == "10")
sd24_total$annual_avg_emplvl
  #1,536,541 total county level employment for sd in 2024


##################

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

########
#refinding county level employment using lodes wac data

  
  
  
  
  
  
  
  
  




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












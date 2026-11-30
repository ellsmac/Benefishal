#Author: E MacLean
#Date Created: Nov 28, 2026
#Modified: None
##################
#purpose of this script is to run preliminary social cost of bridge closure calculations

#clear enviro
rm(list = ls())

#load libraries
library(here)
library(tidyverse)

#load data for calcing median network travel time
cijb_results <- read_csv(here("Social_cost/mapping_data",
                              "cijb_results.csv"))
cjib_results <- read_csv(here("Social_cost/mapping_data",
                              "cjib_results.csv"))

#load data for disaggregating gdp
county_emp <- read_csv(here("Social_cost/socioecon_data",
                            "county_employment.csv")) #2023 employment data from lodes

smr_emp <- read_csv(here("Social_cost/socioecon_data",
                         "smr_block_employment.csv")) #2023 block level employment data from lodes

county_gdps <- read_csv(here("Social_cost/socioecon_data",
                             "county_gdps_2023.csv")) #2023 data from bureau econ analysis

r_pop <- read_csv(here("Social_cost/socioecon_data",
                       "riverside_pop_2023.csv")) #2023 county level pop estimate, ACS 1 year

sd_pop <- read_csv(here("Social_cost/socioecon_data",
                        "sd_pop_2023.csv")) #2023 county level pop estimate, ACS 1 year

zi_pop <- read_csv(here("Social_cost/socioecon_data",
                        "zone_i_pop_est.csv")) #2020-2024 5 year ACS block level pop estimates

zj_pop <- read_csv(here("Social_cost/socioecon_data",
                        "zone_j_pop_est.csv")) #2020-2024 5 year ACS block level pop estimates

##########
#Calculating median travel network time
#########
network <- bind_rows(cjib_results, cijb_results)

summary(network$route_hours)                        
  #median = 0.4167

median_network <- median(network$route_hours)

########
#Calculating economic outputs of zones, Pi & Pj
########
#zone i, Fallbrook
zi_emp <- smr_emp |>
  filter(zone_i == 1) |>
  summarise(total = sum(total_employment)) |>
  pull(total)

sd_emp <- county_emp$total_employment[county_emp$w_county == "06073"]

zi_emp_share <- zi_emp / sd_emp

zi_pop_share <- sum(zi_pop$estimate) / sum(sd_pop$estimate)

sd_gdp <- county_gdps$gdp_dollars[county_gdps$GeoName == "San Diego"]                        

Pi <- sd_gdp * zi_emp_share * zi_pop_share                        

#zone j, Temecula
zj_emp <- smr_emp |>
  filter(zone_j == 1) |>
  summarise(total = sum(total_employment)) |>
  pull(total)

r_emp <- county_emp$total_employment[county_emp$w_county == "06065"]                      

zj_emp_share <- zj_emp / r_emp                        

zj_pop_share <- sum(zj_pop$estimate) / sum(r_pop$estimate)                        

r_gdp <- county_gdps$gdp_dollars[county_gdps$GeoName == "Riverside"]

Pj <- r_gdp * zj_pop_share * zj_emp_share

###############









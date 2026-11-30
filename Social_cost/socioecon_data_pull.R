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

#loading variables in ACS
vars<- load_variables(2024, "acs1")
view(vars)
  #want 2024 acs data bc other dollar values are in 2024 $
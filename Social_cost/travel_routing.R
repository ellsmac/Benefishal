#Author: E MacLean
#Date Created: Nov 28, 2026
#Modified: None
################
#redoing Rachel's travel calcs with the correct block data...

#clear enviro
rm(list = ls())

#load libraries
library(sf)
library(tidyverse)
library(mapview)
library(osrm)
library(crsuggest)

#loading in shapefile data w/ 2020 population for study area blocks
smr_blocks <- st_read(here("Social_cost/mapping_data", "smr_study_area_blocks.shp"))
  #fixing column names
  smr_blocks <- smr_blocks |>
    rename(tract_id = tract_d,
           blkgrp_id = blckgr_,
           fallbrook = fallbrk,
           temecula = temecul,
           r_unincorp = r_nncrp,
           sd_unincorp = sd_nncr) 

#loading in pop_weighted centroids for block groups
pop_centroids <- st_read(here("Social_cost/mapping_data",
                              "block_group_population_weighted_centroids.shp"))
  #fixing column names
  pop_centroids <- pop_centroids |>
    rename(tract_id = tract_d,
           blkgrp_id = blckgr_,
           total_pop = totl_pp)

#loading in geometric center points for all blocks in study area
blk_centroids <- st_read(here("Social_cost/mapping_data",
                              "block_centroids.shp"))
  #fixing column names 
  blk_centroids <- blk_centroids |>
    rename(tract_id = tract_d,
           blkgrp_id = blckgr_,
           fallbrook = fallbrk,
           temecula = temecul,
           r_unincorp = r_nncrp,
           sd_unincorp = sd_nncr) 

###############
#pop weighted centroids, Fallbrook (Zone i) & Temecula (Zone j)
##############
  #need these to use as our destinations for OSRM
  #could probably find an estimated area of employment w/ OnTheMap interface, but too time consuming for now

#making temecula_centroid
zone_j <- smr_blocks |> #cutting down to just Zone J (Temecula + unincorp Riverside county blocks)
  filter(zone_j == 1)

zone_j_xy <- st_coordinates(st_centroid(st_geometry(zone_j)))

zone_j_centroid <- st_as_sf(
  data.frame(x = weighted.mean(zone_j_xy[, 1], zone_j$popultn),
             y = weighted.mean(zone_j_xy[, 2], zone_j$popultn),
             total_pop = sum(zone_j$popultn)),
  coords = c("x", "y"),
  crs = st_crs(smr_blocks))

#making Fallbrook centroid
zone_i <- smr_blocks |> #cutting down to just Zone i (Fallbrook + unincorp SD county blocks)
  filter(zone_i == 1)

zone_i_xy <- st_coordinates(st_centroid(st_geometry(zone_i))) #centroids for zone i blocks

zone_i_centroid <- st_as_sf(
  data.frame(x = weighted.mean(zone_i_xy[, 1], zone_i$popultn),
             y = weighted.mean(zone_i_xy[, 2], zone_i$popultn),
             total_pop = sum(zone_i$popultn)),
  coords = c("x", "y"),
  crs = st_crs(smr_blocks))

#########################################
#Routing w/ OSRM
#########################################

#creating zoned centroid inputs for use in osrm
pop_centroids_i <- pop_centroids |>
  filter(zone_i == 1, !st_is_empty(geometry)) |> #one empty blkgrp in zone i
  st_transform(4326) #gotta switch to coordinates that osrm uses

pop_centroids_j <- pop_centroids |>
  filter(zone_j == 1, !st_is_empty(geometry)) |> #one empty blkgrp in zone j
  st_transform(4326) #gotta switch to coordinates that osrm uses

#creating destination points, dest_i = fallbrook center, dest_j = temecula center
dest_i <- st_transform(zone_i_centroid, 4326)
dest_j <- st_transform(zone_j_centroid, 4326)

#############
#routing from Fallbrook centroids to Temecula center, bridge open (cijb)
cijb <- osrmTable(src = pop_centroids_i, 
                          dst = dest_j,
                          measure = c("duration", "distance"))

#making a dataframe of results
cijb_results <- pop_centroids_i |>
  st_drop_geometry() |>
  mutate(route_hours = cijb$durations[, 1] / 60,
         route_miles   = cijb$distances[, 1] / 1.609344) #have to adjust to miles from km

#viewing routes used in cijb
cijb_routes <- lapply(seq_len(nrow(pop_centroids_i)),
                 function(i) osrmRoute(src = pop_centroids_i[i, ], dst = dest_j))

cijb_routes <- do.call(rbind, cijb_routes)

cijb_routes$blockgroup_id <- pop_centroids_i$blockgroup_id

mapview::mapview(cijb_routes)
  #indicates that no pop_centroids_i in fallbrook would use SMR bridge to get to Temec...


#routing cjib, or from Temecula zone to fallbrook center w/ bridge open
cjib <- osrmTable(src = pop_centroids_j, 
                  dst = dest_i,
                  measure = c("duration", "distance"))
#making a dataframe of results
cjib_results <- pop_centroids_j |>
  st_drop_geometry() |>
  mutate(route_hours = cjib$durations[, 1] / 60,
         route_miles   = cjib$distances[, 1] / 1.609344) #have to adjust to miles from km

#viewing routes used in cjib
cjib_routes <- lapply(seq_len(nrow(pop_centroids_j)),
                      function(i) osrmRoute(src = pop_centroids_j[i, ], dst = dest_i))

cjib_routes <- do.call(rbind, cjib_routes)

cjib_routes$blockgroup_id <- pop_centroids_j$blockgroup_id

mapview::mapview(cjib_routes)
  #ahahahaha ONE centroid uses SMR bridge to get to Fallbrook

#####################################################
#pop centroids pull few bridge users. what if we routed by block centroid to dest_i & dest_j?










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

#making new origin points from block centroids
centroids_i <- blk_centroids |>
  filter(zone_i == 1, !st_is_empty(geometry)) |> #one empty blkgrp in zone i
  st_transform(4326) #gotta switch to coordinates that osrm uses

centroids_j <- blk_centroids |>
  filter(zone_j == 1, !st_is_empty(geometry)) |> #one empty blkgrp in zone j
  st_transform(4326) #gotta switch to coordinates that osrm uses

######
#routing cijb, w/ block centers as origins
##########
#cijb, routing from all Zone i blocks (fallbrook) to dest_j (Temecula center), bridge open
  #this is named same thing as above, running code will replace previous cijb results
cijb <- osrmTable(src = centroids_i, 
                  dst = dest_j,
                  measure = c("duration", "distance"))

#making a dataframe of results
cijb_results <- centroids_i |>
  st_drop_geometry() |>
  mutate(route_hours = cijb$durations[, 1] / 60,
         route_miles   = cijb$distances[, 1] / 1.609344)  #have to adjust to miles from km

#saving cijb_results for later use, saving as geopackage to minimize data loss
st_write(cijb_results, here("Social_cost/mapping_data",
                             "cijb_results.gpkg"))

#viewing routes used in cijb
cijb_routes <- lapply(seq_len(nrow(centroids_i)), function(i) {
  r <- osrmRoute(src = centroids_i[i, ], dst = dest_j)
  r$geoid <- centroids_i$geoid[i]
  r
})

cijb_routes <- do.call(rbind, cijb_routes)

mapview(cijb_routes) +
  mapview(smr_blocks, alpha.regions = 0.1, color = "darkolivegreen",
          layer.name = "Blocks", legend = FALSE) + 
  mapview(centroids_i, cex = 5, color = "blue", 
          col.regions = "blue") +
  mapview(bridge, color = "tomato", col.regions = "tomato")
  #none use smr bridge?

#how many & which ones of these routes use smr bridge?
  #33.41413, -117.24108 is bridge lat long in decimal degrees from Google Earth
bridge <- st_sfc(st_point(c(-117.24108, 33.41413)), crs = 4326)

#routes within 5 meters of bridge point
near <- st_is_within_distance(cijb_routes, bridge, dist = 5)

cijb_bridge_routes <- cijb_routes[lengths(near) > 0, ]
  #0 routes go through bridge!

##########
#routing cjib (riverside blocks to fallbrook) w/ block centers as origins
##########
#cjib, fastest routes from all Zone j blocks (temecula) to dest_i (fallbrook center), bridge open
  #this is named same thing as above, running code will replace previous cjib results

#have to split into batches, too many origins for osrm to handle easily
  #batches <- split(seq_len(nrow(centroids_j)),
                   #ceiling(seq_len(nrow(centroids_j)) / 200))

#run in batches through osrm
  #cjib_results <- lapply(batches, function(idx)
    #osrmTable(src = centroids_j[idx, ], dst = dest_i,
              #measure = c("duration", "distance")))     #took approx 1 minute

#turn results into a data frame!
  #cjib_results <- centroids_j |>
    #st_drop_geometry() |>
    #mutate(route_hours = unname(unlist(lapply(cjib_results, function(x) x$durations[, 1]))) / 60,
           #route_miles = unname(unlist(lapply(cjib_results, function(x) x$distances[, 1]))) / 1.609344)

#saving cjib_results for later use, saving as geopackage to minimize data loss
  #st_write(cjib_results, here("Social_cost/mapping_data",
                           #"cjib_results.gpkg"))

#read in cjib_results
cjib_results <- st_read(here("Social_cost/mapping_data",
                             "cjib_results.gpkg"))


#run routes between centroids_j (Temecula) and dest_i (fallbrook)
  #cjib_routes <- lapply(seq_len(nrow(centroids_j)), function(i) {
   # r <- osrmRoute(src = centroids_j[i, ], dst = dest_i)
   # r$geoid <- centroids_j$geoid[i]
   # r
  #})
  
  #cjib_routes <- do.call(rbind, cjib_routes) #took aprox 22 minutes to run!

#saving cjib_routes for later use, saving as geopackage to minimize data loss
  #st_write(cjib_routes, here("Social_cost/mapping_data",
                            # "cjib_routes.gpkg"))

#reading in cjib_routes
cjib_routes <- st_read(here("Social_cost/mapping_data",
                            "cjib_routes.gpkg"))

#any over bridge?
near <- st_is_within_distance(cjib_routes, bridge, dist = 5)

cjib_bridge_routes <- cjib_routes[lengths(near) > 0, ]
  #16 go over bridge?!

#mapping routes w/ bridge point & centroid_j's
mapview(cjib_routes) +
  mapview(smr_blocks, alpha.regions = 0.1, color = "darkolivegreen",
          layer.name = "Blocks", legend = FALSE) + 
  mapview(centroids_j, cex = 5, color = "blue", 
          col.regions = "blue") +
  mapview(bridge, color = "tomato", col.regions = "tomato")
  #yep, they go through bridge point!







#Author: E MacLean
#Date Created: Nov 28, 2026
#Modified: Dec 30, 2026
################
#redoing Rachel's travel calcs with the correct block data...

#clear enviro
rm(list = ls())

#load libraries
library(sf)
library(tidyverse)
library(mapview)
library(osrm)
library(here)

#loading in shapefile data w/ 2020 population for study area blocks
smr_blocks <- st_read(here("Social_cost/mapping_data", "smr_study_area_blocks.gpkg"))

#loading in pop_weighted centroids for block groups
pop_centroids <- st_read(here("Social_cost/mapping_data",
                              "blkgrp_pop_weight_centroids.gpkg"))

#loading in geometric center points for all blocks in study area
blk_centroids <- st_read(here("Social_cost/mapping_data",
                              "block_centroids.gpkg"))

#loading in job location data for creating an employment location weighted centroid
smr_emp <- read_csv(here("Social_cost/socioecon_data", "smr_block_employment.csv"))

###############
# Dec 29 update: using employment weighted centroids instead, turned this code into comments
#pop weighted centroids, Fallbrook (Zone i) & Temecula (Zone j)
##############
      #need these to use as our destinations for OSRM
      #making temecula_centroid
      #  zone_j <- smr_blocks |> #cutting down to just Zone J (Temecula + unincorp Riverside county blocks)
      #    filter(zone_j == 1)
        
      #  zone_j_xy <- st_coordinates(st_centroid(st_geometry(zone_j)))
        
      #  zone_j_centroid <- st_as_sf(
      #    data.frame(x = weighted.mean(zone_j_xy[, 1], zone_j$popultn),
      #               y = weighted.mean(zone_j_xy[, 2], zone_j$popultn),
      #               total_pop = sum(zone_j$popultn)),
      #    coords = c("x", "y"),
      #    crs = st_crs(smr_blocks))
      
      #making Fallbrook centroid
      #  zone_i <- smr_blocks |> #cutting down to just Zone i (Fallbrook + unincorp SD county blocks)
      #    filter(zone_i == 1)
        
      #  zone_i_xy <- st_coordinates(st_centroid(st_geometry(zone_i))) #centroids for zone i blocks
        
      #  zone_i_centroid <- st_as_sf(
      #    data.frame(x = weighted.mean(zone_i_xy[, 1], zone_i$popultn),
      #               y = weighted.mean(zone_i_xy[, 2], zone_i$popultn),
      #               total_pop = sum(zone_i$popultn)),
      #    coords = c("x", "y"),
      #    crs = st_crs(smr_blocks))

########
#making centroids for Fallbrook and Temecula, weighted by employment location (smr_emp data!)
########
#temecula employment weighted centroid

#adding employment to the zone_j data frame
zone_j <- zone_j |>
  left_join(select(smr_emp, total_employment, geoid), by = "geoid")
  #this leaves me with some na's given that not all blocks in the zone have workplaces

#dropping na's & recalculating coordinates for just blocks w/ employment
zone_j <- tidyr::drop_na(zone_j, total_employment)
zone_j_xy <- st_coordinates(st_centroid(st_geometry(zone_j)))

#making the employment weighted centroid for Temecula
j_emp_cent <- st_as_sf(
  data.frame(x = weighted.mean(zone_j_xy[, 1], zone_j$total_employment),
             y = weighted.mean(zone_j_xy[, 2], zone_j$total_employment),
             total_emp = sum(zone_j$total_employment)),
  coords = c("x", "y"),
  crs = st_crs(smr_blocks))

#fallbrook weighted centroid
zone_i <- zone_i |>
  left_join(select(smr_emp, total_employment, geoid), by = "geoid")

#dropping na's & recalculating coordinates for just blocks w/ employment
zone_i <- tidyr::drop_na(zone_i, total_employment)
zone_i_xy <- st_coordinates(st_centroid(st_geometry(zone_i)))

#making the employment weighted centroid for Temecula
i_emp_cent <- st_as_sf(
  data.frame(x = weighted.mean(zone_i_xy[, 1], zone_i$total_employment),
             y = weighted.mean(zone_i_xy[, 2], zone_i$total_employment),
             total_emp = sum(zone_i$total_employment)),
  coords = c("x", "y"),
  crs = st_crs(smr_blocks))

#looking at those points on a map to check where they are
mapview::mapview(i_emp_cent, map.types = "OpenStreetMap")
mapview::mapview(j_emp_cent, map.types = "OpenStreetMap")
  #seem reasonable locations!

#########################################
#Routing between pop centroids & zone centroids w/ OSRM
#########################################
# December 29 update: using the pop centroids seems to be not useful for routing, turned this code into comments
    #creating zoned centroid inputs for use in osrm
    #  pop_centroids_i <- pop_centroids |>
    #    filter(zone_i == 1, !st_is_empty(geom)) |> #one empty blkgrp in zone i
    #    st_transform(4326) #gotta switch to coordinates that osrm uses
      
    #  pop_centroids_j <- pop_centroids |>
    #    filter(zone_j == 1, !st_is_empty(geom)) |> #one empty blkgrp in zone j
    #    st_transform(4326) #gotta switch to coordinates that osrm uses
    
    #creating destination points, dest_i = fallbrook center, dest_j = temecula center
    #  dest_i <- st_transform(zone_i_centroid, 4326)
    #  dest_j <- st_transform(zone_j_centroid, 4326)

#Dec 29 update: making destination points from the employment centroids
dest_i <- st_transform(i_emp_cent, 4326)
dest_j <- st_transform(j_emp_cent, 4326)

#############
#Dec 29 update: looking at map indicates no routes from Fallbrook block group centroids use the bridge! 

      #routing from Fallbrook centroids to Temecula center, bridge open (cijb)
        #cijb <- osrmTable(src = pop_centroids_i, 
                                #dst = dest_j,
                                #measure = c("duration", "distance"))
      
      #making a dataframe of results
        #cijb_results <- pop_centroids_i |>
        #st_drop_geometry() |>
        #mutate(route_hours = cijb$durations[, 1] / 60,
               #route_miles   = cijb$distances[, 1] / 1.609344) #have to adjust to miles from km
      
      #viewing routes used in cijb
        #cijb_routes <- lapply(seq_len(nrow(pop_centroids_i)),
                       #function(i) osrmRoute(src = pop_centroids_i[i, ], dst = dest_j))
      
        #cijb_routes <- do.call(rbind, cijb_routes)
      
        #cijb_routes$blockgroup_id <- pop_centroids_i$blockgroup_id
      
        #mapview::mapview(cijb_routes, map.types = "OpenStreetMap")
        #indicates that no pop_centroids_i in fallbrook would use SMR bridge to get to Temec...

#############
#Dec 29 update: one blk grp centroid from Temec would use bridge
        #routing cjib, or from Temecula blk grp centroids to fallbrook center w/ bridge open
          # cjib <- osrmTable(src = pop_centroids_j, 
                         # dst = dest_i,
                         # measure = c("duration", "distance"))
        #making a dataframe of results
          # cjib_results <- pop_centroids_j |>
          # st_drop_geometry() |>
          # mutate(route_hours = cjib$durations[, 1] / 60,
                 # route_miles   = cjib$distances[, 1] / 1.609344) #have to adjust to miles from km
        
        #viewing routes used in cjib
        # cjib_routes <- lapply(seq_len(nrow(pop_centroids_j)),
                             # function(i) osrmRoute(src = pop_centroids_j[i, ], dst = dest_i))
        
        # cjib_routes <- do.call(rbind, cjib_routes)
        
        # cjib_routes$blockgroup_id <- pop_centroids_j$blockgroup_id
        
        # mapview::mapview(cjib_routes, map.types = "OpenStreetMap")
          #ahahahaha ONE centroid uses SMR bridge to get to Fallbrook

#################################################
#Routing between blocks and zone centroids w/ OSRM
##################################################
#pop centroids pull few bridge users. what if we routed by block centroid to dest_i & dest_j?

#making new origin points from block centroids
centroids_i <- blk_centroids |>
  filter(zone_i == 1) |>
  st_transform(4326) #gotta switch to coordinates that osrm uses

centroids_j <- blk_centroids |>
  filter(zone_j == 1) |>
  filter(popultn != 0) |> #dropping blocks w/ no people living in them!
  st_transform(4326) #gotta switch to coordinates that osrm uses

######
#Dec 29 update: using employment centers for destinations
#routing cijb, w/ block centers as origins
##########
#cijb, routing from all Zone i blocks (fallbrook) to dest_j (Temecula employment center), bridge open
  #this is named same thing as above, running code will replace any previous cijb results
cijb <- osrmTable(src = centroids_i, 
                  dst = dest_j,
                  measure = c("duration", "distance"))

#making a dataframe of results
cijb_results <- centroids_i |>
  st_drop_geometry() |>
  mutate(route_hours = cijb$durations[, 1] / 60,
         route_miles   = cijb$distances[, 1] / 1.609344)  #have to adjust to miles from km

#saving cijb_results for later use, saving as geopackage to minimize data loss
write_csv(cijb_results, here("Social_cost/mapping_data",
                             "cijb_results.csv"))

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
#Dec 29 update: using employment centers for destinations
#routing cjib (riverside blocks to fallbrook) w/ block centers as origins
##########
#cjib, fastest routes from all Zone j blocks (temecula) to dest_i (fallbrook center employment), bridge open
  #this is named same thing as above, running code will replace previous cjib results

#have to split into batches, too many origins for osrm to handle easily
  batches <- split(seq_len(nrow(centroids_j)),
                   ceiling(seq_len(nrow(centroids_j)) / 200))

#run in batches through osrm
  cjib_results <- lapply(batches, function(idx)
    osrmTable(src = centroids_j[idx, ], dst = dest_i,
              measure = c("duration", "distance")))     #took approx 1 minute

#turn results into a data frame!
  cjib_results <- centroids_j |>
    st_drop_geometry() |>
    mutate(route_hours = unname(unlist(lapply(cjib_results, function(x) x$durations[, 1]))) / 60,
           route_miles = unname(unlist(lapply(cjib_results, function(x) x$distances[, 1]))) / 1.609344)

    #saving cjib_results for later use, saving as csv bc no geometry
    #write_csv(cjib_results, here("Social_cost/mapping_data",
                              # "cjib_results.csv"))
    
    #read in cjib_results
    #cjib_results <- read_csv(here("Social_cost/mapping_data",
                                # "cjib_results.csv"))


#run routes between centroids_j (Temecula) and dest_i (fallbrook)
  cjib_routes <- lapply(seq_len(nrow(centroids_j)), function(i) {
    r <- osrmRoute(src = centroids_j[i, ], dst = dest_i)
    r$geoid <- centroids_j$geoid[i]
    r
  })
  
  cjib_routes <- do.call(rbind, cjib_routes) #took aprox 22 minutes to run!

#saving cjib_routes for later use, saving as geopackage to minimize data loss
  st_write(cjib_routes, here("Social_cost/mapping_data",
                             "cjib_routes_emp.gpkg"))

#reading in cjib_routes
#cjib_routes <- st_read(here("Social_cost/mapping_data",
                            #"cjib_routes_emp.gpkg"))

#any over bridge?
near <- st_is_within_distance(cjib_routes, bridge, dist = 5)

cjib_bridge_routes <- cjib_routes[lengths(near) > 0, ]
  #16 go over bridge?!
  #dec 29 update: using the new employment center 15, go over the bridge not 16
  #dec 30 update: after cutting blocks with no pop I get 10 routes that use the bridge

#mapping routes w/ bridge point & centroid_j's
mapview(cjib_routes, map.types = "OpenStreetMap") +
  mapview(smr_blocks, alpha.regions = 0.1, color = "darkolivegreen",
          layer.name = "Blocks", legend = FALSE) + 
  mapview(centroids_j, cex = 5, color = "blue", 
          col.regions = "blue") +
  mapview(bridge, color = "tomato", col.regions = "tomato") +
  mapview(dest_i, color = "black", col.regions = "black")
  #yep, they go through bridge point!
  #dec 29 update, now I can see that there are routes that go all the way out to I-5 to get to employment center. is that really a route that anyone is taking?
  #or do I need to review the block origins for this routing?
  #to solve this problem, can I just drop any block origins with population zero?
  #dec 30 update, cutting blocks with no population got rid of this using I-5 problem!







#Author: E MacLean
#Date Created: Nov 28, 2026
#Modified: None
################
#making pop weighted centroids for study area, and centroids for Temecula and Fallbrook city areas

##clear enviro
rm(list = ls())

#load libraries
library(sf)
library(tidyverse)
library(mapview)
library(crsuggest)

#loading in shapefile data w/ 2020 population for those blocks
f_blocks_geom <- st_read(here("Census_data/Fallbrook_2020_Census_Blocks_Geom", 
                              "fallbrook_blocks_geom.shp"))
t_blocks_geom <- st_read(here("Census_data/Temecula_2020_Census_Blocks_Geom", 
                              "temecula_blocks_geom.shp"))
sd_blocks_geom <- st_read(here("Census_data/Unincorporated_Riverside_SD_2020_Census_Blocks", 
                               "sd_blocks.shp"))
r_blocks_geom <- st_read(here("Census_data/Unincorporated_Riverside_SD_2020_Census_Blocks", 
                              "riverside_blocks.shp"))

#adding original grouping in as variable
f_blocks_geom <- f_blocks_geom |>
  mutate(fallbrook = as.integer(1)) |> #adding a fallbrook designation
  mutate(zone_i = as.integer(1))  #adding zone designation for social cost calcs, zone_i = fallbrook + unincorp sd county

t_blocks_geom <- t_blocks_geom |>
  mutate(temecula = as.integer(1)) |> #adding temecula designation
  mutate(zone_j = as.integer(1))    #adding zone designation for social cost calcs, zone_j = temecula + unincorp riverside county

sd_blocks_geom <- sd_blocks_geom |>
  mutate(sd_unincorp = as.integer(1)) |> #adding sd_unincorp designation
  mutate(zone_i = as.integer(1))      

r_blocks_geom <- r_blocks_geom |>
  mutate(r_unincorp = as.integer(1)) |> #adding riverside unincorp designation
  mutate(zone_j = as.integer(1))      

#joining everything together
smr_blocks <- bind_rows(f_blocks_geom, t_blocks_geom, r_blocks_geom, sd_blocks_geom)

smr_blocks <- smr_blocks |>
  select(-shp_Lng, -shp_lng, -shap_Ar, -shape_r) #removing unnecessary variables

#filling na's w/ zeros for location designations
smr_blocks <- smr_blocks |>
  mutate(zone_i = replace_na(zone_i, 0)) |>
  mutate(zone_j = replace_na(zone_j, 0)) |>
  mutate(sd_unincorp = replace_na(sd_unincorp, 0)) |>
  mutate(fallbrook = replace_na(fallbrook, 0)) |>
  mutate(temecula = replace_na(temecula, 0)) |>
  mutate(r_unincorp = replace_na(r_unincorp, 0))

#adding in better block group and tract id's
smr_blocks <- smr_blocks |>
  mutate(tract_id = substr(geoid, 1, 11), #designating by tract
         blockgroup_id = substr(geoid, 1, 12)) |> #designating by blockgroup
  relocate(tract_id, .after = geoid) |>
  relocate(blockgroup_id, .after = tract_id)

smr_blocks <- smr_blocks |>
  select(-tract, -blck_gr)

#checking pop totals
sum(smr_blocks$popultn[smr_blocks$fallbrook == 1])
#32267
sum(smr_blocks$popultn[smr_blocks$temecula == 1])
#110003
sum(smr_blocks$popultn[smr_blocks$zone_i == 1])
#35322
sum(smr_blocks$popultn[smr_blocks$zone_j == 1])
#126761

########################
#Population Weighted Centroids
########################
#want centroids at the block group level, using block pop & geometry

#what datum this data is using...
st_crs(smr_blocks)
#data is in crs = 2230, osrm uses 4326 but we can alter later

#getting block centroids (geometric, but that's okay, our smallest geometry) as x/y
blk_centroids <- st_coordinates(st_centroid(st_geometry(smr_blocks)))

#saving block centroids
blk_centroids_df <- smr_blocks |>     #turning block centroids into geom_points, associated w/each block
  st_drop_geometry() |>
  mutate(x = blk_centroids[, 1],
         y = blk_centroids[, 2]) |>
  st_as_sf(coords = c("x", "y"), crs = st_crs(smr_blocks), na.fail = FALSE)

st_write(blk_centroids_df, here("Social_cost/mapping_data",
                                "block_centroids.shp"))

#making population weighted centroids by block group
pop_centroids <- smr_blocks |>
  st_drop_geometry() |>
  mutate(x = blk_centroids[, 1], #adding in blk centroid x values
         y = blk_centroids[, 2]) |> #adding in blk centorid y values
  group_by(tract_id, blockgroup_id) |> #grouping by tract, then block group
  summarise(total_pop = sum(popultn), #sum of block group pop for each tract
            x = weighted.mean(x, popultn), #taking weighted population mean for x coord
            y = weighted.mean(y, popultn), #taking weighted population mean for y coord
            .groups = "drop") |>
  st_as_sf(coords = c("x", "y"), crs = st_crs(smr_blocks), na.fail = FALSE) #adding geometry back in

#adding zone designations to pop_centroids
bg_zones <- smr_blocks |>
  st_drop_geometry() |>
  group_by(blockgroup_id) |>
  summarise(zone_i = max(zone_i),
            zone_j = max(zone_j))

pop_centroids <- pop_centroids |>
  left_join(bg_zones, by = "blockgroup_id")





#mapping block group population weighted centroids
centroids_map <- pop_centroids[!st_is_empty(pop_centroids), ] #removing the two zero pop block groups

bg_polys <- smr_blocks |> #making outlines for each block group
  mutate(blockgroup_id = substr(geoid, 1, 12)) |>
  group_by(blockgroup_id) |>
  summarise(total_pop = sum(popultn)) 

mapview(smr_blocks, alpha.regions = 0.1, color = "grey40",
        layer.name = "Blocks", legend = FALSE) +                        #mapping our blocks
  mapview(centroids_map, zcol = "total_pop", layer.name = "Population Total",
          cex = 5,                                                      #mapping our blk group pop weighted centroids
          col.regions = viridisLite::viridis(100, option = "plasma", 
                                             direction = -1)) + 
  mapview(bg_polys, alpha.regions = 0, color = "blue", lwd = 1.5,       #mapping blk grps
          layer.name = "Block groups", legend = FALSE) #+
  #mapview(pw_centroids, zcol = "pop", layer.name = "Rachel Centroids",   #mapping Rachel's centroids, see mismatch
          #cex = 7,                                                       #have to run rachel's script to get this, not loaded into this script
          #col.regions = viridisLite::viridis(100, option = "mako",
                                            # direction = -1))




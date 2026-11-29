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

#loading in shapefile data w/ 2020 population for those blocks
f_blocks_geom <- st_read(here("Census_data/Fallbrook_2020_Census_Blocks_Geom", 
                              "fallbrook_blocks_geom.shp"))
t_blocks_geom <- st_read(here("Census_data/Temecula_2020_Census_Blocks_Geom", 
                              "temecula_blocks_geom.shp"))
sd_blocks_geom <- st_read(here("Census_data/Unincorporated_Riverside_SD_2020_Census_Blocks", 
                               "sd_blocks.shp"))
r_blocks_geom <- st_read(here("Census_data/Unincorporated_Riverside_SD_2020_Census_Blocks", 
                              "riverside_blocks.shp"))

#combo everything into one big df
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

#checking pop totals
sum(smr_blocks$popultn[smr_blocks$fallbrook == 1])
  #32267
sum(smr_blocks$popultn[smr_blocks$temecula == 1])
  #110003
sum(smr_blocks$popultn[smr_blocks$zone_i == 1])
  #35322
sum(smr_blocks$popultn[smr_blocks$zone_j == 1])
  #126761

#Population Weighted Centroids
  #want centroids at the block group level, using block pop & geometry

#first determine if everything's in a projection for mapping
st_crs(smr_blocks)
  #data is in crs = 2230, so will use this going forward

#getting block centroids (geometric, but that's okay, our smallest geometry) as x/y
blk_centroids <- st_coordinates(st_centroid(st_geometry(smr_blocks)))

#making pop weighted block group centroids
bg_pop_centroids <- smr_blocks |>
  st_drop_geometry() |>
  mutate(x = blk_centroids[, 1], #adding in blk centroid x values
         y = blk_centroids[, 2], #adding in blk centorid y values
         tract_id = substr(geoid, 1, 11), #designating by tract
         blockgroup_id = substr(geoid, 1, 12)) |> #designating by block group
  group_by(tract_id, blockgroup_id) |> #grouping by tract, then block group
  summarise(total_pop = sum(popultn), #sum of block group pop for each tract
            x = weighted.mean(x, popultn), #taking weighted population mean for x coord
            y = weighted.mean(y, popultn), #taking weighted population mean for y coord
            .groups = "drop") |>
  st_as_sf(coords = c("x", "y"), crs = st_crs(smr_blocks), na.fail = FALSE) #adding geometry back in

#mapping results...
centroids_map <- bg_pop_centroids[!st_is_empty(bg_pop_centroids), ] #removing the two zero pop block groups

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
          layer.name = "Block groups", legend = FALSE) +
  mapview(pw_centroids, zcol = "pop", layer.name = "Rachel Centroids",   #mapping Rachel's centroids, see mismatch
          cex = 7,                                                       #have to run rachel's script to get this, not loaded into this script
          col.regions = viridisLite::viridis(100, option = "mako",
                                             direction = -1))





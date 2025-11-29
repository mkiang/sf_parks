## Imports ----
library(tidyverse)
library(here)
library(fs)
library(osmdata)
library(sf)

if (!file_exists(here("data", "raw_osm_data_pull.RDS"))) {
    ## Get a bounding box ----
    sf_bb <- getbb("San Francisco, California")

    ### Tweak bounding box to main SF
    sf_bb[1, 1] <- -122.519718
    sf_bb[2, 1] <- 37.706350
    sf_bb[1, 2] <- -122.354475
    sf_bb[2, 2] <- 37.810882

    ## Get geom data ----
    sf_parks_query <- opq(bbox = sf_bb) %>%
        add_osm_feature(key = "leisure", value = "park")

    sf_parks <- osmdata_sf(sf_parks_query)

    saveRDS(sf_parks, 
            here("data", "raw_osm_data_pull.RDS"),
            compress = "xz")
} 



## NOTES: 
## 
## Requires the OSRM backend set to the `foot` profile (to calculate walking
## distance). Read the websites for more detailed directions, but generally:
##  1. Download and install osrm-backend (https://github.com/Project-OSRM/osrm-backend?tab=readme-ov-file))
##      which will require Docker.
##  2. Use geofabrik (or similar) to download the appropriate slice of OSM. We use
##      us-west-251109.osm.pbf.
##  3. Pre-process the extract with the foot profile and start a routing engine:
##      `docker run -t -v "${PWD}:/data" ghcr.io/project-osrm/osrm-backend osrm-extract -p /opt/foot.lua /data/us-west-251109.osm.pbf || echo "osrm-extract failed"`
##      Noting that this takes up to 56GB for my slice
##  4. Partition the extract:
##      `docker run -t -v "${PWD}:/data" ghcr.io/project-osrm/osrm-backend osrm-partition /data/us-west-251109.osrm || echo "osrm-partition failed"`
##  5. Customize the extract:
##      `docker run -t -v "${PWD}:/data" ghcr.io/project-osrm/osrm-backend osrm-customize /data/us-west-251109.osrm || echo "osrm-customize failed"`
##  6. Now you can run the server that the {osrm} package will call:
##      `docker run -t -i -p 5000:5000 -v "${PWD}:/data" ghcr.io/project-osrm/osrm-backend osrm-routed --algorithm mld /data/us-west-251109.osrm`

## Imports ----
library(tidyverse)
library(here)
library(fs)
library(tidycensus)
library(sf)
library(osrm)
library(doParallel)
library(foreach)
options(osrm.server = "http://0.0.0.0:5001/", osrm.profile = "foot")

## Data ----
sf_parks <- readRDS(here("data", "raw_osm_data_pull.RDS"))
sf_pops <- readRDS(here("data", "uscb_pop_estimates.RDS"))

## Extract parks geoms 
parks_geom <- bind_rows(
    sf_parks$osm_polygons,
    sf_parks$osm_multipolygons
) 

## Remove parks on treasure island (can't walk to treasure island)
parks_geom <- parks_geom |> 
    filter(osm_id != 1232534975,
           osm_id != 1428380756)

## Transform into same CRS
parks_geom <- parks_geom |> 
    st_transform(crs = st_crs(sf_pops))

## Make both sf's valid 
parks_geom <- parks_geom |> 
    st_make_valid()
sf_pops <- sf_pops |> 
    st_make_valid()

## Loop through every block 
block_holder <- vector("list", NROW(sf_pops))

for (i in 1:NROW(sf_pops)) {
    geoid_x <- sf_pops$GEOID[i]
    geom_x <- sf_pops$geometry[i]

    ## For this blockgroup, find all closest points to all the parks
    all_nearest_points <- st_nearest_points(st_centroid(geom_x), parks_geom) |>
        st_cast("POINT")
    starting_points <- all_nearest_points[c(TRUE, FALSE)]
    ending_points <- all_nearest_points[c(FALSE, TRUE)]

    ## Loop through every park using the closest point of each polygon
    parks_holder <- vector("list", NROW(ending_points))
    for (j in 1:NROW(parks_holder)) {
        temp_x <- tibble(
            geoid = geoid_x,
            park_id = parks_geom$osm_id[j],
            park_name = parks_geom$name[j],
        )

        suppressMessages(suppressWarnings(
            x <- osrm::osrmRoute(
                src = starting_points[j],
                dst = ending_points[j],
                overview = "full"
            )
        ))

        if (!is.null(x)) {
            temp_x$route_km_dist <- x$distance
            temp_x$route_min_dist <- x$duration
            temp_x$geometry <- x$geometry
        } else {
            temp_x$route_km_dist <- NA
            temp_x$route_min_dist <- NA
            temp_x$geometry <- NA
        }

        parks_holder[[j]] <- temp_x
        rm(temp_x)
    }
    
    block_holder[[i]] <- bind_rows(parks_holder)
}

block_holder <- block_holder |> 
    bind_rows() |> 
    left_join(
        sf_pops |> 
            st_drop_geometry() |>
            select(geoid = GEOID, pop = estimate)
    )

block_holder <- block_holder |> 
    st_as_sf() |> 
    st_transform(st_crs(sf_pops))

saveRDS(block_holder,
        here("data", "block_distances.RDS"),
        compress = "xz")

## Imports ----
library(tidyverse)
library(here)
library(fs)
library(tidycensus)
library(sf)

sf_ext <- readRDS(here("data", "sf_ext_boundary.RDS"))

if (!file_exists(here("data", "uscb_pop_estimates.RDS"))) {
    sf_pop <- get_acs(
        geography = "block group",
        variables = "B01003_001",
        state = "California",
        county = "San Francisco",
        geometry = TRUE,
        year = 2023
    )

    ## Drop islands
    sf_pop <- sf_pop |>
        st_transform(crs = st_crs(sf_ext)) |>
        st_intersection(sf_ext) |>
        filter(GEOID != "060750179031")

    saveRDS(sf_pop,
        here("data", "uscb_pop_estimates.RDS"),
        compress = "xz"
    )
}

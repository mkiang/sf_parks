## Imports ----
library(here)
library(tidyverse)
library(sf)
library(basemaps)
library(patchwork)
source(here("code", "mk_nytimes.R"))
source(here("code", "secrets.R"))

## Data ----
sf_ext <- readRDS(here("data", "sf_ext_boundary.RDS"))
distances <- readRDS(here("data", "block_distances.RDS"))
sf_parks <- readRDS(here("data", "raw_osm_data_pull.RDS"))
sf_pops <- readRDS(here("data", "uscb_pop_estimates.RDS"))

## Create a basemap ----
## Create this first because we need to change CRS of everything else to match
sf_map_layer <- basemap_gglayer(
    ext = sf_ext,
    map_service = "osm_stamen",
    map_type = "toner_bg",
    map_token = STADIA_API,
    alpha = .5
)

## Minor cleaning ----
## Extract parks geoms
parks_geom <- bind_rows(
    sf_parks$osm_polygons,
    sf_parks$osm_multipolygons
)

## Remove parks on treasure island (can't walk to treasure island)
parks_geom <- parks_geom |>
    filter(
        osm_id != 1232534975,
        osm_id != 1428380756
    )

## Transform into same CRS
parks_geom <- parks_geom |>
    st_transform(crs = st_crs(
        basemap_stars(sf_ext,
            map_token = STADIA_API,
            map_service = "osm_stamen",
            map_type = "toner_bg"
        )
    ))

sf_pops <- sf_pops |>
    st_transform(crs = st_crs(parks_geom))

distances <- distances |>
    st_transform(crs = st_crs(parks_geom))

## Plot all the parks as green polygons ----
parks_map <- ggplot() +
    sf_map_layer +
    scale_fill_identity() +
    geom_sf(
        data = parks_geom,
        aes(geometry = geometry),
        color = "forestgreen",
        fill = "forestgreen",
        alpha = .5
    ) +
    coord_sf() +
    scale_x_continuous(NULL, expand = c(0, 0)) +
    scale_y_continuous(NULL, expand = c(0, 0)) +
    mk_nytimes(
        panel.grid.major = element_blank(),
        axis.ticks = element_blank()
    )

## Polygons of census blocks ----
blockgroups_map <- ggplot() +
    sf_map_layer +
    scale_fill_identity() +
    geom_sf(
        data = sf_pops |>
            filter(estimate > 0),
        aes(geometry = geometry),
        color = "red",
        alpha = .75
    ) +
    coord_sf() +
    scale_x_continuous(NULL, expand = c(0, 0)) +
    scale_y_continuous(NULL, expand = c(0, 0)) +
    mk_nytimes(
        panel.grid.major = element_blank(),
        axis.ticks = element_blank()
    )

parks_bg <- parks_map + blockgroups_map + plot_layout(nrow = 1)

ggsave(
    here("plots", "01_map_of_parks_bg.jpg"),
    parks_bg,
    width = 10,
    height = 4,
    scale = 1.5,
    dpi = 300
)

## Centroids of block polygons with population size ----
centroid_population <- ggplot() +
    sf_map_layer +
    scale_fill_identity() +
    geom_sf(
        data = sf_pops |>
            filter(estimate > 0) |>
            st_centroid(),
        aes(
            geometry = geometry,
            size = estimate
        ),
        color = "darkblue",
        alpha = .5
    ) +
    coord_sf() +
    scale_x_continuous(NULL, expand = c(0, 0)) +
    scale_y_continuous(NULL, expand = c(0, 0)) +
    scale_size_binned_area("Population size",
        breaks = c(100, 250, 500, 1000, 2000, 4000),
        labels = function(x) prettyNum(x, big.mark = ",")
    ) +
    mk_nytimes(
        legend.position = "right",
        panel.grid.major = element_blank(),
        axis.ticks = element_blank()
    )
ggsave(
    here("plots", "02_centroid_population.jpg"),
    centroid_population,
    width = 6,
    height = 4,
    scale = 1.5,
    dpi = 300
)

## Get park rankings ----
distances <- distances |>
    group_by(geoid) |>
    arrange(route_min_dist, route_km_dist, .by_group = TRUE) |>
    mutate(park_rank = 1:n()) |>
    ungroup()

## Get cumulative proportions for each ranking ----
distances <- distances |>
    group_by(park_rank) |>
    arrange(route_min_dist, route_km_dist, .by_group = TRUE) |>
    mutate(cume_pop = cumsum(pop)) |>
    mutate(prop_pop = cume_pop / sum(pop)) |>
    ungroup()

## Cumulative proportion of population within 25 parks ----
distance_cumepop <- ggplot(
    distances |>
        filter(park_rank %in% c(1, 5, 10, 25)) |>
        mutate(park_rank_cat = factor(
            park_rank,
            levels = c(1, 5, 10, 25),
            labels = c(
                "Nearest",
                "5th nearest",
                "10th nearest",
                "25th nearest"
            ),
            ordered = TRUE
        )),
    aes(
        x = route_min_dist,
        y = cume_pop,
        color = park_rank_cat,
        group = park_rank_cat,
        size = park_rank_cat
    )
) +
    geom_line() +
    scale_x_continuous(
        "Walking distance in minutes",
        expand = c(0, .5)
    ) +
    scale_y_continuous(
        "Cumulative population (percent)",
        expand = c(0, 2500),
        label = function(x) {
            sprintf(
                "%ik\n(%i%%)",
                round(x / 1000),
                round(x / sum(sf_pops$estimate) * 100)
            )
        }
    ) +
    scale_size_manual("Park rank\n(by distance)", values = c(1, .5, .5, .5, .5)) +
    scale_color_brewer("Park rank\n(by distance)", palette = "Dark2") +
    coord_cartesian(xlim = c(0, 60)) +
    mk_nytimes(legend.position = "right")
ggsave(
    here("plots", "03_cumulative_pop_distance.jpg"),
    distance_cumepop,
    width = 6,
    height = 3,
    scale = 1.5,
    dpi = 300
)

## Routes to nearest 20 parks ----
routes_to_parks <- ggplot() +
    sf_map_layer +
    scale_fill_identity() +
    geom_sf(
        data = parks_geom,
        aes(geometry = geometry),
        color = NA,
        fill = "forestgreen",
        alpha = .1
    ) +
    geom_sf(
        data = sf_pops |>
            arrange(desc(estimate)) |>
            slice_max(estimate, n = 4) |>
            st_centroid(),
        aes(geometry = geometry, size = estimate),
        alpha = .5,
        color = "darkblue",
    ) +
    geom_sf(
        data = distances |>
            filter(park_rank <= 25) |>
            group_by(park_rank) |>
            slice_max(pop, n = 4) |>
            ungroup() |>
            rename(GEOID = geoid),
        aes(
            geometry = geometry,
            color = route_min_dist
        ),
        alpha = .9,
        linewidth = 1.15
    ) +
    facet_wrap(~GEOID) +
    coord_sf() +
    scale_x_continuous(NULL, expand = c(0, 0)) +
    scale_y_continuous(NULL, expand = c(0, 0)) +
    scale_size_area(guide = FALSE) +
    scale_color_binned("Walking distance\nin minutes",
        breaks = c(0, 5, 10, 15, 20, 30)
    ) +
    mk_nytimes(
        legend.position = "right",
        panel.grid.major = element_blank(),
        axis.ticks = element_blank()
    )
ggsave(
    here("plots", "04_park_routes.jpg"),
    routes_to_parks,
    width = 10,
    height = 8,
    scale = 1.5,
    dpi = 300
)

## Parks with most access ----
highest_access <- distances |>
    filter(park_rank == 1) |>
    group_by(park_id, park_name) |>
    summarize(n_blocks = n(), n_people = sum(pop)) |>
    ungroup() |>
    arrange(desc(n_people)) |>
    st_drop_geometry() |>
    mutate(
        pop_rank = 1:n(),
        label = sprintf(
            "%s (%s / %i)",
            park_name,
            prettyNum(n_people, big.mark = ","),
            n_blocks
        )
    )

highest_access$label_cat <- factor(highest_access$label,
    ordered = TRUE
)

## Parks with most people 
park_access_1 <- ggplot() +
    sf_map_layer +
    scale_fill_identity() +
    geom_sf(
        data = parks_geom |>
            left_join(highest_access,
                by = c("osm_id" = "park_id")
            ) |>
            filter(pop_rank %in% 1:4),
        aes(geometry = geometry),
        color = "forestgreen",
        fill = "forestgreen",
        alpha = .9
    ) +
    coord_sf() +
    scale_x_continuous(NULL, expand = c(0, 0)) +
    scale_y_continuous(NULL, expand = c(0, 0)) +
    mk_nytimes(
        panel.grid.major = element_blank(),
        axis.ticks = element_blank(),
        axis.text = element_blank()
    ) +
    facet_wrap(~label_cat, ncol = 2)
ggsave(
    here("plots", "05_park_access_1.jpg"),
    park_access_1,
    width = 10,
    height = 8,
    scale = .9,
    dpi = 300
)

park_access_2 <- ggplot() +
    sf_map_layer +
    scale_fill_identity() +
    geom_sf(
        data = parks_geom |>
            left_join(highest_access,
                by = c("osm_id" = "park_id")
            ) |>
            filter(pop_rank %in% c(7, 6, 8)),
        aes(geometry = geometry),
        color = "forestgreen",
        fill = "forestgreen",
        alpha = .9
    ) +
    coord_sf() +
    scale_x_continuous(NULL, expand = c(0, 0)) +
    scale_y_continuous(NULL, expand = c(0, 0)) +
    mk_nytimes(
        panel.grid.major = element_blank(),
        axis.ticks = element_blank(),
        axis.text = element_blank()
    ) +
    facet_wrap(~label_cat)
ggsave(
    here("plots", "06_park_access_2.jpg"),
    park_access_2,
    width = 12,
    height = 4,
    scale = .9,
    dpi = 300
)

weird_parks <- parks_geom |>
    left_join(highest_access,
        by = c("osm_id" = "park_id")
    ) |>
    filter(pop_rank %in% c(5, 9))

park_access_3 <- ggplot() +
    sf_map_layer +
    scale_fill_identity() +
    geom_sf(
        data = weird_parks,
        aes(geometry = geometry),
        color = "forestgreen",
        fill = "forestgreen",
        alpha = .9
    ) +
    geom_sf(
        data = weird_parks |>
            st_centroid() |>
            st_buffer(500),
        aes(geometry = geometry),
        color = "red",
        fill = NA,
        alpha = 1,
        linewidth = 1
    ) +
    coord_sf() +
    scale_x_continuous(NULL, expand = c(0, 0)) +
    scale_y_continuous(NULL, expand = c(0, 0)) +
    mk_nytimes(
        panel.grid.major = element_blank(),
        axis.ticks = element_blank(),
        axis.text = element_blank()
    ) +
    facet_wrap(~label_cat)
ggsave(
    here("plots", "07_park_access_3.jpg"),
    park_access_3,
    width = 10,
    height = 4,
    scale = 1,
    dpi = 300
)

## Routes to farthest parks ----
routes_to_far_parks <- ggplot() +
    sf_map_layer +
    scale_fill_identity() +
    geom_sf(
        data = parks_geom,
        aes(geometry = geometry),
        color = NA,
        fill = "forestgreen",
        alpha = .1
    ) +
    geom_sf(
        data = sf_pops |>
            arrange(desc(estimate)) |>
            slice_max(estimate, n = 4) |>
            st_centroid(),
        aes(geometry = geometry, size = estimate),
        alpha = .5,
        color = "darkblue",
    ) +
    geom_sf(
        data = distances |>
            filter(park_rank <= 25) |>
            group_by(park_rank) |>
            slice_max(pop, n = 4) |>
            ungroup() |>
            rename(GEOID = geoid),
        aes(
            geometry = geometry,
            color = route_min_dist
        ),
        alpha = .9,
        linewidth = 1.15
    ) +
    facet_wrap(~GEOID) +
    coord_sf() +
    scale_x_continuous(NULL, expand = c(0, 0)) +
    scale_y_continuous(NULL, expand = c(0, 0)) +
    scale_size_area(guide = FALSE) +
    scale_color_binned("Walking distance\nin minutes",
                       breaks = c(0, 5, 10, 15, 20, 30)
    ) +
    mk_nytimes(
        legend.position = "right",
        panel.grid.major = element_blank(),
        axis.ticks = element_blank()
    )
ggsave(
    here("plots", "04_park_routes.jpg"),
    routes_to_parks,
    width = 10,
    height = 8,
    scale = 1.5,
    dpi = 300
)

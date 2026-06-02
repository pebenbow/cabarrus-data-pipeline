library(tidyverse)
library(sf)
library(duckdb)
library(DBI)
library(here)

con <- dbConnect(duckdb(), here::here("db/cabarrus.duckdb"))

blocks_2010 <- dbReadTable(con, "raw_cabarrus_blocks_2010") |>
  st_as_sf(wkt = "geometry_wkt", crs = 4326)

tracts_2020 <- dbReadTable(con, "raw_cabarrus_tracts_2020") |>
  st_as_sf(wkt = "geometry_wkt", crs = 4326)

# Project to UTM Zone 17N for accurate spatial operations
blocks_proj <- st_transform(blocks_2010, 32617)
tracts_proj <- st_transform(tracts_2020, 32617)

# Assign each 2010 block to a 2020 tract via centroid.
# st_nearest_feature guarantees every block gets exactly one tract
# (handles any blocks whose centroid sits precisely on a boundary).
block_centroids <- st_centroid(blocks_proj)

blocks_assigned <- st_join(
  block_centroids,
  tracts_proj |> select(tract_GEOID = GEOID),
  join = st_nearest_feature
)

# Aggregate block populations to 2020 tract boundaries
pop_2010_by_tract <- blocks_assigned |>
  st_drop_geometry() |>
  group_by(tract_GEOID) |>
  summarize(pop_2010 = sum(pop_2010, na.rm = TRUE), .groups = "drop")

tract_growth_sf <- tracts_proj |>
  left_join(pop_2010_by_tract, by = c("GEOID" = "tract_GEOID")) |>
  mutate(
    pop_2010   = coalesce(pop_2010, 0L),
    pct_change = ifelse(pop_2010 > 0,
                        (pop_2020 - pop_2010) / pop_2010 * 100,
                        NA_real_),
    abs_change = pop_2020 - pop_2010
  ) |>
  st_transform(4326)

cabarrus_tract_growth <- data.frame(
  st_drop_geometry(tract_growth_sf),
  geometry_wkt = st_as_text(st_geometry(tract_growth_sf)),
  stringsAsFactors = FALSE
) |>
  select(GEOID, NAME, pop_2010, pop_2020, abs_change, pct_change, geometry_wkt)

dbWriteTable(con, "cabarrus_tract_growth", cabarrus_tract_growth, overwrite = TRUE)

dbDisconnect(con, shutdown = TRUE)
message("Transform complete: cabarrus_tract_growth written (", nrow(cabarrus_tract_growth), " tracts)")

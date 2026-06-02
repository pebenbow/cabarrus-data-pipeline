library(tidyverse)
library(sf)
library(spdep)
library(duckdb)

con <- dbConnect(duckdb(), here::here("db/cabarrus.duckdb"))

pop_2000   <- dbReadTable(con, "raw_pop_2000")
pop_2010   <- dbReadTable(con, "raw_pop_2010")
pop_2020   <- dbReadTable(con, "raw_pop_2020")
pop_recent <- dbReadTable(con, "raw_pop_recent")
nc_geom    <- dbReadTable(con, "raw_nc_geometry")

data_year <- pop_recent$data_year[1]
source    <- pop_recent$source[1]

nc <- nc_geom |>
  st_as_sf(wkt = "geometry_wkt", crs = 4326) |>
  left_join(pop_2000   |> select(GEOID, NAME, pop_2000), by = "GEOID") |>
  left_join(pop_2010   |> select(GEOID, pop_2010),       by = "GEOID") |>
  left_join(pop_2020   |> select(GEOID, pop_2020),       by = "GEOID") |>
  left_join(pop_recent |> select(GEOID, pop_recent),     by = "GEOID") |>
  filter(!is.na(pop_recent)) |>
  mutate(
    county_name = str_remove(NAME, " County, North Carolina"),
    pct_growth  = (pop_recent - pop_2000) / pop_2000 * 100,
    pct_00_10   = (pop_2010   - pop_2000) / pop_2000 * 100,
    pct_10_20   = (pop_2020   - pop_2010) / pop_2010 * 100,
    pct_20_now  = (pop_recent - pop_2020) / pop_2020 * 100,
    abs_growth  = pop_recent - pop_2000,
    rank_growth = rank(desc(pct_growth), ties.method = "min")
  ) |>
  arrange(desc(pct_growth))

# Getis-Ord Gi* hot spot analysis
nc_proj <- st_transform(nc, crs = 32119)
nb       <- poly2nb(nc_proj, queen = TRUE)
nb_self  <- include.self(nb)
lw       <- nb2listw(nb_self, style = "B", zero.policy = TRUE)

gi_scores <- as.numeric(localG(nc_proj$pct_growth, lw, zero.policy = TRUE))

nc <- nc |>
  mutate(
    gi_star    = gi_scores,
    spot_class = case_when(
      gi_star >= 2.576  ~ "Hot Spot (99%)",
      gi_star >= 1.960  ~ "Hot Spot (95%)",
      gi_star >= 1.645  ~ "Hot Spot (90%)",
      gi_star <= -2.576 ~ "Cold Spot (99%)",
      gi_star <= -1.960 ~ "Cold Spot (95%)",
      gi_star <= -1.645 ~ "Cold Spot (90%)",
      TRUE              ~ "Not Significant"
    ),
    data_year = data_year,
    source    = source
  )

out <- nc |>
  st_drop_geometry() |>
  select(GEOID, county_name, pop_2000, pop_2010, pop_2020, pop_recent,
         data_year, source, pct_growth, pct_00_10, pct_10_20, pct_20_now,
         abs_growth, rank_growth, gi_star, spot_class)

dbWriteTable(con, "nc_population_growth", out, overwrite = TRUE)
dbDisconnect(con, shutdown = TRUE)
message("Transform complete: nc_population_growth written to db/cabarrus.duckdb")

library(tidyverse)
library(tidycensus)
library(sf)
library(duckdb)
library(DBI)
library(here)

con <- dbConnect(duckdb(), here::here("db/cabarrus.duckdb"))

# Helper: convert sf object to plain data.frame with WKT geometry column
sf_to_wkt_df <- function(sf_obj) {
  data.frame(
    st_drop_geometry(sf_obj),
    geometry_wkt = st_as_text(st_geometry(sf_obj)),
    stringsAsFactors = FALSE
  )
}

# 2010 Decennial Census tracts for Cabarrus County (SF1, 100% count)
tracts_2010_sf <- get_decennial(
  geography = "tract",
  state     = "NC",
  county    = "Cabarrus",
  variables = c(pop = "P001001"),
  year      = 2010,
  sumfile   = "sf1",
  geometry  = TRUE
) |>
  select(GEOID, NAME, pop_2010 = value) |>
  st_transform(4326)

tracts_2010 <- sf_to_wkt_df(tracts_2010_sf)

# 2020 Decennial Census tracts for Cabarrus County (PL 94-171)
tracts_2020_sf <- get_decennial(
  geography = "tract",
  state     = "NC",
  county    = "Cabarrus",
  variables = c(pop = "P1_001N"),
  year      = 2020,
  sumfile   = "pl",
  geometry  = TRUE
) |>
  select(GEOID, NAME, pop_2020 = value) |>
  st_transform(4326)

tracts_2020 <- sf_to_wkt_df(tracts_2020_sf)

# 2010 Decennial Census blocks — used for accurate 2010→2020 boundary crosswalk
blocks_2010_sf <- get_decennial(
  geography = "block",
  state     = "NC",
  county    = "Cabarrus",
  variables = c(pop = "P001001"),
  year      = 2010,
  sumfile   = "sf1",
  geometry  = TRUE
) |>
  select(GEOID, pop_2010 = value) |>
  st_transform(4326)

blocks_2010 <- sf_to_wkt_df(blocks_2010_sf)

dbWriteTable(con, "raw_cabarrus_tracts_2010",  tracts_2010,  overwrite = TRUE)
dbWriteTable(con, "raw_cabarrus_tracts_2020",  tracts_2020,  overwrite = TRUE)
dbWriteTable(con, "raw_cabarrus_blocks_2010",  blocks_2010,  overwrite = TRUE)

dbDisconnect(con, shutdown = TRUE)
message("Ingest complete: ",
        nrow(tracts_2010), " 2010 tracts, ",
        nrow(tracts_2020), " 2020 tracts, ",
        nrow(blocks_2010), " 2010 blocks written")

library(tidyverse)
library(tidycensus)
library(sf)
library(duckdb)

con <- dbConnect(duckdb(), here::here("db/cabarrus.duckdb"))

# 2000 Decennial baseline
pop_2000 <- get_decennial(
  geography = "county", state = "NC",
  variables = c(pop = "P001001"),
  year = 2000, sumfile = "sf1"
) |> select(GEOID, NAME, pop_2000 = value)

# 2010 Decennial
pop_2010 <- get_decennial(
  geography = "county", state = "NC",
  variables = c(pop = "P001001"),
  year = 2010, sumfile = "sf1"
) |> select(GEOID, pop_2010 = value)

# NC county geometry (2020 TIGER boundaries) + 2020 population
nc_geom_raw <- get_decennial(
  geography = "county", state = "NC",
  variables = c(pop = "P1_001N"),
  year = 2020, sumfile = "pl",
  geometry = TRUE
)

nc_geom <- nc_geom_raw |>
  select(GEOID, geometry) |>
  mutate(geometry_wkt = st_as_text(geometry)) |>
  st_drop_geometry()

pop_2020 <- nc_geom_raw |>
  st_drop_geometry() |>
  select(GEOID, pop_2020 = value)

# Most-recent population: PEP 2023 with ACS 5yr 2023 fallback
pep_raw <- tryCatch(
  get_estimates(geography = "county", state = "NC",
                product = "population", vintage = 2023, year = 2023),
  error = function(e) NULL
)

use_pep   <- !is.null(pep_raw) && nrow(pep_raw) > 0 &&
             any(str_starts(pep_raw$GEOID, "37"))
data_year <- 2023L
source    <- if (use_pep) "PEP" else "ACS5"

if (use_pep) {
  pop_recent <- pep_raw |>
    filter(str_starts(GEOID, "37")) |>
    group_by(GEOID) |>
    slice_max(value, n = 1, with_ties = FALSE) |>
    ungroup() |>
    select(GEOID, pop_recent = value)
} else {
  pop_recent <- get_acs(
    geography = "county", state = "NC",
    variables = c(pop = "B01001_001"),
    year = 2023, survey = "acs5"
  ) |> select(GEOID, pop_recent = estimate)
}

pop_recent <- pop_recent |>
  mutate(data_year = data_year, source = source)

message("Population endpoint: ", data_year, " ", source)

dbWriteTable(con, "raw_pop_2000",    pop_2000,   overwrite = TRUE)
dbWriteTable(con, "raw_pop_2010",    pop_2010,   overwrite = TRUE)
dbWriteTable(con, "raw_pop_2020",    pop_2020,   overwrite = TRUE)
dbWriteTable(con, "raw_pop_recent",  pop_recent, overwrite = TRUE)
dbWriteTable(con, "raw_nc_geometry", nc_geom,    overwrite = TRUE)

dbDisconnect(con, shutdown = TRUE)
message("Ingest complete: raw tables written to db/cabarrus.duckdb")

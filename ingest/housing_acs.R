library(tidyverse)
library(tidycensus)
library(duckdb)
library(DBI)

con <- dbConnect(duckdb(), here::here("db/cabarrus.duckdb"))

# ACS 1-year estimates for Cabarrus County, NC
# 2020 not released (COVID); available from 2006 onward
years <- c(2006:2019, 2021:2023)

fetch_year <- function(yr) {
  tryCatch(
    get_acs(
      geography = "county",
      state     = "NC",
      county    = "Cabarrus",
      variables = c(
        home_value = "B25077_001",
        gross_rent = "B25064_001",
        med_income = "B19013_001"
      ),
      year   = yr,
      survey = "acs1"
    ) |> mutate(year = yr),
    error = function(e) {
      message("Skipping ", yr, ": ", conditionMessage(e))
      NULL
    }
  )
}

raw <- map(years, fetch_year) |> bind_rows()

dbWriteTable(con, "raw_housing_acs", raw, overwrite = TRUE)
dbDisconnect(con, shutdown = TRUE)
message("Ingest complete: raw_housing_acs written to db/cabarrus.duckdb")

library(tidyverse)
library(duckdb)
library(DBI)

con <- dbConnect(duckdb(), here::here("db/cabarrus.duckdb"))
raw <- dbReadTable(con, "raw_housing_acs")

housing <- raw |>
  select(variable, estimate, year) |>
  pivot_wider(names_from = variable, values_from = estimate) |>
  mutate(
    annual_rent    = gross_rent * 12,
    home_to_income = home_value / med_income,
    rent_to_income = annual_rent / med_income
  ) |>
  arrange(year)

base_2006 <- housing |> filter(year == 2006)

housing <- housing |>
  mutate(
    idx_home   = home_value / base_2006$home_value * 100,
    idx_rent   = annual_rent / base_2006$annual_rent * 100,
    idx_income = med_income / base_2006$med_income * 100
  )

dbWriteTable(con, "cabarrus_housing", housing, overwrite = TRUE)
dbDisconnect(con, shutdown = TRUE)
message("Transform complete: cabarrus_housing written to db/cabarrus.duckdb")

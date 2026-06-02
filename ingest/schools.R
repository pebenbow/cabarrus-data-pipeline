library(rvest)
library(tidyverse)
library(janitor)
library(tidygeocoder)
library(duckdb)
library(DBI)
library(here)

con <- dbConnect(duckdb(), here::here("db/cabarrus.duckdb"))

xls_path <- here::here("data/nces_cabarrus_schools.xls")

raw     <- read_html(xls_path) |>
  html_table(fill = TRUE, header = FALSE) |>
  pluck(1)

headers   <- raw[6, ] |> unlist() |> as.character()
df        <- raw[7:nrow(raw), ]
names(df) <- headers
df        <- clean_names(df)

schools_clean <- df |>
  filter(str_to_lower(status) == "open") |>
  mutate(
    enrollment = suppressWarnings(as.integer(students)),
    address    = paste(street_address, city, state, zip, sep = ", ")
  ) |>
  select(ncessch = nces_school_id, school_name, low_grade, high_grade,
         school_type = type, enrollment, address)

schools_geo <- schools_clean |>
  geocode(address = address, method = "census", full_results = FALSE)

cabarrus_schools <- schools_geo |>
  filter(!is.na(lat), !is.na(long)) |>
  select(ncessch, school_name, low_grade, high_grade,
         school_type, enrollment, latitude = lat, longitude = long)

dbWriteTable(con, "cabarrus_schools", cabarrus_schools, overwrite = TRUE)
dbDisconnect(con, shutdown = TRUE)
message("Ingest complete: cabarrus_schools written (", nrow(cabarrus_schools), " schools)")

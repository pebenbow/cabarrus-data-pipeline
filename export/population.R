library(tidyverse)
library(duckdb)

con <- dbConnect(duckdb(), here::here("db/cabarrus.duckdb"), read_only = TRUE)
df  <- dbReadTable(con, "nc_population_growth")
dbDisconnect(con, shutdown = TRUE)

dir.create(here::here("exports"), showWarnings = FALSE)

# All NC counties: used for Flourish choropleth and Quarto maps
write_csv(df, here::here("exports/nc_population_growth.csv"))

# Top 10 by growth rate: used for Flourish table/bar chart
df |>
  slice_min(rank_growth, n = 10) |>
  arrange(rank_growth) |>
  write_csv(here::here("exports/nc_top10_growth.csv"))

# Cabarrus-only summary: used for stat boxes in the data brief
df |>
  filter(GEOID == "37025") |>
  mutate(nc_median_growth = median(df$pct_growth, na.rm = TRUE),
         n_counties       = nrow(df)) |>
  write_csv(here::here("exports/cabarrus_summary.csv"))

message("Export complete: CSVs written to exports/")

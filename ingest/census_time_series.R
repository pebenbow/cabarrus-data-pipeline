library(tidyverse)
library(tidycensus)
library(duckdb)
library(DBI)
library(here)

options(timeout = 300)
con <- dbConnect(duckdb(), here::here("db/cabarrus.duckdb"))

# Decennial anchors already ingested by census_population.R
pop_2000 <- dbReadTable(con, "raw_pop_2000") |> filter(GEOID == "37025") |> pull(pop_2000)
pop_2010 <- dbReadTable(con, "raw_pop_2010") |> filter(GEOID == "37025") |> pull(pop_2010)
pop_2020 <- dbReadTable(con, "raw_pop_2020") |> filter(GEOID == "37025") |> pull(pop_2020)

# 2001-2009: Census Bureau intercensal estimates CSV (tidycensus API blocks < 2015)
# File: county intercensal totals published after the 2010 Census
seg_2001_2009 <- tryCatch({
  raw <- read_csv(
    paste0("https://www2.census.gov/programs-surveys/popest/datasets/",
           "2000-2010/intercensal/county/co-est00int-tot.csv"),
    col_types  = cols(.default = "c"),
    locale     = locale(encoding = "latin1"),
    show_col_types = FALSE
  )
  raw |>
    filter(as.integer(STATE) == 37, as.integer(COUNTY) == 25) |>
    select(matches("^POPESTIMATE200[1-9]$")) |>
    pivot_longer(everything(), names_to = "col", values_to = "pop") |>
    mutate(year = as.integer(str_extract(col, "\\d{4}")),
           pop  = as.numeric(pop)) |>
    select(year, pop) |>
    arrange(year)
}, error = function(e) {
  message("Intercensal 2001-2009 CSV failed: ", e$message)
  tibble(year = integer(), pop = numeric())
})

# 2011-2019: tidycensus time_series (one API call for all nine years)
# DATE=3 is July 1 2011, DATE=11 is July 1 2019; year = DATE + 2008
# Fallback: Census Bureau co-est2019-alldata.csv
seg_2011_2019 <- tryCatch({
  get_estimates(
    geography = "county", state = "NC", county = "Cabarrus",
    product = "population", year = 2019, time_series = TRUE
  ) |>
    filter(variable == "POP", DATE %in% 3:11) |>
    transmute(year = 2008L + as.integer(DATE), pop = value)
}, error = function(e) {
  message("PEP time_series 2011-2019 failed, trying CSV: ", e$message)
  tryCatch({
    raw <- read_csv(
      paste0("https://www2.census.gov/programs-surveys/popest/datasets/",
             "2010-2019/counties/totals/co-est2019-alldata.csv"),
      col_types  = cols(.default = "c"),
      locale     = locale(encoding = "latin1"),
      show_col_types = FALSE
    )
    raw |>
      filter(as.integer(STATE) == 37, as.integer(COUNTY) == 25) |>
      select(matches("^POPESTIMATE201[1-9]$")) |>
      pivot_longer(everything(), names_to = "col", values_to = "pop") |>
      mutate(year = as.integer(str_extract(col, "\\d{4}")),
             pop  = as.numeric(pop)) |>
      select(year, pop) |>
      arrange(year)
  }, error = function(e2) {
    message("CSV 2011-2019 also failed: ", e2$message)
    tibble(year = integer(), pop = numeric())
  })
})

# 2021-present: post-2020 PEP requires vintage + year arguments separately.
# Try vintage=2023 first (most current), fall back to vintage=2022.
seg_2021_plus <- map_df(2021:2023, function(yr) {
  for (vint in c(2023L, 2022L)) {
    if (vint < yr) next
    result <- tryCatch({
      raw <- get_estimates(
        geography = "county", state = "NC", county = "Cabarrus",
        product = "population", vintage = vint, year = yr
      )
      est <- raw |> filter(variable == "POPESTIMATE") |> pull(value)
      if (length(est) == 0) return(NULL)
      tibble(year = as.integer(yr), pop = est[1])
    }, error = function(e) NULL)
    if (!is.null(result)) return(result)
  }
  NULL
})

# Combine all segments, anchor with decennial counts, compute YoY stats
cabarrus_pop_annual <- bind_rows(
  tibble(year = 2000L, pop = as.numeric(pop_2000)),
  seg_2001_2009,
  tibble(year = 2010L, pop = as.numeric(pop_2010)),
  seg_2011_2019,
  tibble(year = 2020L, pop = as.numeric(pop_2020)),
  seg_2021_plus
) |>
  distinct(year, .keep_all = TRUE) |>
  arrange(year) |>
  mutate(
    pop_yoy_chg    = as.integer(pop - lag(pop)),
    pct_change_yoy = round((pop - lag(pop)) / lag(pop) * 100, 2)
  )

dbWriteTable(con, "cabarrus_population_annual", cabarrus_pop_annual, overwrite = TRUE)
dbDisconnect(con, shutdown = TRUE)
message("Time series ingest complete: cabarrus_population_annual written (",
        nrow(cabarrus_pop_annual), " years, ",
        min(cabarrus_pop_annual$year), "-", max(cabarrus_pop_annual$year), ")")

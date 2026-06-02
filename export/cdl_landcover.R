library(duckdb)
library(DBI)

con     <- dbConnect(duckdb(), here::here("db/cabarrus.duckdb"), read_only = TRUE)
area_df <- dbReadTable(con, "cabarrus_landcover_area")
dbDisconnect(con, shutdown = TRUE)

dir.create(here::here("exports"), showWarnings = FALSE)
write.csv(area_df, here::here("exports/cabarrus_landcover_area.csv"), row.names = FALSE)
message("Export complete: cabarrus_landcover_area.csv written to exports/")

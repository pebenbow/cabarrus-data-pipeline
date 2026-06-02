library(duckdb)
library(DBI)

con     <- dbConnect(duckdb(), here::here("db/cabarrus.duckdb"), read_only = TRUE)
area_df <- dbReadTable(con, "nlcd_landcover_area")
dbDisconnect(con, shutdown = TRUE)

dir.create(here::here("exports"), showWarnings = FALSE)
write.csv(area_df, here::here("exports/cabarrus_nlcd_area.csv"), row.names = FALSE)
message("Export complete: cabarrus_nlcd_area.csv written to exports/")

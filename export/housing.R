library(duckdb)
library(DBI)

con <- dbConnect(duckdb(), here::here("db/cabarrus.duckdb"), read_only = TRUE)
df  <- dbReadTable(con, "cabarrus_housing")
dbDisconnect(con, shutdown = TRUE)

dir.create(here::here("exports"), showWarnings = FALSE)

# All years: used for Flourish line charts and Quarto brief
write.csv(df, here::here("exports/cabarrus_housing.csv"), row.names = FALSE)

message("Export complete: cabarrus_housing.csv written to exports/")

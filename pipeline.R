library(here)

message("=== cabarrus-data-pipeline ===")
message("Step 1/3: ingest")
source(here("ingest/census_population.R"))

message("Step 2/3: transform")
source(here("transform/population.R"))

message("Step 3/3: export")
source(here("export/population.R"))

message("=== Pipeline complete ===")

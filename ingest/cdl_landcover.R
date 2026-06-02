library(tidyverse)
library(terra)
library(sf)
library(tigris)
library(duckdb)
library(DBI)

options(timeout = 300, tigris_use_cache = TRUE)

con <- dbConnect(duckdb(), here::here("db/cabarrus.duckdb"))

# Extract TIF files
zip_path    <- here::here("ingest/files/cabarrus_cdl_tif.zip")
extract_dir <- here::here("ingest/files/cdl")
dir.create(extract_dir, showWarnings = FALSE)
unzip(zip_path, exdir = extract_dir, overwrite = TRUE)

# Discover TIF files and years
tif_files <- sort(list.files(extract_dir,
                              pattern   = "CDL_\\d{4}_37025\\.tif$",
                              full.names = TRUE))
years <- as.integer(str_extract(basename(tif_files), "\\d{4}"))
message("CDL years found: ", paste(years, collapse = ", "))

# Project county boundary to CDL CRS once (all CDL files share the same CRS)
r_first      <- terra::rast(tif_files[1])
cdl_crs      <- terra::crs(r_first)
cell_acres   <- prod(terra::res(r_first)) / 4046.86

cabarrus_sf   <- tigris::counties(state = "NC", cb = TRUE, year = 2021) |>
  filter(NAME == "Cabarrus")
cabarrus_proj <- st_transform(cabarrus_sf, cdl_crs)
cabarrus_vect <- terra::vect(cabarrus_proj)

# CDL reclassification: all 256 values -> 6 categories
# 1=Other/Water  2=Developed  3=Forest  4=Grassland  5=Farmland  6=Wetland
# Use classify() (not subst()) so it operates on raw cell values in factor rasters
all_cdl_vals <- 0:255
cat_vals <- ifelse(all_cdl_vals %in% 121:124,                       2L,
            ifelse(all_cdl_vals %in% 141:143,                       3L,
            ifelse(all_cdl_vals == 171,                             4L,
            ifelse(all_cdl_vals %in% c(1:61, 66:80, 176, 204:254), 5L,
            ifelse(all_cdl_vals %in% c(190, 195),                   6L,
                                                                     1L)))))
rcl_matrix <- cbind(all_cdl_vals, cat_vals)

class_levels <- 1:6
class_labels <- c("Other/Water", "Developed", "Forest",
                  "Grassland",   "Farmland",  "Wetland")

area_rows <- list()
map_rows  <- list()

for (i in seq_along(tif_files)) {
  yr <- years[i]
  message("Processing ", yr, "...")

  r_rcl <- terra::classify(terra::rast(tif_files[i]), rcl_matrix) |>
    terra::mask(cabarrus_vect)

  # Area per class
  area_rows[[i]] <- terra::freq(r_rcl, bylayer = FALSE) |>
    as_tibble() |>
    filter(!is.na(value), value %in% class_levels) |>
    transmute(
      year  = yr,
      class = factor(value, levels = class_levels, labels = class_labels) |>
                as.character(),
      acres = count * cell_acres
    )

  # Map data aggregated to 150m (5x5 modal resampling)
  r_agg  <- terra::aggregate(r_rcl, fact = 5, fun = "modal")
  df_agg <- as.data.frame(r_agg, xy = TRUE) |> as_tibble()
  names(df_agg)[3] <- "val"
  map_rows[[i]] <- df_agg |>
    filter(!is.na(val), val %in% class_levels) |>
    transmute(
      x     = x,
      y     = y,
      class = factor(val, levels = class_levels, labels = class_labels) |>
                as.character(),
      year  = yr
    )
}

area_df    <- bind_rows(area_rows)
map_df_out <- bind_rows(map_rows)

# County boundary outline in CDL projected coordinates (for ggplot2 overlay)
boundary_df <- st_coordinates(cabarrus_proj) |>
  as.data.frame() |>
  transmute(x = X, y = Y, ring = L1, part = L2)

dbWriteTable(con, "cabarrus_landcover_area",  area_df,     overwrite = TRUE)
dbWriteTable(con, "cabarrus_landcover_map",   map_df_out,  overwrite = TRUE)
dbWriteTable(con, "cabarrus_boundary_coords", boundary_df, overwrite = TRUE)

dbDisconnect(con, shutdown = TRUE)
message("Ingest complete: CDL land cover tables written to db/cabarrus.duckdb")

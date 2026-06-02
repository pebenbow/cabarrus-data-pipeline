library(tidyverse)
library(sf)
library(terra)
library(tigris)
library(duckdb)
library(DBI)
library(httr)

options(timeout = 300, tigris_use_cache = TRUE)

con <- dbConnect(duckdb(), here::here("db/cabarrus.duckdb"))

# County boundary in NLCD native CRS (Albers Equal Area EPSG:5070)
cabarrus <- tigris::counties(state = "NC", cb = TRUE, year = 2021) |>
  filter(NAME == "Cabarrus") |>
  st_transform(5070)
bbox         <- st_bbox(cabarrus)
cabarrus_vect <- terra::vect(cabarrus)

# NLCD years: 2011, 2016, 2021 (classic NLCD product)
nlcd_years <- c(2011L, 2016L, 2021L)

# NLCD reclassification to 5 reliable categories
# Unlike CDL, NLCD uses consistent methodology for all classes across years
nlcd_vals <- 0:255
cat_vals <- case_when(
  nlcd_vals %in% c(11, 12, 31)    ~ 1L,  # Water/Barren
  nlcd_vals %in% c(21, 22, 23, 24) ~ 2L, # Developed
  nlcd_vals %in% c(41, 42, 43)    ~ 3L,  # Forest
  nlcd_vals %in% c(52, 71)        ~ 4L,  # Shrub/Grassland
  nlcd_vals %in% c(81, 82)        ~ 5L,  # Farmland
  nlcd_vals %in% c(90, 95)        ~ 6L,  # Wetland
  TRUE                             ~ 1L   # everything else -> Water/Barren
)
rcl_matrix <- cbind(nlcd_vals, cat_vals)

class_levels <- 1:6
class_labels <- c("Water/Barren", "Developed", "Forest",
                  "Shrub/Grassland", "Farmland", "Wetland")
cell_acres <- (30 * 30) / 4046.86  # 30m NLCD pixels to acres

area_rows <- list()
map_rows  <- list()

for (yr in nlcd_years) {
  message("Downloading NLCD ", yr, "...")

  coverage <- paste0("NLCD_", yr, "_Land_Cover_L48")
  wcs_url  <- paste0(
    "https://www.mrlc.gov/geoserver/mrlc_download/wcs",
    "?SERVICE=WCS&VERSION=2.0.1&REQUEST=GetCoverage",
    "&COVERAGEID=", coverage,
    "&SUBSETTINGCRS=http://www.opengis.net/def/crs/EPSG/0/5070",
    "&SUBSET=X(", bbox["xmin"], ",", bbox["xmax"], ")",
    "&SUBSET=Y(", bbox["ymin"], ",", bbox["ymax"], ")",
    "&FORMAT=image/tiff"
  )

  tmp <- tempfile(fileext = ".tif")
  download.file(wcs_url, tmp, mode = "wb", quiet = TRUE)

  if (file.size(tmp) < 1000) {
    stop("NLCD ", yr, ": response too small; likely a WCS error document")
  }

  r_raw <- terra::rast(tmp)
  r_rcl <- terra::classify(r_raw, rcl_matrix) |>
    terra::mask(cabarrus_vect)

  # Area per class
  area_rows[[as.character(yr)]] <- terra::freq(r_rcl, bylayer = FALSE) |>
    as_tibble() |>
    filter(!is.na(value), value %in% class_levels) |>
    transmute(
      year  = yr,
      class = factor(value, levels = class_levels, labels = class_labels) |>
                as.character(),
      acres = count * cell_acres
    )

  # Map data aggregated to 150m (5x5 modal)
  r_agg  <- terra::aggregate(r_rcl, fact = 5, fun = "modal")
  df_agg <- as.data.frame(r_agg, xy = TRUE) |> as_tibble()
  names(df_agg)[3] <- "val"
  map_rows[[as.character(yr)]] <- df_agg |>
    filter(!is.na(val), val %in% class_levels) |>
    transmute(
      x     = x,
      y     = y,
      class = factor(val, levels = class_levels, labels = class_labels) |>
                as.character(),
      year  = yr
    )

  unlink(tmp)
  message("NLCD ", yr, " done.")
}

area_df    <- bind_rows(area_rows)
map_df_out <- bind_rows(map_rows)

# County boundary in NLCD Albers coords for map overlay
boundary_df <- st_coordinates(cabarrus) |>
  as.data.frame() |>
  transmute(x = X, y = Y, ring = L1, part = L2)

dbWriteTable(con, "nlcd_landcover_area",  area_df,     overwrite = TRUE)
dbWriteTable(con, "nlcd_landcover_map",   map_df_out,  overwrite = TRUE)
dbWriteTable(con, "nlcd_boundary_coords", boundary_df, overwrite = TRUE)

dbDisconnect(con, shutdown = TRUE)
message("Ingest complete: NLCD tables written to db/cabarrus.duckdb")

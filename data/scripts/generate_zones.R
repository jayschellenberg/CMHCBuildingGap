#!/usr/bin/env Rscript
# =============================================================
# Generate per-CMA zone GeoJSON files with polygon boundaries
# and housing starts data for the drill-down map feature.
#
# Usage: Rscript data/scripts/generate_zones.R
#
# Outputs: docs/data/zones/<met_code>.geojson (one per CMA)
#          docs/data/zones_index.json (CMA index)
# =============================================================

library(cmhc)
library(sf)
library(dplyr)
library(tidyr)
library(jsonlite)

set_cmhc_cache_path(tempdir())
sf_use_s2(FALSE)

YEAR_MIN <- 2000
YEAR_MAX <- 2024

# Output paths
args <- commandArgs(trailingOnly = FALSE)
script_path <- sub("--file=", "", args[grep("--file=", args)])
if (length(script_path) > 0) {
  script_dir <- dirname(normalizePath(script_path))
} else {
  script_dir <- getwd()
}
project_root <- normalizePath(file.path(script_dir, "..", ".."))
zones_dir <- file.path(project_root, "docs", "data", "zones")
dir.create(zones_dir, showWarnings = FALSE, recursive = TRUE)

cat("============================================================\n")
cat("Zone GeoJSON Generator\n")
cat("============================================================\n")

# =============================================================
# 1. Load zone geometry
# =============================================================
cat("\n[1/3] Downloading zone geometry...\n")
zone_geo <- get_cmhc_geography(level = "ZONE")
zone_geo <- st_make_valid(zone_geo)
zone_geo <- st_transform(zone_geo, 4326)
# Simplify geometry (~100m tolerance in degrees)
zone_geo <- st_simplify(zone_geo, dTolerance = 0.001, preserveTopology = TRUE)
cat("  Total zones:", nrow(zone_geo), "\n")

# Also load neighbourhood geometry
cat("  Downloading neighbourhood geometry...\n")
nbhd_geo <- get_cmhc_geography(level = "NBHD")
nbhd_geo <- st_make_valid(nbhd_geo)
nbhd_geo <- st_transform(nbhd_geo, 4326)
nbhd_geo <- st_simplify(nbhd_geo, dTolerance = 0.001, preserveTopology = TRUE)
cat("  Total neighbourhoods:", nrow(nbhd_geo), "\n")

# =============================================================
# 2. Build CMA mapping (3-digit CMA code → MET_CODE)
# =============================================================
cma_tr <- cmhc_cma_translation_data
available_met_codes <- unique(zone_geo$MET_CODE)

cma_mapping <- cma_tr |>
  mutate(
    cma_code = substr(CMA_UID, nchar(CMA_UID) - 2, nchar(CMA_UID))
  ) |>
  filter(METCODE %in% available_met_codes) |>
  select(cma_code, met_code = METCODE, name = NAME_EN)

# Read existing starts_data.json to get our CMA list
starts_path <- file.path(project_root, "docs", "data", "starts_data.json")
if (file.exists(starts_path)) {
  starts_data <- fromJSON(starts_path, simplifyVector = FALSE)
  our_cma_codes <- names(starts_data$geographies)
  our_cma_codes <- sub("^CMA_", "", our_cma_codes[grepl("^CMA_", our_cma_codes)])
  cma_mapping <- cma_mapping |> filter(cma_code %in% our_cma_codes)
}

cat("  CMAs to process:", nrow(cma_mapping), "\n")

# =============================================================
# 3. For each CMA: query zone starts + build GeoJSON
# =============================================================
cat("\n[2/3] Generating zone GeoJSON files...\n")

classify_dwelling <- function(dtype) {
  case_when(
    grepl("Single", dtype, ignore.case = TRUE) ~ "single",
    grepl("Semi", dtype, ignore.case = TRUE) ~ "semi",
    grepl("Row", dtype, ignore.case = TRUE) ~ "row",
    grepl("Apartment", dtype, ignore.case = TRUE) ~ "apartment",
    grepl("All|Total", dtype, ignore.case = TRUE) ~ "total",
    TRUE ~ NA_character_
  )
}

zones_index <- list()

for (i in seq_len(nrow(cma_mapping))) {
  cma_code <- cma_mapping$cma_code[i]
  met_code <- cma_mapping$met_code[i]
  cma_name <- cma_mapping$name[i]

  cat("  [", i, "/", nrow(cma_mapping), "] ", cma_name, "...", sep = "")

  # Get zone polygons for this CMA
  cma_zones <- zone_geo[zone_geo$MET_CODE == met_code, ]
  cma_nbhds <- nbhd_geo[nbhd_geo$MET_CODE == met_code, ]

  if (nrow(cma_zones) == 0) {
    cat(" no zones\n")
    next
  }

  # Query zone-level starts for each year
  zone_data_list <- list()
  for (year in YEAR_MIN:YEAR_MAX) {
    tryCatch({
      d <- get_cmhc(
        survey = "Scss", series = "Starts",
        dimension = "Dwelling Type",
        breakdown = "Survey Zones",
        geo_uid = cma_code, year = year
      )
      if (!is.null(d) && nrow(d) > 0) {
        zone_data_list[[as.character(year)]] <- d
      }
      Sys.sleep(0.1)
    }, error = function(e) {})
  }

  # Query neighbourhood-level starts for each year
  nbhd_data_list <- list()
  if (nrow(cma_nbhds) > 0) {
    for (year in YEAR_MIN:YEAR_MAX) {
      tryCatch({
        d <- get_cmhc(
          survey = "Scss", series = "Starts",
          dimension = "Dwelling Type",
          breakdown = "Neighbourhoods",
          geo_uid = cma_code, year = year
        )
        if (!is.null(d) && nrow(d) > 0) {
          nbhd_data_list[[as.character(year)]] <- d
        }
        Sys.sleep(0.1)
      }, error = function(e) {})
    }
  }

  # Process zone data
  if (length(zone_data_list) > 0) {
    zone_combined <- bind_rows(zone_data_list, .id = "query_year") |>
      filter(!is.na(`Survey Zones`)) |>
      mutate(
        year = as.integer(query_year),
        zone_name = `Survey Zones`,
        dtype = classify_dwelling(as.character(`Dwelling Type`)),
        value = as.numeric(Value)
      ) |>
      filter(!is.na(dtype), !is.na(value))

    # Pivot wide and flatten for GeoJSON properties
    zone_wide <- zone_combined |>
      select(year, zone_name, dtype, value) |>
      pivot_wider(names_from = dtype, values_from = value, values_fill = 0)

    # Create flat properties: y2024_total, y2024_single, etc.
    zone_flat <- zone_wide |>
      mutate(year_prefix = paste0("y", year)) |>
      pivot_longer(cols = c(total, single, semi, row, apartment),
                   names_to = "dtype_col", values_to = "val") |>
      mutate(col_name = paste0(year_prefix, "_", dtype_col)) |>
      select(zone_name, col_name, val) |>
      pivot_wider(names_from = col_name, values_from = val, values_fill = 0)

    # Join with geometry
    zone_sf <- cma_zones |>
      select(ZONE_NAME_EN, ZONE_CODE) |>
      left_join(zone_flat, by = c("ZONE_NAME_EN" = "zone_name")) |>
      rename(name = ZONE_NAME_EN, zone_code = ZONE_CODE)

    # Write zone GeoJSON
    zone_file <- file.path(zones_dir, paste0(met_code, "_zones.geojson"))
    st_write(zone_sf, zone_file, driver = "GeoJSON", delete_dsn = TRUE, quiet = TRUE)
  }

  # Process neighbourhood data
  if (length(nbhd_data_list) > 0 && nrow(cma_nbhds) > 0) {
    nbhd_combined <- bind_rows(nbhd_data_list, .id = "query_year") |>
      filter(!is.na(Neighbourhoods)) |>
      mutate(
        year = as.integer(query_year),
        nbhd_name = Neighbourhoods,
        dtype = classify_dwelling(as.character(`Dwelling Type`)),
        value = as.numeric(Value)
      ) |>
      filter(!is.na(dtype), !is.na(value))

    nbhd_wide <- nbhd_combined |>
      select(year, nbhd_name, dtype, value) |>
      pivot_wider(names_from = dtype, values_from = value, values_fill = 0)

    nbhd_flat <- nbhd_wide |>
      mutate(year_prefix = paste0("y", year)) |>
      pivot_longer(cols = c(total, single, semi, row, apartment),
                   names_to = "dtype_col", values_to = "val") |>
      mutate(col_name = paste0(year_prefix, "_", dtype_col)) |>
      select(nbhd_name, col_name, val) |>
      pivot_wider(names_from = col_name, values_from = val, values_fill = 0)

    nbhd_sf <- cma_nbhds |>
      select(NBHD_NAME_EN, NBHD_CODE) |>
      left_join(nbhd_flat, by = c("NBHD_NAME_EN" = "nbhd_name")) |>
      rename(name = NBHD_NAME_EN, nbhd_code = NBHD_CODE)

    nbhd_file <- file.path(zones_dir, paste0(met_code, "_nbhd.geojson"))
    st_write(nbhd_sf, nbhd_file, driver = "GeoJSON", delete_dsn = TRUE, quiet = TRUE)
  }

  # Track in index
  zone_years <- if (length(zone_data_list) > 0) sort(as.integer(names(zone_data_list))) else integer(0)
  zones_index[[met_code]] <- list(
    cma_code = cma_code,
    met_code = met_code,
    name = cma_name,
    n_zones = nrow(cma_zones),
    n_nbhd = nrow(cma_nbhds),
    years = zone_years,
    has_zones = length(zone_data_list) > 0,
    has_nbhd = length(nbhd_data_list) > 0
  )

  zone_size <- if (file.exists(file.path(zones_dir, paste0(met_code, "_zones.geojson")))) {
    round(file.info(file.path(zones_dir, paste0(met_code, "_zones.geojson")))$size / 1024, 1)
  } else 0

  cat(" ", nrow(cma_zones), " zones, ", nrow(cma_nbhds), " nbhd (",
      zone_size, " KB)\n", sep = "")
}

# =============================================================
# 4. Write zones index
# =============================================================
cat("\n[3/3] Writing zones index...\n")

# Also create a CMA code → met_code mapping for the frontend
cma_to_met <- setNames(
  as.list(cma_mapping$met_code),
  cma_mapping$cma_code
)

index_output <- list(
  cma_to_met = cma_to_met,
  zones = zones_index
)

index_path <- file.path(zones_dir, "index.json")
write_json(index_output, index_path, auto_unbox = TRUE, pretty = FALSE)
cat("  Saved:", index_path, "\n")

# List output files
files <- list.files(zones_dir, full.names = TRUE)
total_size <- sum(file.info(files)$size) / 1024
cat("\nTotal files:", length(files), "\n")
cat("Total size:", round(total_size, 1), "KB\n")
cat("Done!\n")

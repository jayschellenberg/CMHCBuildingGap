#!/usr/bin/env Rscript
# =============================================================
# The Building Gap — Canada: Data Pipeline
# =============================================================
# Downloads housing starts and population data from Statistics
# Canada and CMHC, computes per-capita metrics, and outputs
# JSON for the frontend.
#
# Usage: Rscript data/scripts/process_starts.R
#
# Data sources:
#   34-10-0126-01: Housing starts/completions by province (annual)
#   34-10-0156-01: Housing starts by CMA (monthly SAAR -> annual)
#   17-10-0009-01: Population by province (quarterly, use July 1)
#   17-10-0148-01: Population by CMA (annual, by age/gender)
#   17-10-0155-01: Population by CSD (annual)
#   CMHC HMIP:     Housing starts by CSD (via cmhc R package)
# =============================================================

# --- Check and load packages ---
required_pkgs <- c("cansim", "dplyr", "tidyr", "jsonlite")
optional_pkgs <- c("cmhc", "sf")

for (pkg in required_pkgs) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("Required package '", pkg, "' not installed. Run: install.packages('", pkg, "')")
  }
}

library(cansim)
library(dplyr)
library(tidyr)
library(jsonlite)

# Check for cmhc + sf (needed for CSD data)
has_cmhc <- requireNamespace("cmhc", quietly = TRUE)
has_sf <- requireNamespace("sf", quietly = TRUE)

if (has_cmhc) library(cmhc)
if (has_sf) library(sf)

INCLUDE_CSDS <- has_cmhc
if (!has_cmhc) {
  cat("NOTE: 'cmhc' package not installed. CSD data will be skipped.\n")
  cat("      Install with: install.packages('cmhc')\n\n")
}
if (!has_sf) {
  cat("NOTE: 'sf' package not installed. CSD coordinates will use CMA fallback.\n")
  cat("      Install with: install.packages('sf')\n\n")
}

# --- Configuration ---
YEAR_MIN <- 2000
YEAR_MAX <- 2024
SMALL_POP_THRESHOLD <- 50000
CSD_MIN_POP <- 10000  # Only include CSDs with pop >= this

# --- Classification parameters ---
# Average household size in Canada (used to convert pop growth → housing need)
AVG_HOUSEHOLD_SIZE <- 2.47
# Annual housing replacement rate (demolitions/conversions as % of stock)
REPLACEMENT_RATE_PCT <- 0.2  # ~0.2% of existing stock needs replacement annually
# Average persons-per-housing-unit (slightly lower than household size due to vacancies)
PERSONS_PER_UNIT <- 2.35
# Smoothing window for starts (years)
SMOOTH_WINDOW <- 3

PROV_ABBR <- c(
  "10" = "NL", "11" = "PE", "12" = "NS", "13" = "NB",
  "24" = "QC", "35" = "ON", "46" = "MB", "47" = "SK",
  "48" = "AB", "59" = "BC", "60" = "YT", "61" = "NT", "62" = "NU"
)

PROV_CODE_FROM_NAME <- c(
  "Newfoundland and Labrador" = "10", "Prince Edward Island" = "11",
  "Nova Scotia" = "12", "New Brunswick" = "13", "Quebec" = "24",
  "Ontario" = "35", "Manitoba" = "46", "Saskatchewan" = "47",
  "Alberta" = "48", "British Columbia" = "59", "Yukon" = "60",
  "Northwest Territories" = "61", "Nunavut" = "62"
)

# Output paths
args <- commandArgs(trailingOnly = FALSE)
script_path <- sub("--file=", "", args[grep("--file=", args)])
if (length(script_path) > 0) {
  script_dir <- dirname(normalizePath(script_path))
} else {
  script_dir <- getwd()
}
project_root <- normalizePath(file.path(script_dir, "..", ".."))
output_dir <- file.path(project_root, "docs", "data")
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

cat("=", rep("=", 59), "\n", sep = "")
cat("The Building Gap - Canada: Data Pipeline\n")
cat("=", rep("=", 59), "\n", sep = "")

# =============================================================
# Helper: classify dwelling type from "Type of unit" column
# =============================================================
classify_dtype <- function(type_of_unit) {
  type_str <- as.character(type_of_unit)
  case_when(
    grepl("^Total", type_str, ignore.case = TRUE) ~ "total",
    grepl("Single", type_str, ignore.case = TRUE) ~ "single",
    grepl("Semi", type_str, ignore.case = TRUE) ~ "semi",
    grepl("Row", type_str, ignore.case = TRUE) ~ "row",
    grepl("Apartment", type_str, ignore.case = TRUE) ~ "apartment",
    TRUE ~ NA_character_
  )
}

# =============================================================
# Step 1: Download province housing starts (annual)
# =============================================================
cat("\n[1/5] Downloading housing starts by province (34-10-0126-01)...\n")
starts_prov_raw <- get_cansim("34-10-0126-01")
cat("  Rows:", nrow(starts_prov_raw), "\n")
cat("  Type of unit values: ", paste(unique(starts_prov_raw[["Type of unit"]]), collapse = " | "), "\n")

# =============================================================
# Step 2: Download CMA housing starts (monthly -> aggregate annual)
# =============================================================
cat("\n[2/5] Downloading housing starts by CMA (34-10-0156-01)...\n")
starts_cma_raw <- get_cansim("34-10-0156-01")
cat("  Rows:", nrow(starts_cma_raw), "\n")
cat("  Type of unit values: ", paste(unique(starts_cma_raw[["Type of unit"]]), collapse = " | "), "\n")

# =============================================================
# Step 3: Download population data
# =============================================================
cat("\n[3/5] Downloading population by province (17-10-0009-01)...\n")
pop_prov_raw <- get_cansim("17-10-0009-01")
cat("  Rows:", nrow(pop_prov_raw), "\n")

cat("  Downloading population by CMA (17-10-0148-01)...\n")
pop_cma_raw <- get_cansim("17-10-0148-01")
cat("  Rows:", nrow(pop_cma_raw), "\n")

# =============================================================
# Step 4: Download CSD population (annual)
# =============================================================
if (INCLUDE_CSDS) {
  cat("\n[4/5] Downloading population by CSD (17-10-0155-01)...\n")
  pop_csd_raw <- get_cansim("17-10-0155-01")
  cat("  Rows:", nrow(pop_csd_raw), "\n")
} else {
  cat("\n[4/5] Skipping CSD population (cmhc package not available).\n")
}

# =============================================================
# Step 5: Process everything
# =============================================================
cat("\n[5/5] Processing data...\n")

# --- Province starts (annual, 4 dwelling types) ---
starts_prov <- starts_prov_raw |>
  filter(`Housing estimates` == "Housing starts") |>
  mutate(
    year = as.integer(REF_DATE),
    geo_code = GeoUID,
    GEO = as.character(GEO),
    value = as.numeric(VALUE),
    dtype = classify_dtype(`Type of unit`)
  ) |>
  filter(year >= YEAR_MIN, year <= YEAR_MAX, !is.na(value), !is.na(dtype),
         nchar(geo_code) == 2, !(geo_code %in% c("01", "1")))

starts_prov_final <- starts_prov |>
  select(year, GEO, geo_code, dtype, value) |>
  pivot_wider(names_from = dtype, values_from = value, values_fill = 0)

cat("  Province starts: ", nrow(starts_prov_final), " rows, ",
    n_distinct(starts_prov_final$geo_code), " provinces\n")

# --- CMA starts (monthly SAAR -> annual, 4 dwelling types) ---
starts_cma <- starts_cma_raw |>
  mutate(
    year = as.integer(substr(REF_DATE, 1, 4)),
    geo_code = GeoUID,
    GEO = as.character(GEO),
    value = as.numeric(val_norm),
    dtype = classify_dtype(`Type of unit`)
  ) |>
  filter(year >= YEAR_MIN, year <= YEAR_MAX, !is.na(value), !is.na(dtype),
         nchar(geo_code) == 3)

# Average monthly SAAR across 12 months to get actual annual rate
starts_cma_final <- starts_cma |>
  group_by(year, GEO, geo_code, dtype) |>
  summarise(value = mean(value, na.rm = TRUE), .groups = "drop") |>
  pivot_wider(names_from = dtype, values_from = value, values_fill = 0)

cat("  CMA starts: ", nrow(starts_cma_final), " rows, ",
    n_distinct(starts_cma_final$geo_code), " CMAs\n")

# --- Province population (quarterly -> July 1) ---
pop_prov <- pop_prov_raw |>
  mutate(
    year = as.integer(substr(REF_DATE, 1, 4)),
    quarter = substr(REF_DATE, 6, 7),
    geo_code = GeoUID,
    pop = as.numeric(VALUE)
  ) |>
  filter(
    quarter == "07",
    year >= YEAR_MIN, year <= YEAR_MAX,
    !is.na(pop),
    nchar(geo_code) == 2,
    !(geo_code %in% c("01", "1"))
  ) |>
  select(year, geo_code, pop) |>
  distinct()

cat("  Province population: ", nrow(pop_prov), " rows\n")

# --- CMA population (annual, filter for total gender + total age) ---
gender_vals <- as.character(unique(pop_cma_raw[["Gender"]]))
age_vals <- as.character(unique(pop_cma_raw[["Age group"]]))
total_gender <- gender_vals[grepl("Total|Both", gender_vals, ignore.case = TRUE)][1]
total_age <- age_vals[grepl("Total|All ages", age_vals, ignore.case = TRUE)][1]
cat("  CMA pop filters: Gender='", total_gender, "', Age='", total_age, "'\n", sep = "")

pop_cma <- pop_cma_raw |>
  filter(
    as.character(Gender) == total_gender,
    as.character(`Age group`) == total_age
  ) |>
  mutate(
    year = as.integer(REF_DATE),
    geo_code = GeoUID,
    pop = as.numeric(VALUE)
  ) |>
  filter(
    year >= YEAR_MIN, year <= YEAR_MAX,
    !is.na(pop),
    nchar(geo_code) == 3
  ) |>
  select(year, geo_code, pop) |>
  distinct()

cat("  CMA population: ", nrow(pop_cma), " rows, ",
    n_distinct(pop_cma$geo_code), " CMAs\n")

# --- CSD population ---
if (INCLUDE_CSDS) {
  pop_csd <- pop_csd_raw |>
    mutate(
      year = as.integer(REF_DATE),
      geo_code = GeoUID,
      GEO = as.character(GEO),
      pop = as.numeric(VALUE)
    ) |>
    filter(
      year >= YEAR_MIN, year <= YEAR_MAX,
      !is.na(pop),
      nchar(geo_code) == 7
    ) |>
    select(year, geo_code, GEO, pop) |>
    distinct()

  # Identify CSDs with recent population >= threshold
  latest_pop_year <- max(pop_csd$year)
  qualifying_csds <- pop_csd |>
    filter(year == latest_pop_year, pop >= CSD_MIN_POP) |>
    pull(geo_code) |>
    unique()

  cat("  CSD population: ", nrow(pop_csd), " rows\n")
  cat("  CSDs with pop >= ", CSD_MIN_POP, ": ", length(qualifying_csds), "\n")

  # Get CSD names from population table
  csd_name_lookup <- pop_csd |>
    filter(geo_code %in% qualifying_csds) |>
    select(geo_code, GEO) |>
    distinct() |>
    group_by(geo_code) |>
    slice(1) |>
    ungroup()
}

# --- National totals per year ---
canada_geo_code <- unique(pop_prov_raw$GeoUID[grepl("^Canada", pop_prov_raw$GEO)])
cat("  Canada GeoUID: ", canada_geo_code[1], "\n")

canada_pop <- pop_prov_raw |>
  mutate(
    year = as.integer(substr(REF_DATE, 1, 4)),
    quarter = substr(REF_DATE, 6, 7),
    pop = as.numeric(VALUE)
  ) |>
  filter(
    quarter == "07",
    GeoUID == canada_geo_code[1],
    year >= YEAR_MIN, year <= YEAR_MAX,
    !is.na(pop)
  ) |>
  select(year, pop) |>
  distinct()

canada_starts_code <- unique(starts_prov_raw$GeoUID[grepl("^Canada", starts_prov_raw$GEO)])

canada_starts <- starts_prov_raw |>
  filter(
    `Housing estimates` == "Housing starts",
    classify_dtype(`Type of unit`) == "total",
    GeoUID == canada_starts_code[1]
  ) |>
  mutate(year = as.integer(REF_DATE), total = as.numeric(VALUE)) |>
  filter(year >= YEAR_MIN, year <= YEAR_MAX, !is.na(total)) |>
  select(year, total)

national_avg <- canada_starts |>
  inner_join(canada_pop, by = "year") |>
  mutate(avg_per_1k = round(total / pop * 1000, 2)) |>
  select(year, avg_per_1k)

cat("\n  National averages (starts per 1,000):\n")
for (y in c(2000, 2005, 2010, 2015, 2020, 2024)) {
  val <- national_avg |> filter(year == y) |> pull(avg_per_1k)
  if (length(val) > 0) cat("    ", y, ": ", val, "\n", sep = "")
}

# =============================================================
# CSD housing starts from CMHC package
# =============================================================

csd_starts_final <- NULL

if (INCLUDE_CSDS && length(qualifying_csds) > 0) {
  cat("\n  Downloading CSD housing starts from CMHC...\n")
  cat("  This may take several minutes for ", length(qualifying_csds), " CSDs.\n")

  csd_data_list <- list()
  csd_errors <- 0
  csd_no_data <- 0

  for (i in seq_along(qualifying_csds)) {
    uid <- qualifying_csds[i]
    if (i %% 25 == 0 || i == 1) {
      cat("  Processing CSD ", i, "/", length(qualifying_csds), "...\n")
    }

    tryCatch({
      dat <- get_cmhc(
        survey = "Scss",
        series = "Starts",
        dimension = "Dwelling Type",
        breakdown = "Historical Time Periods",
        frequency = "Annual",
        geo_uid = uid
      )

      if (!is.null(dat) && nrow(dat) > 0) {
        csd_data_list[[uid]] <- dat
      } else {
        csd_no_data <- csd_no_data + 1
      }

      Sys.sleep(0.15)  # Rate limiting
    }, error = function(e) {
      csd_errors <<- csd_errors + 1
    })
  }

  cat("  CSDs with starts data: ", length(csd_data_list), "\n")
  cat("  CSDs with no data: ", csd_no_data, "\n")
  cat("  CSDs with errors: ", csd_errors, "\n")

  # Inspect first result to understand column structure
  if (length(csd_data_list) > 0) {
    first_dat <- csd_data_list[[1]]
    cat("  CMHC columns: ", paste(names(first_dat), collapse = ", "), "\n")

    # Identify column names dynamically
    col_names <- names(first_dat)

    # Date column
    date_col <- intersect(col_names, c("Date", "date", "DateString", "X_Year"))[1]
    if (is.na(date_col)) date_col <- col_names[grepl("date|year|Date", col_names, ignore.case = TRUE)][1]

    # Value column
    val_col <- intersect(col_names, c("Value", "value", "VALUES"))[1]
    if (is.na(val_col)) val_col <- col_names[grepl("value|Value", col_names, ignore.case = TRUE)][1]

    # Dwelling type column
    dt_col <- intersect(col_names, c("Dwelling Type", "dwelling_type", "Dimension"))[1]
    if (is.na(dt_col)) dt_col <- col_names[grepl("dwelling|type|Dwelling", col_names, ignore.case = TRUE)][1]

    cat("  Using columns: date='", date_col, "', value='", val_col,
        "', dtype='", dt_col, "'\n", sep = "")

    # Process all CSD data
    all_csd_rows <- list()

    for (uid in names(csd_data_list)) {
      dat <- csd_data_list[[uid]]

      processed <- tryCatch({
        dat |>
          mutate(
            year = as.integer(substr(as.character(.data[[date_col]]), 1, 4)),
            value = as.numeric(.data[[val_col]]),
            dtype = case_when(
              grepl("Single", as.character(.data[[dt_col]]), ignore.case = TRUE) ~ "single",
              grepl("Semi", as.character(.data[[dt_col]]), ignore.case = TRUE) ~ "semi",
              grepl("Row", as.character(.data[[dt_col]]), ignore.case = TRUE) ~ "row",
              grepl("Apartment", as.character(.data[[dt_col]]), ignore.case = TRUE) ~ "apartment",
              grepl("All|Total", as.character(.data[[dt_col]]), ignore.case = TRUE) ~ "total",
              TRUE ~ NA_character_
            ),
            geo_code = uid
          ) |>
          filter(!is.na(dtype), !is.na(value), year >= YEAR_MIN, year <= YEAR_MAX) |>
          select(year, geo_code, dtype, value)
      }, error = function(e) NULL)

      if (!is.null(processed) && nrow(processed) > 0) {
        all_csd_rows[[uid]] <- processed
      }
    }

    if (length(all_csd_rows) > 0) {
      csd_starts_combined <- bind_rows(all_csd_rows)

      # Get GEO names for CSDs
      csd_names_df <- csd_name_lookup |>
        rename(geo_code_name = geo_code)

      # Pivot to wide format
      csd_starts_final <- csd_starts_combined |>
        pivot_wider(names_from = dtype, values_from = value, values_fill = 0) |>
        left_join(csd_name_lookup, by = "geo_code") |>
        rename(GEO_raw = GEO)

      # Clean CSD name: remove province suffix
      csd_starts_final <- csd_starts_final |>
        mutate(GEO = sub(",\\s*(Newfoundland and Labrador|Prince Edward Island|Nova Scotia|New Brunswick|Quebec|Ontario|Manitoba|Saskatchewan|Alberta|British Columbia|Yukon|Northwest Territories|Nunavut).*$", "", GEO_raw)) |>
        mutate(GEO = sub("\\s*\\(.*\\)\\s*$", "", GEO)) |>  # Remove (TYPE) suffix
        select(-GEO_raw)

      # Ensure all dtype columns exist
      for (col in c("total", "single", "semi", "row", "apartment")) {
        if (!(col %in% names(csd_starts_final))) {
          csd_starts_final[[col]] <- 0
        }
      }

      # If 'total' is 0 but we have components, compute total
      csd_starts_final <- csd_starts_final |>
        mutate(
          component_sum = single + semi + row + apartment,
          total = ifelse(total == 0 & component_sum > 0, component_sum, total)
        ) |>
        select(-component_sum)

      cat("  Processed CSD starts: ", nrow(csd_starts_final), " rows, ",
          n_distinct(csd_starts_final$geo_code), " CSDs\n")
    }
  }
}

# =============================================================
# CSD Coordinates
# =============================================================

csd_coords <- list()

if (INCLUDE_CSDS && has_sf && !is.null(csd_starts_final)) {
  cat("\n  Fetching CSD coordinates from CMHC geography...\n")

  tryCatch({
    set_cmhc_cache_path(tempdir())
    sf_use_s2(FALSE)  # Disable s2 to avoid invalid geometry errors
    csd_geo <- get_cmhc_geography(level = "CSD")

    if (!is.null(csd_geo) && nrow(csd_geo) > 0) {
      # Fix invalid geometries and transform to WGS84 (lat/lng)
      csd_geo <- st_make_valid(csd_geo)
      csd_geo_wgs <- st_transform(csd_geo, 4326)

      # Compute centroids
      centroids <- suppressWarnings(st_centroid(st_geometry(csd_geo_wgs)))
      coords_mat <- st_coordinates(centroids)

      # Use CSDUID column (not GeoUID)
      geo_uids <- as.character(csd_geo$CSDUID)

      for (j in seq_len(nrow(csd_geo))) {
        csd_coords[[geo_uids[j]]] <- list(
          lat = round(coords_mat[j, 2], 4),
          lng = round(coords_mat[j, 1], 4)
        )
      }
    }
  }, error = function(e) {
    cat("  Warning: could not fetch CSD geography: ", conditionMessage(e), "\n")
  })

  cat("  CSD coordinates found: ", length(csd_coords), "\n")
}

# Fallback: for CSDs without coordinates, use CMA center
# Derive CMA from first 3 digits of CSD code? No - CSD codes don't embed CMA.
# Instead, derive province from first 2 digits.
# We'll skip CSDs without coordinates on the map (they'll still be searchable).

# =============================================================
# Build geographies
# =============================================================

extract_prov_from_geo <- function(geo_str) {
  for (p in names(PROV_CODE_FROM_NAME)) {
    if (grepl(p, geo_str, fixed = TRUE)) return(PROV_CODE_FROM_NAME[p])
  }
  return(NA_character_)
}

clean_cma_name <- function(geo_str) {
  name <- sub(",\\s*(Newfoundland and Labrador|Prince Edward Island|Nova Scotia|New Brunswick|Quebec|Ontario|Manitoba|Saskatchewan|Alberta|British Columbia|Yukon|Northwest Territories|Nunavut)$", "", geo_str)
  name <- sub(",\\s*\\w+\\s+part,\\s*\\w+$", "", name)
  trimws(name)
}

build_geo <- function(starts_df, pop_df, geo_prefix, geo_type,
                      coords_lookup = NULL) {
  merged <- starts_df |>
    inner_join(pop_df, by = c("year", "geo_code")) |>
    mutate(per_1k = round(total / pop * 1000, 2))

  geo_ids <- unique(merged$geo_code)
  result <- list()

  for (gc in geo_ids) {
    geo_data <- merged |> filter(geo_code == gc) |> arrange(year)
    if (nrow(geo_data) == 0) next

    raw_name <- as.character(geo_data$GEO[1])
    if (geo_type == "cma") {
      geo_name <- clean_cma_name(raw_name)
      prov_code <- extract_prov_from_geo(raw_name)
    } else if (geo_type == "csd") {
      geo_name <- raw_name
      # Derive province from first 2 digits of CSD code
      prov_code <- substr(gc, 1, 2)
    } else {
      geo_name <- raw_name
      prov_code <- NULL
    }

    # Build time series with 4 dwelling types
    ts <- list()
    for (i in seq_len(nrow(geo_data))) {
      row <- geo_data[i, ]
      ts[[as.character(row$year)]] <- list(
        per_1k = row$per_1k,
        total = round(row$total),
        single = round(if ("single" %in% names(row)) row$single else 0),
        semi = round(if ("semi" %in% names(row)) row$semi else 0),
        row = round(if ("row" %in% names(row)) row$row else 0),
        apartment = round(if ("apartment" %in% names(row)) row$apartment else 0),
        pop = round(row$pop)
      )
    }

    latest_year <- max(geo_data$year)
    latest <- geo_data |> filter(year == latest_year)
    peak_row <- geo_data |> slice_max(per_1k, n = 1, with_ties = FALSE)

    # =========================================================
    # IMPROVED CLASSIFICATION: Needs-adjusted methodology
    # =========================================================
    # 1. Smoothed starts rate (3-year average to reduce noise)
    recent_years <- sort(geo_data$year, decreasing = TRUE)[1:min(SMOOTH_WINDOW, nrow(geo_data))]
    recent <- geo_data |> filter(year %in% recent_years)
    smoothed_per_1k <- round(mean(recent$per_1k, na.rm = TRUE), 2)

    # 2. Population growth rate (annualized over last 5 years)
    pop_years <- sort(geo_data$year)
    pop_window <- min(5, length(pop_years) - 1)
    if (pop_window >= 1) {
      pop_end <- geo_data |> filter(year == max(pop_years)) |> pull(pop)
      pop_start <- geo_data |> filter(year == pop_years[length(pop_years) - pop_window]) |> pull(pop)
      pop_growth_rate <- ((pop_end / pop_start) ^ (1 / pop_window)) - 1
    } else {
      pop_growth_rate <- 0.01  # Default 1% if insufficient data
    }

    # 3. Needs-based target (starts per 1,000 needed)
    # Components:
    #   a) Growth demand: pop_growth / household_size, expressed per 1K
    #   b) Replacement: ~0.2% of existing stock annually
    #      Stock proxy ≈ pop / persons_per_unit
    #   c) Expressed per 1,000 people
    growth_units_per_1k <- (pop_growth_rate * 1000) / AVG_HOUSEHOLD_SIZE
    replacement_per_1k <- (REPLACEMENT_RATE_PCT / 100) * (1000 / PERSONS_PER_UNIT)
    target_per_1k <- round(growth_units_per_1k + replacement_per_1k, 2)
    # Floor at a minimum of 2.0 per 1K (even shrinking areas need some replacement)
    target_per_1k <- max(target_per_1k, 2.0)

    # 4. Gap: how many units short (or surplus) per year
    annual_gap <- round((target_per_1k - smoothed_per_1k) * latest$pop / 1000)

    # 5. Classification using BOTH national comparison AND needs target
    nat_avg_latest <- national_avg |> filter(year == latest_year) |> pull(avg_per_1k)
    ratio_to_national <- if (length(nat_avg_latest) > 0 && nat_avg_latest > 0) {
      smoothed_per_1k / nat_avg_latest
    } else {
      1.0
    }
    ratio_to_need <- if (target_per_1k > 0) {
      smoothed_per_1k / target_per_1k
    } else {
      1.0
    }

    # Combined score: weighted average (60% needs-based, 40% national comparison)
    # This rewards areas meeting their own growth needs while still
    # benchmarking against the national average
    combined_score <- 0.6 * ratio_to_need + 0.4 * ratio_to_national

    classification <- case_when(
      combined_score < 0.5 ~ "Underbuilding",
      combined_score < 0.8 ~ "Below Average",
      combined_score <= 1.2 ~ "On Pace",
      combined_score <= 2.0 ~ "Building Boom",
      TRUE ~ "Surge"
    )

    # Consecutive years under national average
    consecutive_under <- 0
    for (y in sort(geo_data$year, decreasing = TRUE)) {
      nat <- national_avg |> filter(year == y) |> pull(avg_per_1k)
      geo_val <- geo_data |> filter(year == y) |> pull(per_1k)
      if (length(nat) > 0 && length(geo_val) > 0 && geo_val < nat) {
        consecutive_under <- consecutive_under + 1
      } else {
        break
      }
    }

    id <- paste0(geo_prefix, "_", gc)
    entry <- list(
      name = geo_name,
      type = geo_type,
      geo_code = gc,
      province_code = prov_code,
      latest_per_1k = latest$per_1k,
      smoothed_per_1k = smoothed_per_1k,
      target_per_1k = target_per_1k,
      annual_gap = annual_gap,
      pop_growth_rate = round(pop_growth_rate * 100, 2),
      ratio_to_national = round(ratio_to_national, 2),
      ratio_to_need = round(ratio_to_need, 2),
      classification = classification,
      percentile = 0,
      peak_year = peak_row$year,
      peak_per_1k = peak_row$per_1k,
      consecutive_under = consecutive_under,
      small_pop = latest$pop < SMALL_POP_THRESHOLD,
      time_series = ts
    )

    # Add coordinates for CSDs
    if (geo_type == "csd" && !is.null(coords_lookup) && gc %in% names(coords_lookup)) {
      entry$lat <- coords_lookup[[gc]]$lat
      entry$lng <- coords_lookup[[gc]]$lng
    }

    result[[id]] <- entry
  }

  result
}

cat("\n  Building province geographies...\n")
prov_geos <- build_geo(starts_prov_final, pop_prov, "PR", "province")
cat("    Provinces: ", length(prov_geos), "\n")

cat("  Building CMA geographies...\n")
cma_geos <- build_geo(starts_cma_final, pop_cma, "CMA", "cma")
cat("    CMAs: ", length(cma_geos), "\n")

# Build CSD geographies
csd_geos <- list()
if (INCLUDE_CSDS && !is.null(csd_starts_final) && nrow(csd_starts_final) > 0) {
  cat("  Building CSD geographies...\n")

  # CSD population for joining (only qualifying CSDs)
  pop_csd_filtered <- pop_csd |>
    filter(geo_code %in% unique(csd_starts_final$geo_code)) |>
    select(year, geo_code, pop) |>
    distinct()

  csd_geos <- build_geo(csd_starts_final, pop_csd_filtered, "CSD", "csd",
                         coords_lookup = csd_coords)
  cat("    CSDs: ", length(csd_geos), "\n")
}

# Combine
all_geos <- c(prov_geos, cma_geos, csd_geos)

# Compute percentiles (excluding small-pop areas)
per_1k_values <- sapply(all_geos, function(g) {
  if (!g$small_pop) g$latest_per_1k else NA
})
per_1k_values <- per_1k_values[!is.na(per_1k_values)]

for (id in names(all_geos)) {
  val <- all_geos[[id]]$latest_per_1k
  count_below <- sum(per_1k_values < val, na.rm = TRUE)
  all_geos[[id]]$percentile <- round(count_below / length(per_1k_values) * 100)
}

# National avg as named list
nat_avg_list <- setNames(
  as.list(national_avg$avg_per_1k),
  as.character(national_avg$year)
)

# Final output
years_available <- sort(unique(national_avg$year))

output <- list(
  meta = list(
    years = years_available,
    national_avg = nat_avg_list,
    methodology = list(
      avg_household_size = AVG_HOUSEHOLD_SIZE,
      replacement_rate_pct = REPLACEMENT_RATE_PCT,
      smooth_window = SMOOTH_WINDOW,
      description = "Classification uses a needs-adjusted score combining population-growth-based housing target (60%) with national average comparison (40%). Target = (pop_growth_rate / household_size + replacement_rate) per 1K people."
    )
  ),
  geographies = all_geos
)

output_path <- file.path(output_dir, "starts_data.json")
write_json(output, output_path, auto_unbox = TRUE, pretty = FALSE)
cat("\n  Saved: ", output_path, "\n")
cat("    Size: ", round(file.info(output_path)$size / 1024, 1), " KB\n")

# Geo list for autocomplete
geo_list <- lapply(names(all_geos), function(id) {
  g <- all_geos[[id]]
  prov_abbr <- if (g$type == "province") {
    PROV_ABBR[g$geo_code]
  } else if (!is.null(g$province_code) && !is.na(g$province_code)) {
    PROV_ABBR[g$province_code]
  } else {
    ""
  }
  list(
    id = id,
    name = g$name,
    type = g$type,
    province = unname(prov_abbr)
  )
})

geo_list_path <- file.path(output_dir, "geo_list.json")
write_json(geo_list, geo_list_path, auto_unbox = TRUE, pretty = FALSE)
cat("  Saved: ", geo_list_path, "\n")

# =============================================================
# Spot checks
# =============================================================
cat("\n", paste(rep("=", 60), collapse = ""), "\n")
cat("SPOT CHECKS\n")
cat(paste(rep("=", 60), collapse = ""), "\n")

spot_ids <- c("PR_35", "PR_59", "PR_48", "CMA_535", "CMA_933", "CMA_825")

for (id in spot_ids) {
  if (id %in% names(all_geos)) {
    g <- all_geos[[id]]
    cat("\n  ", g$name, " (", id, ")\n", sep = "")
    cat("    Latest per 1K: ", g$latest_per_1k, "\n")
    cat("    Smoothed per 1K: ", g$smoothed_per_1k, " (", SMOOTH_WINDOW, "-yr avg)\n")
    cat("    Target per 1K: ", g$target_per_1k, " (pop growth ", g$pop_growth_rate, "%/yr)\n")
    cat("    Ratio to national: ", g$ratio_to_national, " | Ratio to need: ", g$ratio_to_need, "\n")
    cat("    Annual gap: ", g$annual_gap, " units\n")
    cat("    Classification: ", g$classification, "\n")
    ts_years <- sort(names(g$time_series))
    latest_ts <- g$time_series[[tail(ts_years, 1)]]
    cat("    Single: ", latest_ts$single, " | Semi: ", latest_ts$semi,
        " | Row: ", latest_ts$row, " | Apt: ", latest_ts$apartment, "\n")
    cat("    Years: ", ts_years[1], "-", tail(ts_years, 1), "\n")
  }
}

# Show a few CSDs if available
csd_ids <- names(all_geos)[grepl("^CSD_", names(all_geos))]
if (length(csd_ids) > 0) {
  cat("\n  Sample CSDs:\n")
  for (id in head(csd_ids, 5)) {
    g <- all_geos[[id]]
    has_coords <- !is.null(g$lat)
    cat("    ", g$name, " (", id, ") - ",
        g$latest_per_1k, " per 1K",
        if (has_coords) paste0(" [", g$lat, ",", g$lng, "]") else " [no coords]",
        "\n", sep = "")
  }
}

cat("\nTotal geographies: ", length(all_geos),
    " (", length(prov_geos), " prov + ", length(cma_geos), " CMA + ",
    length(csd_geos), " CSD)\n")
cat("Done!\n")

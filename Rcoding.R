# ==============================================================================
# STS3409: Computational Statistics - Group Assignment 1
# Member 1 (Zero-Config Local + GitHub Cloud Fallback Version):
#   Part 1: Data Ingestion, Validation & Cleaning
#   Part 2: Data Dictionary Generation
#   Part 3: Temporal Dependence (ACF/Seasonality), i.i.d. Subsets & Distribution Justification
#   PART 4: BUNDLE ALL OUTPUTS INTO A SINGLE ZIP FILE
# Repository: https://github.com/Chang33456/STS3409
# Input Files: Air_Pres.csv, Air_Temp.csv, Wind_speed.csv
# ==============================================================================

library(dplyr)
library(readr)
library(stringr)
library(lubridate)

# ------------------------------------------------------------------------------
# 0. AUTO-DETECT PROJECT FOLDER & LOCAL/GITHUB CLOUD FALLBACK
# ------------------------------------------------------------------------------
get_project_dir <- function() {
  # 1. If running in RStudio, automatically locate the folder containing this R script
  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    ctx_path <- tryCatch(rstudioapi::getSourceEditorContext()$path, error = function(e) "")
    if (nzchar(ctx_path) && file.exists(ctx_path)) {
      return(dirname(ctx_path))
    }
  }
  # 2. If sourced via source("..."), locate the script's directory
  cmd_args <- commandArgs(trailingOnly = FALSE)
  file_arg <- grep("^--file=", cmd_args, value = TRUE)
  if (length(file_arg) > 0) {
    return(dirname(normalizePath(sub("^--file=", "", file_arg[1]))))
  }
  # 3. Fallback to current working directory
  return(getwd())
}

project_dir <- get_project_dir()
setwd(project_dir)
cat("Working directory set to:", project_dir, "\n\n")

# Locate CSV locally first; if missing, automatically fetch from GitHub repo
locate_csv <- function(filename) {
  candidates <- c(
    file.path(project_dir, filename),
    file.path(project_dir, "data", "raw", filename),
    file.path(Sys.getenv("USERPROFILE"), "Downloads", filename),
    file.path(path.expand("~"), "Downloads", filename)
  )
  found <- candidates[file.exists(candidates)]
  if (length(found) > 0) {
    return(found[1])
  }
  
  # Cloud fallback: read directly from your public GitHub repository
  github_url <- paste0("https://raw.githubusercontent.com/Chang33456/STS3409/main/", filename)
  message("Local '", filename, "' not found -> Reading directly from GitHub:\n  ", github_url)
  return(github_url)
}

# Create clean output subfolders automatically
dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
dir.create("docs", recursive = TRUE, showWarnings = FALSE)

# ==============================================================================
# PART 1: DATA INGESTION, VALIDATION & CLEANING
# ==============================================================================
parse_giovanni_csv <- function(filepath, clean_col_name, fill_sentinel = -9999) {
  meta <- readLines(filepath, n = 7, warn = FALSE)
  cat("Reading:", basename(filepath), "\n")
  cat("  Metadata:", meta[1], "\n")
  cat("  Sentinel:", meta[7], "\n")
  
  raw_df <- read_csv(
    filepath,
    skip = 8,
    col_types = cols(
      time = col_character(),
      .default = col_double()
    ),
    show_col_types = FALSE
  )
  
  names(raw_df) <- str_trim(names(raw_df))
  raw_value_col <- names(raw_df)[2]
  
  raw_df %>%
    transmute(
      date = as.Date(str_trim(time), format = "%Y-%m-%d"),
      !!clean_col_name := if_else(.data[[raw_value_col]] == fill_sentinel,
                                  NA_real_,
                                  .data[[raw_value_col]])
    )
}

# Locate the 3 CSV files (local first, GitHub cloud fallback second)
file_psurf <- locate_csv("Air_Pres.csv")
file_tair  <- locate_csv("Air_Temp.csv")
file_wind  <- locate_csv("Wind_speed.csv")

df_psurf <- parse_giovanni_csv(file_psurf, "psurf_pa")
df_tair  <- parse_giovanni_csv(file_tair,  "tair_k")
df_wind  <- parse_giovanni_csv(file_wind,  "wind_ms")

climate_clean <- df_psurf %>%
  inner_join(df_tair, by = "date") %>%
  inner_join(df_wind, by = "date") %>%
  arrange(date)

n_dups <- sum(duplicated(climate_clean$date))
expected_dates <- seq(min(climate_clean$date), max(climate_clean$date), by = "day")
missing_dates <- setdiff(expected_dates, climate_clean$date)

if (length(missing_dates) > 0) {
  warning("Padding ", length(missing_dates), " missing calendar dates with NA.")
  climate_clean <- tibble(date = expected_dates) %>%
    left_join(climate_clean, by = "date")
}

climate_clean <- climate_clean %>%
  mutate(
    country   = "Vietnam",
    year      = year(date),
    month     = month(date),
    doy       = yday(date),
    psurf_hpa = psurf_pa / 100.0,   # Pascals (Pa) -> Hectopascals (hPa)
    tair_c    = tair_k - 273.15,    # Kelvin (K) -> Degrees Celsius (°C)
    season = case_when(
      month %in% c(12, 1, 2)   ~ "NE_Monsoon_DJF",
      month %in% c(3, 4, 5)    ~ "Pre_Monsoon_MAM",
      month %in% c(6, 7, 8, 9) ~ "SW_Monsoon_JJAS",
      month %in% c(10, 11)     ~ "Post_Monsoon_ON"
    )
  ) %>%
  select(
    country, date, year, month, doy, season,
    psurf_pa, psurf_hpa, tair_k, tair_c, wind_ms
  )

cat("\n================ PART 1: DATA CLEANING AUDIT ================\n")
cat("Country          : Vietnam (ASEAN)\n")
cat("Date Range       :", as.character(min(climate_clean$date)), "to",
    as.character(max(climate_clean$date)), "\n")
cat("Total Years      :", n_distinct(climate_clean$year), "years\n")
cat("Sample Size (n)  :", nrow(climate_clean), "daily records per variable (GA1 Min: 18,250)\n")
cat("Duplicate Dates  :", n_dups, " | Calendar Gaps:", length(missing_dates), "\n")

write_csv(climate_clean, "data/processed/vietnam_climate_daily_clean.csv")
saveRDS(climate_clean, "data/processed/vietnam_climate_daily_clean.rds")

# ==============================================================================
# PART 2: DATA DICTIONARY GENERATION
# ==============================================================================
num_stats <- function(x) {
  c(
    missing_count = sum(is.na(x)),
    mean = sprintf("%.2f", mean(x, na.rm = TRUE)),
    sd   = sprintf("%.2f", sd(x, na.rm = TRUE)),
    min  = sprintf("%.2f", min(x, na.rm = TRUE)),
    max  = sprintf("%.2f", max(x, na.rm = TRUE))
  )
}

s_year  <- num_stats(climate_clean$year)
s_month <- num_stats(climate_clean$month)
s_doy   <- num_stats(climate_clean$doy)
s_ppa   <- num_stats(climate_clean$psurf_pa)
s_phpa  <- num_stats(climate_clean$psurf_hpa)
s_tk    <- num_stats(climate_clean$tair_k)
s_tc    <- num_stats(climate_clean$tair_c)
s_wind  <- num_stats(climate_clean$wind_ms)

data_dictionary <- tibble::tribble(
  ~variable_name, ~source_file, ~data_type, ~description, ~raw_unit, ~clean_unit, ~conversion_formula, ~missing_sentinel, ~missing_count, ~mean, ~sd, ~min, ~max,
  "country",   "Derived (shp_239)", "Character",        "Selected ASEAN country name (Vietnam)",                      "None",     "None",     "Constant ('Vietnam')",        "None",  sum(is.na(climate_clean$country)), "NA",        "NA",        "Vietnam",        "Vietnam",
  "date",      "Air_Pres.csv",      "Date",             "Calendar observation date (YYYY-MM-DD)",                     "ISO Date", "Date",     "as.Date(time)",               "None",  sum(is.na(climate_clean$date)),    "NA",        "NA",        as.character(min(climate_clean$date)), as.character(max(climate_clean$date)),
  "year",      "Derived",           "Integer",          "Calendar year (65 full years)",                            "None",     "Year",     "lubridate::year(date)",       "None",  as.integer(s_year[1]),  s_year[2],   s_year[3],   s_year[4],        s_year[5],
  "month",     "Derived",           "Integer",          "Calendar month (1 = Jan to 12 = Dec)",                       "None",     "Month",    "lubridate::month(date)",      "None",  as.integer(s_month[1]), s_month[2],  s_month[3],  s_month[4],       s_month[5],
  "doy",       "Derived",           "Integer",          "Day of calendar year (1 to 366)",                            "None",     "Day",      "lubridate::yday(date)",       "None",  as.integer(s_doy[1]),   s_doy[2],    s_doy[3],    s_doy[4],         s_doy[5],
  "season",    "Derived",           "Character",        "ASEAN / Vietnam monsoon regime (DJF / MAM / JJAS / ON)",     "None",     "Category", "Grouped by calendar month",   "None",  sum(is.na(climate_clean$season)),  "NA",        "NA",        "NE_Monsoon_DJF", "Post_Monsoon_ON",
  "psurf_pa",  "Air_Pres.csv",      "Numeric (double)", "Daily area-averaged surface air pressure (raw SI)",        "Pa",       "Pa",       "None (Raw SI)",               "-9999", as.integer(s_ppa[1]),   s_ppa[2],    s_ppa[3],    s_ppa[4],         s_ppa[5],
  "psurf_hpa", "Air_Pres.csv",      "Numeric (double)", "Daily area-averaged surface air pressure (meteorological)",  "Pa",       "hPa",      "psurf_pa / 100",              "-9999", as.integer(s_phpa[1]),  s_phpa[2],   s_phpa[3],   s_phpa[4],        s_phpa[5],
  "tair_k",    "Air_Temp.csv",      "Numeric (double)", "Daily area-averaged near-surface air temperature (raw SI)","K",        "K",        "None (Raw SI)",               "-9999", as.integer(s_tk[1]),    s_tk[2],     s_tk[3],     s_tk[4],          s_tk[5],
  "tair_c",    "Air_Temp.csv",      "Numeric (double)", "Daily area-averaged near-surface air temperature (Celsius)","K",       "degC",     "tair_k - 273.15",             "-9999", as.integer(s_tc[1]),    s_tc[2],     s_tc[3],     s_tc[4],          s_tc[5],
  "wind_ms",   "Wind_speed.csv",    "Numeric (double)", "Daily area-averaged near-surface wind speed",              "m/s",      "m/s",      "None (Raw SI)",               "-9999", as.integer(s_wind[1]),  s_wind[2],   s_wind[3],   s_wind[4],        s_wind[5]
)

write_csv(data_dictionary, "docs/data_dictionary.csv")

# ==============================================================================
# PART 3: TEMPORAL DEPENDENCE (ACF / SEASONALITY) & DISTRIBUTION JUSTIFICATION
# ==============================================================================
vars_check <- c("psurf_hpa", "tair_c", "wind_ms")

acf_diagnostics <- bind_rows(lapply(vars_check, function(v) {
  x <- na.omit(climate_clean[[v]])
  acf_vals <- acf(x, lag.max = 30, plot = FALSE)$acf
  lb_test  <- Box.test(x, lag = 10, type = "Ljung-Box")
  
  tibble(
    variable       = v,
    n_daily        = length(x),
    lag1_acf       = round(acf_vals[2], 4),
    lag7_acf       = round(acf_vals[8], 4),
    lag30_acf      = round(acf_vals[31], 4),
    ljung_box_Q10  = round(as.numeric(lb_test$statistic), 2),
    ljung_box_pval = lb_test$p.value
  )
}))

cat("\n================ PART 3A: TEMPORAL DEPENDENCE (ACF) ================\n")
print(acf_diagnostics)

seasonal_summary <- climate_clean %>%
  group_by(season) %>%
  summarise(
    n_days         = n(),
    psurf_hpa_mean = round(mean(psurf_hpa, na.rm = TRUE), 2),
    psurf_hpa_sd   = round(sd(psurf_hpa, na.rm = TRUE), 2),
    tair_c_mean    = round(mean(tair_c, na.rm = TRUE), 2),
    tair_c_sd      = round(sd(tair_c, na.rm = TRUE), 2),
    wind_ms_mean   = round(mean(wind_ms, na.rm = TRUE), 2),
    wind_ms_sd     = round(sd(wind_ms, na.rm = TRUE), 2),
    .groups        = "drop"
  )

cat("\n================ PART 3B: MONSOON SEASONALITY SUMMARY ================\n")
print(seasonal_summary)

annual_extremes <- climate_clean %>%
  group_by(year) %>%
  summarise(
    n_days        = n(),
    psurf_hpa_max = max(psurf_hpa, na.rm = TRUE),
    psurf_hpa_min = min(psurf_hpa, na.rm = TRUE),
    tair_c_max    = max(tair_c, na.rm = TRUE),
    tair_c_min    = min(tair_c, na.rm = TRUE),
    wind_ms_max   = max(wind_ms, na.rm = TRUE),
    .groups       = "drop"
  )

daily_thinned_10d <- climate_clean %>%
  arrange(date) %>%
  slice(seq(1, n(), by = 10))

calc_skew <- function(x) {
  x <- na.omit(x)
  round(mean((x - mean(x))^3) / (sd(x)^3), 4)
}

dist_justification <- tibble::tribble(
  ~variable, ~support, ~empirical_skewness, ~candidate_mle_distributions, ~climatological_literature_justification,
  "Near-Surface Wind Speed (wind_ms)", "(0, +Inf)", calc_skew(climate_clean$wind_ms),
  "Weibull (2-param), Gamma, Lognormal",
  "Strictly positive and right-skewed boundary-layer wind speeds follow 2-parameter Weibull and Gamma laws (Justus et al., 1978; Carta et al., 2009).",
  "Near-Surface Air Temperature (tair_c)", "(-Inf, +Inf)", calc_skew(climate_clean$tair_c),
  "Normal (within season), GEV (annual maxima)",
  "Seasonally stratified daily temperatures approximate Gaussian fluctuations (Wilks, 2011), while annual heat extremes follow GEV theory (Coles, 2001).",
  "Surface Air Pressure (psurf_hpa)", "(0, +Inf)", calc_skew(climate_clean$psurf_hpa),
  "Normal (within season), GEV (annual minima/maxima)",
  "Hydrostatic surface pressure exhibits symmetric synoptic fluctuations within monsoon regimes and GEV behavior in cyclone/anticyclone extremes."
)

write_csv(acf_diagnostics, "docs/acf_temporal_diagnostics.csv")
saveRDS(annual_extremes, "data/processed/vietnam_climate_annual_extremes.rds")
write_csv(annual_extremes, "data/processed/vietnam_climate_annual_extremes.csv")
saveRDS(daily_thinned_10d, "data/processed/vietnam_climate_thinned_10d.rds")
write_csv(dist_justification, "docs/distribution_justification.csv")

cat("\nDone! All cleaned datasets and documentation saved inside:\n  ", project_dir, "\n")

# ==============================================================================
# PART 4: BUNDLE ALL OUTPUTS INTO A SINGLE ZIP FILE
# ==============================================================================
output_files <- c(
  list.files("data/processed", full.names = TRUE),
  list.files("docs", full.names = TRUE)
)

zip_filename <- "Member1_Vietnam_Climate_Outputs.zip"

if (requireNamespace("zip", quietly = TRUE)) {
  zip::zipr(zipfile = zip_filename, files = output_files)
} else {
  # Windows PowerShell fallback (works without Rtools)
  system2("powershell", args = c(
    "-Command",
    sprintf("Compress-Archive -Path 'data/processed/*', 'docs/*' -DestinationPath '%s' -Force", zip_filename)
  ))
}

cat("All outputs compiled into single ZIP file:", file.path(project_dir, zip_filename), "\n")

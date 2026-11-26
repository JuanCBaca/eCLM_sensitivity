
# ============================================================
# Plant Hydraulics Sensitivity Analysis
#
# Script:
#   prepare_psi_comparison_data.R
#
# Purpose:
#   Extract CLM-simulated vegetation water potential and
#   prepare leaf water potential observations at FR-Pue.
# ============================================================


# ============================================================
# Load packages and project settings
# ============================================================

library(ncdf4)

source("scripts/00_project_settings.R")


# ============================================================
# Load observations
# ============================================================

file_Pue <- file.path(
  path_observations,
  "psi_data",
  "Puechabon_Quercus_ilex_y.csv"
)

obs_Pue <- read.csv(
  file_Pue,
  skip = 2,
  header = FALSE
)

colnames(obs_Pue) <- names(
  read.csv(file_Pue, nrows = 0)
)

obs_Pue <- obs_Pue %>%
  mutate(
    date = make_date(year, 1, 1) + days(doy - 1)
  )

# ============================================================
# Define NetCDF extraction functions
# ============================================================

# Convert no-leap calendar dates to Gregorian dates
noleap_to_date <- function(time_values, time_units) {
  
  origin <- as.Date(
    str_extract(time_units, "\\d{4}-\\d{2}-\\d{2}")
  )
  
  month_days <- c(
    31, 28, 31, 30, 31, 30,
    31, 31, 30, 31, 30, 31
  )
  
  origin_doy <- sum(
    month_days[seq_len(as.integer(format(origin, "%m")) - 1)]
  ) + as.integer(format(origin, "%d")) - 1
  
  total_days <- origin_doy + time_values
  
  year <- as.integer(format(origin, "%Y")) +
    floor(total_days / 365)
  
  doy <- total_days %% 365
  
  dates <- as.Date(sprintf("%04d-01-01", year)) + doy
  
  leap_year <- (year %% 4 == 0 & year %% 100 != 0) |
    year %% 400 == 0
  
  dates + as.integer(leap_year & doy >= 59)
}


# Extract sunlit vegetation water potential from a NetCDF file
extract_netcdf <- function(file) {
  
  nc <- nc_open(file)
  on.exit(nc_close(nc))
  
  time_values <- nc$dim$time$vals
  time_units  <- nc$dim$time$units
  calendar    <- nc$dim$time$calendar
  
  if (!calendar %in% c("noleap", "365_day")) {
    stop("Unexpected calendar in file: ", file)
  }
  
  if (!"VEGWP" %in% names(nc$var)) {
    stop("Variable VEGWP not found in: ", file)
  }
  
  dates <- noleap_to_date(time_values, time_units)
  
  values <- ncvar_get(
    nc,
    "VEGWP",
    start = c(1, 1, 1),
    count = c(-1, 1, -1)
  )
  
  values <- as.numeric(values)
  
  if (length(values) != length(dates)) {
    stop("Unexpected number of VEGWP values in: ", file)
  }
  
  tibble(
    date = dates,
    VEGWP_sun = values
  )
}


# Read all NetCDF files from a station directory
read_clm_station <- function(input_dir) {
  
  files <- list.files(
    input_dir,
    pattern = "^clmoas\\.clm2_[0-9]{4}\\.h0\\..*\\.nc$",
    full.names = TRUE
  )
  
  if (length(files) == 0) {
    stop("No CLM NetCDF files found in: ", input_dir)
  }
  
  map_dfr(files, extract_netcdf) %>%
    arrange(date)
}


# ============================================================
# Load CLM simulations
# ============================================================

# Local directory containing the raw FR-Pue NetCDF files
path_clm_Pue <- file.path(path_clm_data, "FR-Pue_hist")

clm_data_Pue <- read_clm_station(path_clm_Pue)


# ============================================================
# Calculate climatological summaries
# ============================================================

clm_stats_Pue <- clm_data_Pue %>%
  group_by(date) %>%
  summarise(
    VEGWP_sun_median = if (all(is.na(VEGWP_sun))) {
      NA_real_
    } else {
      median(VEGWP_sun, na.rm = TRUE)
    },
    VEGWP_sun_min = if (all(is.na(VEGWP_sun))) {
      NA_real_
    } else {
      min(VEGWP_sun, na.rm = TRUE)
    },
    VEGWP_sun_max = if (all(is.na(VEGWP_sun))) {
      NA_real_
    } else {
      max(VEGWP_sun, na.rm = TRUE)
    },
    .groups = "drop"
  )


# ============================================================
# Save processed data
# ============================================================

saveRDS(
  obs_Pue,
  file.path(path_processed, "obs_Pue.rds")
)

saveRDS(
  clm_stats_Pue,
  file.path(path_processed, "clm_stats_Pue.rds")
)

message("FR-Pue psi comparison data successfully prepared and saved.")

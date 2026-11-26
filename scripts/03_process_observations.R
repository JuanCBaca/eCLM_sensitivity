# ============================================================
# Plant Hydraulics Sensitivity Analysis
#
# Script:
#   03_process_observations.R
#
# Purpose:
#   Read the ICOS monthly observations, convert them to tidy
#   format, add metadata and save the processed dataset.
# ============================================================

# ============================================================
# Load project settings
# ============================================================

source("scripts/00_project_settings.R")

# ============================================================
# Read observations
# ============================================================

observations_raw <- readr::read_csv(
  file.path(
    path_observations,
    "ICOS_monthly_fluxes.csv"
  ),
  show_col_types = FALSE
)

# ============================================================
# Convert to tidy format
# ============================================================

observations_data <- observations_raw %>%
  
  pivot_longer(
    cols = -time,
    names_to = "combined",
    values_to = "Value"
  ) %>%
  
  separate(
    combined,
    into = c("Station", "OutputVariable", "Method"),
    sep = "_",
    extra = "merge",
    fill = "right"
  ) %>%
  
  mutate(
    
    QC_type = case_when(
      is.na(Method) ~ "Measurement",
      str_detect(Method, "_QC$") ~ "QC",
      TRUE ~ "Measurement"
    ),
    
    Method = str_remove(
      Method,
      "_QC$"
    )
    
  ) %>%
  
  pivot_wider(
    names_from = QC_type,
    values_from = Value
  ) %>%
  
  rename(
    Value = Measurement
  ) %>%
  
  mutate(
    
    Date = ymd(
      paste0(time, "01")
    ),
    
    Year = year(Date),
    
    Month = month(Date),
    
    Station = str_replace_all(
      Station,
      "\\.",
      "-"
    )
    
  ) %>%
  
  select(
    Station,
    Date,
    Year,
    Month,
    OutputVariable,
    Method,
    Value,
    QC
  )

# ============================================================
# Propagate QC values to derived variables
# ============================================================

qc_lookup <- observations_data %>%
  filter(OutputVariable %in% c("LE","NEE")) %>%
  select(
    Station,
    Date,
    OutputVariable,
    QC
  ) %>%
  mutate(
    OutputVariable = recode(
      OutputVariable,
      LE = "ET",
      NEE = "GPP"
    )
  )

observations_data <- observations_data %>%
  left_join(
    qc_lookup,
    by = c(
      "Station",
      "Date",
      "OutputVariable"
    ),
    suffix = c("", "_derived")
  ) %>%
  mutate(
    QC = coalesce(QC, QC_derived)
  ) %>%
  select(-QC_derived) %>%
  arrange(
    Station,
    Date,
    OutputVariable,
    Method
  )
nrow(observations_data)

# ============================================================
# Save processed dataset
# ============================================================

saveRDS(
  observations_data,
  file.path(
    path_processed,
    "observations_data.rds"
  )
)

message("Observation dataset successfully created.")
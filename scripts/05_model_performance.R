# ============================================================
# Plant Hydraulics Sensitivity Analysis
#
# Script:
#   05_model_performance.R
#
# Purpose:
#   Create summary datasets for comparing ensemble simulations
#   with ICOS observations.
# ============================================================

# ============================================================
# Load project settings
# ============================================================

source("scripts/00_project_settings.R")


# ============================================================
# Load processed datasets
# ============================================================

ensemble_data <- readRDS(
  file.path(
    path_processed,
    "ensemble_data.rds"
  )
)

observations_data <- readRDS(
  file.path(
    path_processed,
    "observations_data.rds"
  )
)

sum(is.na(ensemble_data$Value))

# ============================================================
# Select observation products
# ============================================================

observations_selected <- observations_data %>%
  filter(
    (OutputVariable == "GPP" & Method == "NT_VUT_REF") |
      (OutputVariable == "NEE" & Method == "VUT_REF") |
      (OutputVariable == "ET")
  ) %>%
  drop_na(Value) %>%
  select(-Method) %>%
  filter(
    QC > 0.9 | is.na(QC)
  )

# ============================================================
# Calculate observation climatology
# ============================================================

observation_climatology <- observations_selected %>%
  
  group_by(
    Station,
    Month,
    OutputVariable
  ) %>%
  
  summarise(
    
    Mean = mean(Value),
    
    SD = sd(Value),
    
    Min = min(Value),
    
    Max = max(Value),
    
    N = n(),
    
    .groups = "drop"
    
  )

# ============================================================
# Calculate ensemble summary and join with observations
# ============================================================

ensemble_summary <- ensemble_data %>%
  
  group_by(
    Station,
    Month,
    OutputVariable
  ) %>%
  
  summarise(
    
    Mean = mean(Value),
    
    Median = median(Value),
    
    SD = sd(Value),
    
    Min = min(Value),
    
    Q5 = quantile(Value, 0.05),
    
    Q95 = quantile(Value, 0.95),
    
    Max = max(Value),
    
    Range = Max - Min,
    
    N = n(),
    
    .groups = "drop"
    
  )

model_performance_data <- ensemble_summary %>%
  left_join(
    observation_climatology,
    by = c("Station", "Month", "OutputVariable"),
    suffix = c("_ensemble", "_obs")
  )

# ============================================================
# Save derived datasets
# ============================================================

saveRDS(
  observation_climatology,
  file.path(
    path_derived,
    "observation_climatology.rds"
  )
)

saveRDS(
  ensemble_summary,
  file.path(
    path_derived,
    "ensemble_summary.rds"
  )
)

saveRDS(
  model_performance_data,
  file.path(
    path_derived,
    "model_performance_data.rds"
  )
)

message("Model performance datasets successfully created.")
# ============================================================
# Plant Hydraulics Sensitivity Analysis
#
# Script:
#   07_process_main_effect_profiles.R
#
# Purpose:
#   Summarize main-effect response curves and convert grid
#   points to the corresponding parameter values.
# ============================================================
# ============================================================
# Plant Hydraulics Sensitivity Analysis
#
# Script:
#   07_process_main_effect_profiles.R
#
# Purpose:
#   Summarize main-effect response curves and convert grid
#   points to the corresponding parameter values.
# ============================================================

# ============================================================
# Load project settings
# ============================================================

source("scripts/00_project_settings.R")

# ============================================================
# Load processed data
# ============================================================

main_effect_data <- readRDS(
  file.path(
    path_processed,
    "main_effect_data.rds"
  )
) %>%
  left_join(
    site_description %>%
      select(Site_code, PFT),
    by = c("Station" = "Site_code")
  )

# ============================================================
# Number of parameter levels
# ============================================================

n_levels <- n_distinct(main_effect_data$GridPoint)

# ============================================================
# Summarize main-effect profiles
# ============================================================

main_effect_profiles <- main_effect_data %>%
  filter(Month %in% 4:9) %>%
  rename(
    Parameter = Input
  ) %>%
  group_by(
    Analysis,
    Year,
    Station,
    PFT,
    OutputVariable,
    Month,
    Parameter,
    GridPoint
  ) %>%
  summarise(
    Mean = mean(Value),
    Median = median(Value),
    SD = sd(Value),
    Q25 = quantile(Value, 0.25),
    Q75 = quantile(Value, 0.75),
    Min = min(Value),
    Max = max(Value),
    N = n(),
    .groups = "drop"
  ) %>%
  left_join(
    ranges,
    by = c("Parameter", "PFT")
  ) %>%
  mutate(
    RelativePosition =
      (GridPoint - 1) /
      (n_levels - 1),
    ParameterValue =
      min +
      RelativePosition *
      (max - min)
  ) %>%
  relocate(
    ParameterValue,
    .after = Parameter
  ) %>%
  relocate(
    RelativePosition,
    .after = ParameterValue
  ) %>%
  arrange(
    Analysis,
    PFT,
    Station,
    OutputVariable,
    Month,
    Parameter,
    GridPoint
  )

# ============================================================
# Save processed dataset
# ============================================================

saveRDS(
  main_effect_profiles,
  file.path(
    path_derived,
    "main_effect_profiles.rds"
  )
)

message("Main-effect profiles successfully created.")




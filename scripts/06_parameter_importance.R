# ============================================================
# Plant Hydraulics Sensitivity Analysis
#
# Script:
#   06_parameter_importance.R
#
# Purpose:
#   Summarize Sobol main effects at different aggregation levels.
# ============================================================

# ============================================================
# Load project settings
# ============================================================

source("scripts/00_project_settings.R")
source("scripts/helper_functions.R")

# ============================================================
# Load processed sensitivity data
# ============================================================

sensitivity_data <- readRDS(
  file.path(
    path_processed,
    "sensitivity_data.rds"
  )
)

# ============================================================
# Monthly parameter importance
# ============================================================

parameter_importance_monthly <- sensitivity_data %>%
  filter(Month %in% 4:9) %>%
  select(
    Analysis,
    Year,
    Station,
    OutputVariable,
    Month,
    Effect,
    EffectType,
    Variance_percent
  )

parameter_importance_pftmonthly <- parameter_importance_monthly %>%
  join_site_metadata() %>%
  group_by(
    Analysis,
    Year,
    PFT,
    OutputVariable,
    Month,
    Effect,
    EffectType
  ) %>%
  summarise(
    MeanVariance = mean(Variance_percent),
    SDVariance = sd(Variance_percent),
    NStations = n(),
    .groups = "drop"
  ) 

# ============================================================
# Station averages
# ============================================================

parameter_importance_station <- parameter_importance_monthly %>%
  group_by(
    Analysis,
    Station,
    OutputVariable,
    Effect,
    EffectType
  ) %>%
  summarise(
    MeanVariance = mean(Variance_percent),
    SDVariance = sd(Variance_percent),
    NMonths = n(),
    .groups = "drop"
  ) %>%
  join_site_metadata()
# ============================================================
# PFT averages
# ============================================================

parameter_importance_pft <- parameter_importance_station %>%
  group_by(
    Analysis,
    PFT,
    OutputVariable,
    Effect,
    EffectType
  ) %>%
  summarise(
    Mean = mean(MeanVariance),
    SD = sd(MeanVariance),
    NStations = n(),
    .groups = "drop"
  )

# ============================================================
# Overall averages
# ============================================================

parameter_importance_overall <- parameter_importance_station %>%
  group_by(
    Analysis,
    OutputVariable,
    Effect,
    EffectType
  ) %>%
  summarise(
    Mean = mean(
      MeanVariance
    ),
    SD = sd(
      MeanVariance
    ),
    NStations = n(),
    .groups = "drop"
  )

# ============================================================
# Parameter importance by effect group
# ============================================================

parameter_importance_partition <- parameter_importance_overall %>%
  filter(Analysis == "climatology") %>%
  
  mutate(
    
    EffectGroup = case_when(
      
      EffectType == "main" ~ as.character(Effect),
      
      EffectType == "interaction" ~ "2-way interactions"
      
    )
    
  ) %>%
  
  group_by(
    
    OutputVariable,
    EffectGroup
    
  ) %>%
  
  summarise(
    
    Mean = sum(Mean),
    
    .groups = "drop"
    
  ) %>%
  
  mutate(
    
    EffectGroup = factor(
      EffectGroup,
      levels = c(
        "medlyn",
        "psi",
        "kmax",
        "krmax",
        "beta",
        "2-way interactions"
      )
    )
    
  )

# ============================================================
# Save derived datasets
# ============================================================

saveRDS(
  parameter_importance_monthly,
  file.path(
    path_derived,
    "parameter_importance_monthly.rds"
  )
)

saveRDS(
  parameter_importance_pftmonthly,
  file.path(
    path_derived,
    "parameter_importance_pftmonthly.rds"
  )
)

saveRDS(
  parameter_importance_station,
  file.path(
    path_derived,
    "parameter_importance_station.rds"
  )
)

saveRDS(
  parameter_importance_pft,
  file.path(
    path_derived,
    "parameter_importance_pft.rds"
  )
)

saveRDS(
  parameter_importance_overall,
  file.path(
    path_derived,
    "parameter_importance_overall.rds"
  )
)

saveRDS(
  parameter_importance_partition,
  file.path(
    path_derived,
    "parameter_importance_partition.rds"
  )
  
)

message("Parameter importance summaries successfully created.")
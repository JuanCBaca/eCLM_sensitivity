# ============================================================
# Plant Hydraulics Sensitivity Analysis
#
# Script:
#   19_table_2_S1_ensemble_metrics.R
#
# Purpose:
#   Calculate metrics comparing observations with 
#   ensemble median
# ============================================================

# ============================================================
# Load project settings
# ============================================================

source("scripts/00_project_settings.R")

# ============================================================
# Load and prepare data
# ============================================================

ensemble_observations <- readRDS(
  file.path(
    path_derived,
    "model_performance_data.rds"
  )
) %>% 
  left_join(
    site_description %>%
      select(
        Site_code, PFT
      ),
    by = join_by(Station == Site_code)
  ) %>%
  
  mutate(
    Station = factor(
      Station,
      levels = unique(
        Station[order(PFT, Station)]
      )
    )
  ) 

# ============================================================
# Calculate performance metrics
# ============================================================

performance_metrics <- ensemble_observations %>%
  filter(
    OutputVariable %in% c("ET", "GPP")
  ) %>%
  group_by(Station, OutputVariable) %>%
  summarise(
    
    # Keep only months with both observations and ensemble median
    n = sum(complete.cases(Mean_obs, Median)),
    
    # Pearson correlation
    Pearson_r = if (n >= 2) {
      cor(
        Mean_obs,
        Median,
        method = "pearson",
        use = "complete.obs"
      )
    } else {
      NA_real_
    },
    
    # RMSE
    RMSE = if (n > 0) {
      sqrt(
        mean(
          (Median[complete.cases(Mean_obs, Median)] -
             Mean_obs[complete.cases(Mean_obs, Median)])^2
        )
      )
    } else {
      NA_real_
    },
    
    # Mean bias error
    MBE = if (n > 0) {
      mean(
        Median[complete.cases(Mean_obs, Median)] -
          Mean_obs[complete.cases(Mean_obs, Median)]
      )
    } else {
      NA_real_
    },
    
    # Mean observed value
    Mean_obs_value = if (n > 0) {
      mean(
        Mean_obs[complete.cases(Mean_obs, Median)]
      )
    } else {
      NA_real_
    },
    
    .groups = "drop"
    
  ) %>%
  
  mutate(
    
    # Normalized metrics
    nRMSE_percent = 100 * RMSE / Mean_obs_value,
    
    nMBE_percent = 100 * MBE / Mean_obs_value
    
  )

summary_metrics <- performance_metrics %>%
  group_by(OutputVariable) %>%
  summarise(
    Pearson_r_median = median(Pearson_r, na.rm = TRUE),
    Pearson_r_min = min(Pearson_r, na.rm = TRUE),
    Pearson_r_max = max(Pearson_r, na.rm = TRUE),
    
    nRMSE_median = median(nRMSE_percent, na.rm = TRUE),
    nRMSE_min = min(nRMSE_percent, na.rm = TRUE),
    nRMSE_max = max(nRMSE_percent, na.rm = TRUE),
    
    nMBE_median = median(nMBE_percent, na.rm = TRUE),
    nMBE_min = min(nMBE_percent, na.rm = TRUE),
    nMBE_max = max(nMBE_percent, na.rm = TRUE),
    
    .groups = "drop"
  )

# ============================================================
# Table 2
# ============================================================

write_csv(
  summary_metrics,
  "tables/main/table2.csv"
)

# ============================================================
# Table S1
# ============================================================

write_csv(
  performance_metrics %>%
    arrange(
      OutputVariable
      ) %>%
    select(-n),
  "tables/supplementary/table_s1.csv"
  )

message("Tables 3 and S1 successfully generated.")

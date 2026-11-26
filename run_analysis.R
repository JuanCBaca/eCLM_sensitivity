
# run_analysis.R
# Run the complete analysis workflow

# Set project directory
project_dir <- here::here()
setwd(project_dir)

# Scripts to run
scripts_to_run <- c(
  "scripts/01_process_sensitivity_outputs.R",
  "scripts/02_process_main_effects.R",
  "scripts/03_process_observations.R",
  "scripts/04_process_ensemble.R",
  "scripts/05_model_performance.R",
  "scripts/06_parameter_importance.R",
  "scripts/07_main_effect_profiles.R",
  "scripts/08_process_emulator_cv.R",
  "scripts/09_figure_1_sites_ranges.R",
  "scripts/10_figure_2_ensemble_evaluation.R",
  "scripts/11_figure_3_parameter_importance_map.R",
  "scripts/12_figure_4_seasonality.R",
  "scripts/13_figure_5_main_effects.R",
  "scripts/14_figure_6_drought_vs_nondrought_years.R",
  "scripts/15_figure_7_mechanistic_pathways.R",
  "scripts/16_table_2_S1_ensemble_metrics.R",
  "scripts/17_statistical_analysis.R",
  "scripts/18_figure_S1_emulator.R",
  "scripts/19_figure_S2_meteorology.R",
  "scripts/20_figure_S3_station_seasonality.R",
  "scripts/21_figure_S4_psi_obs.R"
)

# Run scripts sequentially
for (script in scripts_to_run) {
  message("\n----------------------------------------")
  message("Running: ", script)
  message("----------------------------------------")
  
  source(file.path(project_dir, script), local = FALSE)
}

message("\nAnalysis workflow completed successfully.")

# ============================================================
# Plant Hydraulics Sensitivity Analysis
#
# Script:
#   18_figure_S1_emulator.R
#
# Purpose:
#   Diagnose Gaussian-process emulator performance and
#   identify potentially unreliable station × output × month
#   combinations prior to sensitivity analysis.
# ============================================================


# ============================================================
# Load project settings
# ============================================================

source("scripts/00_project_settings.R")

# ============================================================
# Load and prepare the data 
# ============================================================

emulator_cv <- readRDS(
  file.path(
    path_derived,
    "emulator_cv.rds"
  )
) %>%
  filter(
    Month %in% 4:9,
    !(Station == "DK-Vng" & Month == 9),
    !OutputVariable %in% c("KROOT", "NEE", "SOIL")
  ) %>%
  mutate(
    OutputVariable = factor(
      OutputVariable,
      levels = c("WPR", "WPL", "GS", "Tr", "ET","GPP")
    )
  )

# ============================================================
# CV metrics by output variable
# ============================================================

emulator_summary <- emulator_cv %>%
  group_by(OutputVariable) %>%
  summarise(
    
    n = n(),
    
    median_relative_RMSE =
      median(CV_relative_RMSE, na.rm = TRUE),
    
    q95_relative_RMSE =
      quantile(CV_relative_RMSE, 0.95, na.rm = TRUE),
    
    median_standardized_RMSE =
      median(CV_standardized_RMSE, na.rm = TRUE),
    
    q95_standardized_RMSE =
      quantile(CV_standardized_RMSE, 0.95, na.rm = TRUE),
    
    median_largest_standardized_error =
      median(
        CV_largest_standardized_error,
        na.rm = TRUE
      ),
    
    q95_largest_standardized_error =
      quantile(
        CV_largest_standardized_error,
        0.95,
        na.rm = TRUE
      ),
    
    .groups = "drop"
  ) 

# ============================================================
# Figure S1: Cross-validation standardized RMSE
# ============================================================

figs1 <- emulator_cv %>%
  ggplot(
    aes(
      OutputVariable,
      CV_standardized_RMSE
    )
  ) +
  geom_boxplot() +
  geom_hline(
    yintercept = 1,
    linetype = "dashed"
  ) +
  theme_bw(base_size = 11) +
  theme(
    axis.text = element_text(size = 10)
    ) +
  labs(
    x = NULL,
    y = "Cross-validation RMSSE"
  )

pdf("figures/supplementary/pdf/fig_s1.pdf", width = 13/2.54, height = 8/2.54)
print(figs1)
dev.off()

message("Figure S1 successfully generated.")
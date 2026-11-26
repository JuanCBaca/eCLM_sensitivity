
# ============================================================
# Plant Hydraulics Sensitivity Analysis
#
# Script:
#   21_figure_S4_psi_obs.R
#
# Purpose:
#   Compare observed leaf water potential with CLM-simulated
#   vegetation water potential at FR-Pue.
# ============================================================


# ============================================================
# Load project settings
# ============================================================

source("scripts/00_project_settings.R")

# ============================================================
# Load prepared data
# ============================================================

obs_Pue <- readRDS(
  file.path(path_processed, "obs_Pue.rds")
)

clm_stats_Pue <- readRDS(
  file.path(path_processed, "clm_stats_Pue.rds")
)

# ============================================================
# Figure S4: FR-Pue
# ============================================================

figs4 <- clm_stats_Pue %>%
  filter(date < "2010-01-01") %>%
  ggplot(aes(date)) +
  geom_ribbon(
    aes(
      ymin = VEGWP_sun_min / 100000,
      ymax = VEGWP_sun_max / 100000
    ),
    alpha = 0.3
  ) +
  geom_line(
    aes(y = VEGWP_sun_median / 100000)
  ) +
  geom_point(
    data = obs_Pue,
    aes(date, Pleaf)
  ) +
  scale_x_date(
    date_labels = "%b",
    expand = c(5/365, 5/365)
  ) +
  scale_y_continuous(
    expand = c(0, 0),
    limits = c(-5.5, 0),
    breaks = seq(-5, 0, 1)
  ) +
  theme_minimal(base_size = 11) +
  theme(
    axis.title.x = element_blank()
  ) +
  ylab("psi (MPa)")

pdf("figures/supplementary/pdf/fig_s4.pdf", width = 13/2.54,height = 8/2.54)
print(figs4)
dev.off()

message("Figure S4 successfully generated.")

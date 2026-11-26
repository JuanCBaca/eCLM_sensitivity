
# ============================================================
# Plant Hydraulics Sensitivity Analysis
#
# Script:
#   13_figure_5_main_effects.R
#
# Purpose:
#   Visualize the effects of main parameters on transpiration
#   across the growing season.
# ============================================================

# ============================================================
# Load project settings
# ============================================================

source("scripts/00_project_settings.R")
library(ggh4x)

# ============================================================
# Load and prepare data
# ============================================================

ME_monthly_grid <- readRDS(
  file.path(
    path_derived,
    "main_effect_profiles.rds"
  )
) %>%
  filter(
    Station %in% c("DE-HoH", "DK-Vng", "FR-Pue"),
    Parameter %in% c("kmax", "medlyn", "psi")
  ) %>%
  mutate(
    Station = factor(
      Station,
      levels = c("DK-Vng", "DE-HoH", "FR-Pue")
    ),
    Parameter = factor(
      Parameter,
      levels = c("medlyn", "kmax", "psi")
    ),
    RelativeValue = (GridPoint - 1) / 10 * 100
  )

# ============================================================
# Figure 5
# Mean effects of g1, kmax and p50 on transpiration
# ============================================================

fig5<- ggplot(
  ME_monthly_grid %>%
    filter(
      OutputVariable == "Tr",
      Analysis == "climatology"
    ),
  aes(
    RelativeValue,
    Mean,
    colour = factor(Month),
    fill = factor(Month),
    group = Month
  )
) +
  geom_ribbon(
    aes(
      ymin = Min,
      ymax = Max
    ),
    alpha = 0.12,
    colour = NA
  ) +
  geom_line(
    linewidth = 1
  ) +
  scale_colour_manual(
    values = month_cols,
    name = "Month"
  ) +
  scale_fill_manual(
    values = month_cols,
    guide = "none"
  ) +
  scale_x_continuous(
    breaks = c(0, 50, 100),
    labels = c("Low", "Medium", "High"),
    name = "Parameter range"
  ) +
  labs(
    y = "Tr (mm day-1)",
    colour = "Month"
  ) +
  facet_grid2(
    Station ~ Parameter,
    scales = "free_y",
    independent = "y",
    switch = "y"
  ) +
  theme_bw(base_size = 9) +
  theme(
    strip.background = element_rect(fill = "grey90"),
    strip.text = element_text(
      face = "bold"
    )
  )

pdf("figures/main/pdf/fig5.pdf", width = 16/2.54, height = 10/2.54)
print(fig5)
dev.off()

message("Figure 5 successfully generated.")


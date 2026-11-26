# ============================================================
# Plant Hydraulics Sensitivity Analysis
#
# Script:
#   14_figure_6_drought_vs_nondrought_years.R
#
# Purpose:
#   Compare climate-associated main effect shifts in DBF and  
#   EBF representative stations
# ============================================================

# ============================================================
# Load project settings
# ============================================================

source("scripts/00_project_settings.R")

# ============================================================
# Load and prepare data
# ============================================================

ME_climate <- readRDS(
  file.path(
    path_derived,
    "main_effect_profiles.rds"
  )
) %>%
  filter(
    OutputVariable == "Tr",
    Station %in% c("DE-HoH","FR-Pue"),
    Analysis == "yearly"
    ) %>%
  inner_join(
    climate_years,
    by = c("Station", "Year")
    )  %>%
  mutate(
    RelativeValue = (GridPoint - 1) / 10 * 100
    
  )

# ============================================================
# Figure 6a
# ============================================================

fig6a <- ggplot(
  ME_climate %>%
    filter(
      Station == "DE-HoH",
      Parameter == "kmax",
      Month %in% c(5, 7, 8)
    ),
  aes(
    RelativeValue,
    Mean,
    colour = factor(Month),
    group = interaction(Month, Year),
    linetype = factor(Year)
  )
) +
  geom_line(
    linewidth = 0.8
  ) +
  scale_colour_manual(
    values = month_cols,
    name = "Month"
  ) +
  scale_linetype_manual(
    values = c("solid", "longdash"),
    name = "Year"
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
  theme_bw(base_size = 9) +
  theme(
    legend.position = c(.2,.5)
  )

pdf("figures/main/pdf/fig6a.pdf",width = 9/2.54, height = 8/2.54)
print(fig6a)
dev.off()

# ============================================================
# Figure 6b
# ============================================================

fig6b<- ggplot(
  ME_climate %>%
    filter(
      Station == "FR-Pue",
      Parameter == "medlyn",
      Month %in% c(5, 7, 8)
    ),
  aes(
    RelativeValue,
    Mean,
    colour = factor(Month),
    group = interaction(Month, Year),
    linetype = factor(Year)
  )
) +
  geom_line(
    linewidth = 0.8
  ) +
  scale_colour_manual(
    values = month_cols,
    name = "Month"
  ) +
  scale_linetype_manual(
    values = c("solid", "longdash"),
    name = "Year"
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
  theme_bw(base_size = 9) +
  theme(
    legend.position = c(.2,.5)
  )

pdf("figures/main/pdf/fig6b.pdf",width = 9/2.54, height = 8/2.54)
print(fig6b)
dev.off()

message("Figure 6 successfully generated.")
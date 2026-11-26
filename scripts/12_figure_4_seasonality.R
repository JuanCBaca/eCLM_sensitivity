# ============================================================
# Plant Hydraulics Sensitivity Analysis
#
# Script:
#   12_figure_4_seasonality.R
#
# Purpose:
#   Create seasonal trends in parameter importance
#   across plant functional types.
# ============================================================

# ============================================================
# Load project settings
# ============================================================

source("scripts/00_project_settings.R")

# ============================================================
# Load and prepare data
# ============================================================

parameter_seasonality <- readRDS(
  file.path(
    path_derived,
    "parameter_importance_pftmonthly.rds"
    )
  ) %>%
  mutate(
    OutputVariable = factor(
      OutputVariable, levels = variables_to_plot
    )
  ) %>% 
  
  filter(
    
    Analysis == "climatology",
    
    EffectType == "main",
    
    OutputVariable %in% c("GPP", "WPL", "Tr")
    
  ) 

# ============================================================
# Figure 4
# ============================================================

fig4 <- ggplot(
  parameter_seasonality %>%
    filter(MeanVariance > 5),
  aes(
    Month,
    MeanVariance,
    colour = Effect,
    group = Effect
  )
) +
  geom_errorbar(
    aes(
      ymin = pmax(0, MeanVariance - SDVariance/sqrt(NStations)),
      ymax = MeanVariance + SDVariance/sqrt(NStations)
    ),
    width = 0.15,
    linewidth = 0.4,
    alpha = 0.6
  ) +
  geom_line(
    linewidth = 0.7
  ) +
  geom_point(
    size = 2
  ) +
  facet_grid(OutputVariable~PFT
  ) +
  scale_x_continuous(
    breaks = 4:9,
    labels = c("Apr", "", "Jun", "", "Aug", "")
  )  +
  scale_y_continuous(
    limits = c(0, 100)
  )  +
  scale_color_manual(
    values = parameter_colors
  ) +
  labs(
    x = "Month",
    y = "Variance explained (%)",
    color = "Parameter"
  ) +
  theme_bw() +
  theme(
    strip.text = element_text(
      face = "bold",
      size = 9
    ),
    axis.title.y = element_text(size = 10),
    axis.title.x = element_blank(),
    axis.text = element_text(size = 9),
    legend.position = "top",
    legend.title = element_blank(),
    legend.text = element_text(size = 9),
    panel.spacing = unit(0.5, "lines")
  )

pdf("figures/main/pdf/fig4.pdf", width = 18/2.54, height = 12/2.54)
print(fig4)
dev.off()

message("Figure 4 successfully generated.")

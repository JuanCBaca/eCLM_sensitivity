# ============================================================
# Plant Hydraulics Sensitivity Analysis
#
# Script:
#   20_figure_S3_seasonality.R
#
# Purpose:
#   Create seasonal trends in parameter importance
#   across ICOS stations.
# ============================================================

# ============================================================
# Load project settings
# ============================================================

source("scripts/00_project_settings.R")

# ============================================================
# Load and prepare data
# ============================================================

parameter_importance_monthly <- readRDS(
  file.path(
    path_derived,
    "parameter_importance_monthly.rds"
  )
) %>%
  filter(
    
    EffectType == "main",
    
    OutputVariable %in% variables_to_plot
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
    ),
    OutputVariable = factor(
      OutputVariable, levels = variables_to_plot
    )
  )

# ============================================================
# Figure S3
# ============================================================

figs3 <- ggplot(
  
  parameter_importance_monthly %>%
    filter(
      Variance_percent > 5,
      Month %in% 4:9,
      Analysis == "climatology"     
    ),
  aes(
    Month,
    Variance_percent,
    colour = Effect,
    group = Effect
  )
) +
  
  geom_line(
    linewidth = 0.7
  ) +
  geom_point(
    size = 1.5
  ) +
  facet_grid(
    OutputVariable ~ Station
  ) +
  scale_x_continuous(
    breaks = 4:9,
    labels = c("Apr", "", "Jun", "", "Aug", "")
  )  +
  scale_y_continuous(
    limits = c(0, 100)
  )  +
  labs(
    x = "Month",
    y = "Variance explained (%)",
    color = "Parameter"
  ) +
  scale_color_manual(
    values = parameter_colors
  ) +
  theme_bw() +
  theme(
    strip.text = element_text(
      face = "bold",
      size = 8
    ),
    axis.title.x = element_blank(),
    axis.text.x = element_text(),
    axis.text.y = element_text(
      size = 8, angle = 90, hjust = 0.5
    ),
    legend.position = "top",
    legend.margin = margin(b = -10),
    legend.title = element_blank(),
    legend.text = element_text(size = 8),
    panel.spacing = unit(0.3, "lines")
    
  )

pdf("figures/supplementary/pdf/fig_s3.pdf", width = 28/2.54, height = 16/2.54)
print(figs3)
dev.off()

message("Figure S3 successfully generated.")

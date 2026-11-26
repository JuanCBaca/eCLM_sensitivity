# ============================================================
# Plant Hydraulics Sensitivity Analysis
#
# Script:
#   11_figure_3_parameter_importance_map.R
#
# Purpose:
#   Create maps showing the dominant sensitivity parameter
#   across ICOS stations.
# ============================================================

# ============================================================
# Load project settings
# ============================================================

source("scripts/00_project_settings.R")

library(sf)
library(rnaturalearth)
library(rnaturalearthdata)

# ============================================================
# Load and prepare data
# ============================================================

parameter_importance_station <- readRDS(
  file.path(
    path_derived,
    "parameter_importance_station.rds"
  )
) %>%
  filter(
    Analysis == "climatology",
    OutputVariable %in% variables_to_plot
  ) %>%
  mutate(
    OutputVariable = factor(
      OutputVariable,
      levels = variables_to_plot
    )
  )
parameter_importance_partition <- readRDS(
  file.path(
    path_derived,
    "parameter_importance_partition.rds"
  )
) %>%
  filter(
    OutputVariable %in% variables_to_plot
    ) %>%
  mutate(
    OutputVariable = factor(
      OutputVariable,
      levels = variables_to_plot
    )
  )

# ============================================================
# Dominant parameter at each station
# ============================================================

dominant_parameter <- parameter_importance_station %>%
  
  group_by(
    Station,
    PFT,
    lon,
    lat,
    OutputVariable
  ) %>%
  
  slice_max(
    MeanVariance,
    n = 1,
    with_ties = FALSE
  ) %>%
  
  ungroup()

# ============================================================
# Europe map for station locations
# ============================================================

europe <- ne_countries(
  continent = "Europe",
  returnclass = "sf"
) 

# ============================================================
# Figure 3a: Dominant parameter for ICOS Stations in Europe
# ============================================================

fig3a <- ggplot() +
  geom_sf(
    data = europe,
    fill = "grey95",
    colour = "grey70",
    linewidth = 0.2
  ) +
  geom_point(
    data = dominant_parameter,
    aes(
      x = lon,
      y = lat,
      colour = Effect,
      size = MeanVariance
    )
  ) +
  scale_size(
    range = c(.5, 2.5)
  ) +
  facet_wrap(
    ~OutputVariable, 
    nrow = 2
  ) +
  scale_color_manual(
    values = parameter_colors
      ) +
  coord_sf(
    xlim = c(-11, 32), 
    ylim = c(36, 68.5), 
    expand = FALSE) +
  theme_void(base_size = 9) +
  theme(
    strip.text = element_text(
      size = 8,
      face = "bold"
    ),
    legend.title = element_text(
      size = 8
    )
  )

pdf("figures/main/pdf/fig3a.pdf", width = 11/2.54, height = 8/2.54)
print(fig3a)
dev.off()

# ============================================================
# Figure 3b: Average parameter importance
# main effects + 2-way interactions
# ============================================================

fig3b<- parameter_importance_partition %>% 
  ggplot(
    aes(
      OutputVariable,
      Mean,
      fill = EffectGroup
      )
    ) +
  geom_col(
    width = 0.8
  ) +
  coord_flip() +
  labs(
    x = NULL,
    y = "Variance explained (%)",
    fill = NULL
  ) +
  scale_y_continuous(
    expand = c(0,0),
    limits = c(0,100)
    ) +
  theme_bw(base_size = 9) +
  scale_fill_manual(
    values = c(parameter_colors, "#7F7F7F")
  ) 

pdf("figures/main/pdf/fig3b.pdf", width = 11/2.54, height = 6/2.54)
print(fig3b)
dev.off()    

message("Figure 3 successfully generated.")

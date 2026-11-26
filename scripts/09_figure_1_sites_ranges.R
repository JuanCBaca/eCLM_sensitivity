
# ============================================================
# Plant Hydraulics Sensitivity Analysis
#
# Script:
#   09_figure_1_sites_ranges.R
#
# Purpose:
#   Present the study sites and the ensemble parameter ranges.
# ============================================================

# ============================================================
# Load project settings
# ============================================================

source("scripts/00_project_settings.R")
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)
library(patchwork)

# ============================================================
# Load and prepare data
# ============================================================

parameter_ranges <- ranges %>%
  mutate(
    across(
      where(is.numeric),
      ~ if_else(Parameter == "psi", .x / 100000, .x)
    ),
    Parameter = factor(Parameter, levels = main_effect_levels)
  )

# ============================================================
# Define Europe map for station locations
# ============================================================

europe <- ne_countries(
  continent = "Europe",
  returnclass = "sf"
)

# ============================================================
# Create function for plotting ranges in a loop
# ============================================================

plot_parameter_range <- function(parameter_name,
                                 log_scale = FALSE) {
  
  p <- ggplot(
    parameter_ranges %>%
      filter(Parameter == parameter_name),
    aes(y = PFT)
  ) +
    
    geom_linerange(
      aes(
        xmin = min,
        xmax = max,
        colour = PFT
      ),
      linewidth = 5
    ) +
    
    geom_point(
      aes(x = CLM_default),
      colour = "black",
      size = 2
    ) +
    
    labs(
      x = NULL,
      y = NULL,
      title = parameter_name
    ) +
    
    scale_color_manual(
      values = PFT_colors
    ) +
    
    theme_bw(base_size = 9) +
    
    theme(
      plot.title = element_text(
        hjust = 0.5,
        face = "bold",
        size = 8
      ),
      panel.grid.minor = element_blank(),
      axis.title = element_blank(),
      strip.background = element_blank(),
      strip.text = element_blank(),
      legend.position = "none"
    )
  
  if (log_scale) {
    p <- p + scale_x_log10()
  }
  
  p
}

# ============================================================
# Figure 1a
# ============================================================

fig1a <- ggplot(data = europe) +
  geom_sf(
    fill = "gray90",
    color = "gray50"
  ) +
  
  geom_point(
    data = site_description %>%
      filter(PFT != "MF"),
    aes(
      lon,
      lat,
      color = PFT,
      shape = Code_zone
    ),
    size = 3
  ) +
  
  scale_color_manual(
    values = PFT_colors
  ) +
  
  coord_sf(
    xlim = c(-11, 32),
    ylim = c(36, 68.5),
    expand = FALSE
  ) +
  
  theme_minimal(base_size = 10) +
  theme(
    axis.title = element_blank(),
    legend.title = element_blank(),
    title = element_blank()
  )

pdf("figures/main/pdf/fig1a.pdf", width = 9/2.54, height = 7/2.54)
print(fig1a)
dev.off()

# ============================================================
# Figure 1b
# ============================================================

p_medlyn <- plot_parameter_range("medlyn")

p_psi <- plot_parameter_range("psi")

p_kmax <- plot_parameter_range(
  "kmax",
  log_scale = TRUE
)

p_krmax <- plot_parameter_range(
  "krmax",
  log_scale = TRUE
)

p_beta <- plot_parameter_range("beta")

fig1b <- p_medlyn +
  p_psi +
  p_kmax +
  p_krmax +
  p_beta +
  plot_layout(nrow = 2)

pdf("figures/main/pdf/fig1b.pdf", width = 12/2.54, height = 8/2.54)
print(fig1b)
dev.off()

message("Figure 1 successfully generated.")

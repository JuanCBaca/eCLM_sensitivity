# ============================================================
# Plant Hydraulics Sensitivity Analysis
#
# Script:
#   10_figure_2_ensemble_evaluation.R
#
# Purpose:
#   Present ensemble performance vs. observations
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
# Calculate correlations
# ============================================================

correlations <- ensemble_observations %>%
  group_by(Station, OutputVariable) %>%
  summarise(
    r = if (sum(complete.cases(Mean_obs, Median)) >= 2) {
      cor(
        Mean_obs,
        Median,
        method = "pearson",
        use = "complete.obs"
      )
    } else {
      NA_real_
    },
    .groups = "drop"
  ) 

# ============================================================
# Figure 2
# ============================================================

fig2 <- ensemble_observations %>%
  filter(
    OutputVariable %in% c("ET", "GPP")
  ) %>%
  ggplot() +
  geom_ribbon(
    aes(
      Month,
      ymin = Min_ensemble,
      ymax = Max_ensemble,
      group = 1
    ),
    fill = "grey75",
    colour = NA,
    alpha = 0.7
  ) +
  geom_point(
    aes(
      Month,
      Mean_obs
    ),
    colour = "black",
    size = 1.5
  ) +
  scale_x_continuous(
    breaks = c(3, 6, 9, 12)
  ) +
  facet_grid(
    OutputVariable ~ Station,
    scale = "free",
    switch = "y"
  ) +
  theme_bw(base_size = 10) +
  theme(
    strip.placement = "inside",
    axis.title.y = element_blank()
  )

pdf("figures/main/pdf/fig2.pdf", width = 20/2.54, height = 14/2.54)
print(fig2)
dev.off()

message("Figure 2 successfully generated.")




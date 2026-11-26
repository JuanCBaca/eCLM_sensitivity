# ============================================================
# Plant Hydraulics Sensitivity Analysis
#
# Script:
#   15_figure_7_mechanistic_pathways.R
#
# Purpose:
#   Analyze chain of effects leading to shifts in parameter  
#   sensitivity of canopy transpiration
# ============================================================

# ============================================================
# Load project settings
# ============================================================

source("scripts/00_project_settings.R")
library(patchwork)

# ============================================================
# Load and prepare data
# ============================================================

ME_hydraulics <- readRDS(
  file.path(
    path_derived,
    "main_effect_profiles.rds"
  )
) %>%
  filter(
    Analysis == "climatology",
    OutputVariable %in% c("SOIL", "WPL", "GS", "Tr")) %>%
  mutate(
    Scenario = case_when(
      GridPoint %in% low_grid  ~ "low",
      GridPoint %in% high_grid ~ "high",
      TRUE ~ NA_character_
    ),
    OutputVariable = factor(
      OutputVariable,
      levels = c("SOIL", "WPL", "GS", "Tr")
      )
  ) %>%
  filter(!is.na(Scenario)) %>%
  group_by(
    Scenario,
    Station,
    Parameter,
    Month,
    OutputVariable
  ) %>%
  summarise(
    Mean = mean(Mean),
    Min  = mean(Min),
    Max  = mean(Max),
    .groups = "drop"
  )

# DE-HoH
de_hoh <- ME_hydraulics %>%
  filter(
    Station == "DE-HoH",
    Parameter == "kmax"
  )

# FR-Pue
fr_pue <- ME_hydraulics %>%
  filter(
    Station == "FR-Pue",
    Parameter == "medlyn"
  )

# ============================================================
# Create function for plotting panel by panel and create panels 
# ============================================================

make_panel <- function(data, output) {
  ggplot(
    data %>% filter(OutputVariable == output),
    aes(
      x = Month,
      y = Mean,
      colour = Scenario,
      fill = Scenario,
      group = Scenario
      )
    )  +
    scale_color_manual(
      values = c(
        "low" = "#67a9cf",
        "high" = "#ef8a62"
        )
      ) +
    scale_fill_manual(
      values = c(
        "low" = "#67a9cf",
        "high" = "#ef8a62"
        )
      ) +
    geom_line(linewidth = 0.5) +
    geom_point(size = 1.5) +
    scale_x_continuous(breaks = 4:9) +
    theme_bw(base_size = 8) +
    theme(
      legend.position = "none",
      panel.grid.minor = element_blank(),
      axis.text.y = element_text(
        angle = 90,
        hjust = 0.5)
      ) +
    labs(
      x = NULL,
      y = NULL
    )
  }

de_soil <- make_panel(de_hoh %>%
                        mutate(Mean = Mean/10), "SOIL")
de_wpl  <- make_panel(de_hoh %>%
                        mutate(Mean = Mean/1e5), "WPL")
de_gs   <- make_panel(de_hoh %>%
                        mutate(Mean = Mean/1e6), "GS")
de_tr   <- make_panel(de_hoh, "Tr")

fr_soil <- make_panel(fr_pue %>%
                        mutate(Mean = Mean/10), "SOIL")
fr_wpl  <- make_panel(fr_pue %>%
                        mutate(Mean = Mean/1e5), "WPL")
fr_gs   <- make_panel(fr_pue %>%
                        mutate(Mean = Mean/1e6), "GS")
fr_tr   <- make_panel(fr_pue, "Tr")

# ============================================================
# Figure 7
# ============================================================

fig7 <- (de_soil | fr_soil) /
  (de_wpl  | fr_wpl) /
  (de_gs   | fr_gs) /
  (de_tr   | fr_tr) +
  
  plot_layout(
    heights = c(1, 1, 1, 1.4)
  )

pdf("figures/main/pdf/fig7.pdf", width = 11/2.54, height = 14/2.54)
print(fig7)
dev.off()

message("Figure 7 successfully generated.")

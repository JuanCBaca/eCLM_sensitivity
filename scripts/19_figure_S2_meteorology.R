# ============================================================
# Plant Hydraulics Sensitivity Analysis
#
# Script:
#   19_figure_S2_meteorology.R
#
# Purpose:
#   Characterize meteorological conditions during selected
#   drought and non-drought years at representative stations.
# ============================================================

# ============================================================
# Load project settings
# ============================================================

source("scripts/00_project_settings.R")

# ============================================================
# Load and prepare data
# ============================================================

files <- list.files(
  "data/raw/meteorology/",
  pattern = "FLX_.*_FULLSET_MM_.*\\.csv$",
  full.names = TRUE
)

meteo_monthly <- files %>%
  map_dfr(function(file) {
    
    station <- str_extract(
      basename(file),
      "(?<=FLX_)[A-Za-z]{2}-[A-Za-z0-9]+"
    )
    
    read_csv(file, show_col_types = FALSE) %>%
      
      select(
        TIMESTAMP,
        P_F,
        TA_F,
        VPD_F
      ) %>%
      
      mutate(
        station = station,
        year = as.integer(substr(TIMESTAMP, 1, 4)),
        month = as.integer(substr(TIMESTAMP, 5, 6)),
        VPD_F = VPD_F / 10
      ) %>%
      
      filter(
        between(year, 2010, 2018)
      ) %>%
      
      pivot_longer(
        cols = c(P_F, TA_F, VPD_F),
        names_to = "variable",
        values_to = "value"
      ) %>%
      
      select(
        station,
        year,
        month,
        variable,
        value
      )
  })

meteo_year <- meteo_monthly %>%
  filter(
    year > 2013,
    month %in% 4:9,
    station %in% c("DE-HoH", "FR-Pue")
  ) %>%
  summarise(
    P = sum(value[variable == "P_F"], na.rm = TRUE),
    VPD = mean(value[variable == "VPD_F"], na.rm = TRUE),
    TA = mean(value[variable == "TA_F"], na.rm = TRUE),
    .by = c(station, year)
  )
meteo_year_z <- meteo_year %>%
  group_by(station) %>%
  mutate(
    P_z = as.numeric(scale(P)),
    VPD_z = as.numeric(scale(VPD)),
    TA_z = as.numeric(scale(TA))
  ) %>%
  ungroup()

# ============================================================
# Manual selection of dry and non-dry years
# ============================================================

#DE-HoH station
meteo_monthly %>%
  filter(
    station == "DE-HoH",
    month %in% 4:9,
    variable %in% c("P_F", "VPD_F", "TA_F")
  ) %>%
  ggplot(aes(x = month, y = value, group = year)) +
  geom_line(aes(color = factor(year))) +
  facet_wrap(~variable, scales = "free_y", nrow = 1) +
  scale_x_continuous(breaks = 4:9) +
  theme_bw() +
  labs(
    x = "Month",
    y = NULL
  )
#2018 = drought, 2015 = non-drought

#FR-Pue
meteo_monthly %>%
  filter(
    station == "FR-Pue",
    month %in% 4:9,
    year >= 2014,
    variable %in% c("P_F", "VPD_F", "TA_F")
  ) %>%
  ggplot(aes(x = month, y = value, group = year)) +
  geom_line(aes(color = factor(year))) +
  facet_wrap(~variable, scales = "free_y", nrow = 1) +
  scale_x_continuous(breaks = 4:9) +
  theme_bw() +
  labs(
    x = "Month",
    y = NULL
  )
#2017 = drought, 2014 = non-drought

# ============================================================
# Figure S2: drought vs non-drought years in selected stations
# ============================================================

figs2 <- meteo_year_z %>%
  pivot_longer(
    cols = c(P_z, VPD_z, TA_z),
    names_to = "variable",
    values_to = "z"
  ) %>%
  mutate(
    variable = recode(
      variable,
      P_z = "Precipitation",
      VPD_z = "VPD",
      TA_z = "Temperature"
    ),
    year_type = case_when(
      station == "DE-HoH" & year == 2018 ~ "Drought",
      station == "DE-HoH" & year == 2015 ~ "Non-drought",
      station == "FR-Pue" & year == 2017 ~ "Drought",
      station == "FR-Pue" & year == 2014 ~ "Non-drought",
      TRUE ~ "Other"
    )
  ) %>%
  ggplot(aes(year, z, color = year_type, size = year_type)) +
  geom_hline(yintercept = 0, linetype = 2) +
  geom_point() +
  facet_grid(variable ~ station, scales = "free_x") +
  scale_color_manual(
    values = c(
      "Drought" = "#D55E00",
      "Non-drought" = "#0072B2",
      "Other" = "grey40"
    )
  ) +
  scale_size_manual(
    values = c(
      "Drought" = 3,
      "Non-drought" = 3,
      "Other" = 2
    )
  ) +
  theme_bw(base_size = 11) +
  theme(
    strip.text = element_text(face = "bold"),
    legend.title = element_text(size = 10)) +
  labs(
    x = NULL,
    y = "Standardized value",
    color = "Classification",
    size = NULL
  ) +
  guides(size = "none")

pdf("figures/supplementary/pdf/fig_s2.pdf", width = 18/2.54, height = 14/2.54)
print(figs2)
dev.off()

message("Figure S2 successfully generated.")
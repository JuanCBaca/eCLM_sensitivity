# ============================================================
# Plant Hydraulics Sensitivity Analysis
#
# Script:
#   20_statistical_analysis.R
#
# Purpose:
#   Perform the statistical analysis for comparison of 
#   sensitivity among output variables, stations, months
#   and climatology (dry vs. normal years).
# ============================================================

# ============================================================
# Load project settings
# ============================================================

source("scripts/00_project_settings.R")
library(vegan)

# ============================================================
# Load and prepare data
# ============================================================

profiles <- readRDS(
  file.path(
    path_derived,
    "parameter_importance_station.rds"
  )
) %>% 
  filter(
    Analysis == "climatology",
    OutputVariable %in% variables_to_plot
  ) %>%
  rename(Parameter = Effect) %>%
  select(
    Station,
    OutputVariable,
    Parameter,
    MeanVariance
  ) %>%
  pivot_wider(
    id_cols = c(Station, OutputVariable),
    names_from = Parameter,
    values_from = MeanVariance
  )

profiles_month <- readRDS(
  file.path(
    path_derived,
    "parameter_importance_monthly.rds"
  )
) %>% 
  filter(
    Analysis == "climatology",
    EffectType == "main",
    OutputVariable %in% variables_to_plot
  ) %>%
  rename(Parameter = Effect) %>%
  select(
    Station,
    OutputVariable,
    Month,
    Parameter,
    Variance_percent
  ) %>%
  left_join(
    site_description %>%
      select(
        Site_code, PFT
      ),
    by = join_by(Station == Site_code)
  ) %>%
  select(
    Station, PFT, Month, OutputVariable, Parameter, Variance_percent
  ) %>%
  pivot_wider(
    names_from = Parameter,
    values_from = Variance_percent
  ) %>%
  mutate(Month = factor(Month))

# ============================================================
# Statistics Section 3.2
# ============================================================

profile_matrix <- profiles %>%
  select(-Station, -OutputVariable)

profile_dist <- dist(profile_matrix, method = "euclidean")

adonis_model <- adonis2(
  profile_dist ~ OutputVariable + Station,
  data = profiles,
  permutations = 9999,
  by = "terms"
)

disp_output <- betadisper(
  profile_dist,
  profiles$OutputVariable
)
anova(disp_output)

disp_station <- betadisper(
  profile_dist,
  profiles$Station
)
anova(disp_station)

# ============================================================
# Statistics Section 3.3
# ============================================================

profiles_split <- profiles_month %>%
  group_split(OutputVariable)

names(profiles_split) <- unique(profiles_month$OutputVariable)

dist_profiles <- map(
  profiles_split,
  ~ dist(
    .x %>%
      select(medlyn, psi, kmax, krmax, beta)
  )
)

permanova_profiles <- map2(
  dist_profiles,
  profiles_split,
  ~ adonis2(
    .x ~ Month + Month:PFT,
    data = .y,
    permutations = 9999,
    by = "terms",
    strata = .y$Station
  )
)
names(permanova_profiles) <- names(profiles_split)

disp_month <- map2(
  dist_profiles,
  profiles_split,
  ~ {
    bd <- betadisper(.x, .y$Month)
    anova(bd)
  }
)
names(disp_month) <- names(profiles_split)

disp_month

disp_pft <- map2(
  dist_profiles,
  profiles_split,
  ~ {
    bd <- betadisper(.x, .y$PFT)
    anova(bd)
  }
)
names(disp_pft) <- names(profiles_split)
disp_pft

# ============================================================
# Export PERMANOVA results: Table 3 and S2
# ============================================================

adonis_table <- as.data.frame(adonis_model) %>%
  rownames_to_column("Term") %>%
  rename(
    df = Df,
    R2 = R2,
    F_value = F,
    P_value = `Pr(>F)`
  ) %>%
  select(
    Term,
    df,
    R2,
    F_value,
    P_value
  ) %>%
  mutate(
    across(
      c(R2, F_value),
      ~ round(.x, 3)
    ),
    P_value = ifelse(
      is.na(P_value), NA_character_,
      ifelse(P_value < 0.001, "<0.001",
             sprintf("%.3f", P_value))
    ),
    F_value = ifelse(is.na(F_value), "-", as.character(F_value))
  )

permanova_table <- imap_dfr(
  permanova_profiles,
  ~ as.data.frame(.x) %>%
    rownames_to_column("Term") %>%
    filter(Term %in% c("Month", "Month:PFT")) %>%
    transmute(
      OutputVariable = .y,
      Term,
      R2,
      P_value = `Pr(>F)`
    )
) %>%
  mutate(
    R2 = round(R2, 2),
    P_value = case_when(
      is.na(P_value) ~ NA_character_,
      P_value < 0.001 ~ "<0.001",
      TRUE ~ sprintf("%.3f", P_value)
    )
  ) %>%
  pivot_wider(
    names_from = Term,
    values_from = c(R2, P_value),
    names_glue = "{.value}_{Term}"
  ) %>%
  select(
    all_of(c(
      "OutputVariable",
      "R2_Month",
      "R2_Month:PFT",
      "P_value_Month",
      "P_value_Month:PFT"
    ))
  ) %>%
  mutate(
    OutputVariable = factor(
      OutputVariable,
      levels = c("WPR", "WPL", "GS", "Tr", "ET", "GPP")
    )
  ) %>%
  arrange(OutputVariable) %>%
  mutate(
    OutputVariable = as.character(OutputVariable)
  )

write_csv(
  adonis_table,
  "tables/main/table3.csv"
)

write_csv(
  permanova_table,
  "tables/supplementary/table_s2.csv"
)

message("Statistical analyses and Tables 3 and S2 successfully completed.")

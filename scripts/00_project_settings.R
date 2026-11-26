# ============================================================
# Plant Hydraulics Sensitivity Analysis
#
# Script: 00_project_settings.R
#
# Purpose:
#   Load packages, define project paths, metadata, parameter
#   names and other settings shared by all scripts.
# ============================================================

# ============================================================
# Packages
# ============================================================

library(tidyverse)
library(pdftools)
library(readxl)
library(lubridate)
library(here)

# ============================================================
# Project paths
# ============================================================

project_dir <- here()

path_raw        <- file.path(project_dir, "data", "raw")
path_processed  <- file.path(project_dir, "data", "processed")
path_derived    <- file.path(project_dir, "data", "derived")

# GEM-SA
path_gemsa              <- file.path(path_raw, "gemsa")

path_climatology_pdf    <- file.path(path_gemsa, "climatology", "summary_output")
path_climatology_ME     <- file.path(path_gemsa, "climatology", "ME")

path_yearly_pdf         <- file.path(path_gemsa, "yearly", "summary_output")
path_yearly_ME          <- file.path(path_gemsa, "yearly", "ME")

# Other data
path_metadata      <- file.path(path_raw, "metadata")
path_observations  <- file.path(path_raw, "observations")
path_ensemble      <- file.path(path_raw, "ensemble")
path_clm_data 	   <- "C:/Data/VBSA_raw_data"

# ============================================================
# Metadata
# ============================================================

site_description <- read_excel(
  file.path(path_metadata, "site_description.xlsx")
)

ranges <- read.csv(
  file.path(path_metadata, "ranges_sensitivity_analysis.csv")
)

# ============================================================
# Parameter names
# ============================================================

effect_names <- c(
  "X1"    = "medlyn",
  "X2"    = "psi",
  "X3"    = "krmax",
  "X4"    = "kmax",
  "X5"    = "beta"
)

main_effect_levels <- c(
  "medlyn",
  "psi",
  "kmax",
  "krmax",
  "beta"
)

effect_levels <- c(
  "medlyn",
  "psi",
  "kmax",
  "krmax",
  "beta",
  "medlyn.psi",
  "medlyn.kmax",
  "medlyn.krmax",
  "medlyn.beta",
  "psi.kmax",
  "psi.krmax",
  "psi.beta",
  "kmax.beta",
  "krmax.kmax",
  "krmax.beta"
)

PFT_levels <- c(
  "CRO", 
  "DBF", 
  "EBF", 
  "ENF-T", 
  "ENF-B"
)

# ============================================================
# Seasons
# ============================================================

season_levels <- c(
  "spring",
  "summer",
  "autumn",
  "winter"
)

month_levels <- 1:12

month_cols <- c(
  "4" = "#2C7BB6",
  "5" = "#8CCBE6",
  "6" = "#FDAE61",
  "7" = "#E6550D",
  "8" = "#B2182B",
  "9" = "#fdd0a2"
)

# ============================================================
# Dry vs normal years
# ============================================================

climate_years <- tibble(
  Station = c("DE-HoH", "DE-HoH",
              "DE-Hai", "DE-Hai",
              "DE-Obe", "DE-Obe",
              "FR-Pue", "FR-Pue",
              "ES-Cnd", "ES-Cnd"
              ),
  Year = c(2015, 2018,
           2014, 2018,
           2014, 2018,
           2014, 2017,
           2018, 2017),
  Climate = c("Normal", "Dry",
              "Normal", "Dry",
              "Normal", "Dry",
              "Normal", "Dry",
              "Normal", "Dry")
)

# ============================================================
# Ensemble output variable names
# ============================================================

output_names <- c(
  "GSSUNLN"  = "GS",
  "KROOTsum" = "KROOT",
  "QVEGT"    = "Tr",
  "SOILPSIl1"= "SOIL",
  "VEGWProot"= "WPR",
  "VEGWPsun" = "WPL"
)

# ============================================================
# Parameter space scenarios
# ============================================================

low_grid  <- c(1)
high_grid <- c(11)

# ============================================================
# Representative stations per PFT
# ============================================================

selected_stations <- c(
  "DK-Vng",
  "DE-HoH",
  "FR-Pue",
  "DE-Obe",
  "FI-Hyy"
)
# ============================================================
# Variables to include
# ============================================================

variables_to_plot <- c(
  "WPR",
  "WPL",
  "GS",
  "Tr",
  "ET",
  "GPP"
)

# ============================================================
# Color scale for PFTs
# ============================================================

PFT_colors <- c(
  "CRO"   = "#E69F00",
  "DBF"   = "#009E73",
  "EBF"   = "#D55E00",
  "ENF-B" = "#0072B2",
  "ENF-T" = "#56B4E9"
)

# ============================================================
# Color scale for main effect
# ============================================================

parameter_colors <- c(
  "medlyn" = "#D55E00",
  "psi"    = "#E69F00",
  "kmax"   = "#009E73",
  "krmax"  = "#0072B2",
  "beta"   = "#CC79A7"
)

# ============================================================
# Create project directories
# ============================================================

output_directories <- c(
  path_processed,
  path_derived,
  file.path(project_dir, "figures", "main", "pdf"),
  file.path(project_dir, "figures", "supplementary", "pdf"),
  file.path(project_dir, "tables", "main"),
  file.path(project_dir, "tables", "supplementary")
)

walk(
  output_directories,
  dir.create,
  recursive = TRUE,
  showWarnings = FALSE
)


script_files <- list.files(
  "scripts",
  pattern = "\\.R$",
  full.names = TRUE
)

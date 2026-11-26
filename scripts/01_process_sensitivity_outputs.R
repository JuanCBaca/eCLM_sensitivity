# ============================================================
# Plant Hydraulics Sensitivity Analysis
#
# Script:
#   01_process_sensitivity_outputs.R
#
# Purpose:
#   Read all GEM-SA Sobol output PDFs, combine climatology and
#   yearly analyses into one tidy dataset and save it for all
#   subsequent analyses.
# ============================================================

# ============================================================
# Load project settings
# ============================================================

source("scripts/00_project_settings.R")
source("scripts/helper_functions.R")

# ============================================================
# Function to read one Sobol PDF
# ============================================================

read_sobol_pdf <- function(pdf_file, analysis = "climatology") {
  
  txt <- pdf_text(pdf_file) %>%
    paste(collapse = "\n")
  
  metadata <- extract_filename_metadata(
    pdf_file,
    yearly = analysis == "yearly"
  )
  
  section <- str_match(
    txt,
    "(?s)OUTPUT VARIANCE PERCENTAGES(.*?)Total\\s*="
  )[,2]
  
  df <- str_split(section, "\n")[[1]] %>%
    str_trim() %>%
    .[. != ""] %>%
    .[-1] %>%
    str_split_fixed("\\s+", 3) %>%
    as_tibble(.name_repair = "minimal") %>%
    setNames(
      c(
        "Effect",
        "Variance_percent",
        "TotalEffect_percent"
      )
    ) %>%
    mutate(
      
      Variance_percent = as.numeric(Variance_percent),
      
      TotalEffect_percent = as.numeric(
        TotalEffect_percent
      ),
      
      EffectType = if_else(
        str_detect(Effect, "\\."),
        "interaction",
        "main"
      ),
      
      Station = metadata$Station,
      
      Year = metadata$Year,
      
      OutputVariable = metadata$OutputVariable,
      
      Month = metadata$Month,
      
      Analysis = analysis
      
    )
  
  return(df)
  
}

# ============================================================
# Read climatology PDFs
# ============================================================

pdf_files <- list.files(
  path_climatology_pdf,
  pattern = "\\.pdf$",
  full.names = TRUE
)

sobol_climatology <- map_dfr(
  pdf_files,
  read_sobol_pdf,
  analysis = "climatology"
)

# ============================================================
# Read yearly PDFs
# ============================================================

pdf_files <- list.files(
  path_yearly_pdf,
  pattern = "\\.pdf$",
  full.names = TRUE
)

sobol_yearly <- map_dfr(
  pdf_files,
  read_sobol_pdf,
  analysis = "yearly"
)

# ============================================================
# Combine datasets
# ============================================================

sensitivity_data <- bind_rows(
  sobol_climatology,
  sobol_yearly
)

# ============================================================
# Add metadata
# ============================================================

sensitivity_data <- add_metadata(
  sensitivity_data
)

# ============================================================
# Save processed dataset
# ============================================================

saveRDS(
  sensitivity_data,
  file.path(
    path_processed,
    "sensitivity_data.rds"
  )
)

message("Sensitivity dataset successfully created.")


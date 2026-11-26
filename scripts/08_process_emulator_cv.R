# ============================================================
# Plant Hydraulics Sensitivity Analysis
#
# Script:
#   08_process_emulator_cv.R
#
# Purpose:
#   Read GEM-SA emulator cross-validation results from all
#   climatology PDFs and combine them into one tidy dataset.
# ============================================================


# ============================================================
# Load project settings
# ============================================================

source("scripts/00_project_settings.R")
source("scripts/helper_functions.R")

# ============================================================
# Function to read one emulator CV PDF
# ============================================================

read_cv_pdf <- function(pdf_file) {
  
  txt <- pdf_text(pdf_file) %>%
    paste(collapse = "\n")
  
  metadata <- extract_filename_metadata(
    pdf_file,
    yearly = FALSE
  )
  
  # ----------------------------------------------------------
  # Extract emulator accuracy section
  # ----------------------------------------------------------
  
  section <- str_match(
    txt,
    "(?s)EMULATOR ACCURACY(.*?)UNCERTAINTY ANALYSIS RESULTS"
  )[, 2]
  
  # ----------------------------------------------------------
  # Extract CV metrics
  # ----------------------------------------------------------
  
  CV_RMSE <- str_match(
    section,
    "Cross-validation root mean squared error\\s*=\\s*([0-9.eE+-]+)"
  )[, 2]
  
  CV_relative_RMSE <- str_match(
    section,
    "Cross-validation root mean squared relative error\\s*=\\s*([0-9.eE+-]+)"
  )[, 2]
  
  CV_standardized_RMSE <- str_match(
    section,
    "Cross-validation root mean squared standardised error\\s*=\\s*([0-9.eE+-]+)"
  )[, 2]
  
  CV_largest_standardized_error <- str_match(
    section,
    "Largest cross-validation standardised error\\s*=\\s*([0-9.eE+-]+)"
  )[, 2]
  
  
  # ----------------------------------------------------------
  # Create tidy output
  # ----------------------------------------------------------
  
  tibble(
    
    Station = metadata$Station,
    
    OutputVariable = metadata$OutputVariable,
    
    Month = metadata$Month,
    
    CV_RMSE = as.numeric(CV_RMSE),
    
    CV_relative_RMSE = as.numeric(
      CV_relative_RMSE
    ),
    
    CV_standardized_RMSE = as.numeric(
      CV_standardized_RMSE
    ),
    
    CV_largest_standardized_error = as.numeric(
      CV_largest_standardized_error
    )
    
  )
}


# ============================================================
# Read climatology PDFs
# ============================================================

pdf_files <- list.files(
  path_climatology_pdf,
  pattern = "\\.pdf$",
  full.names = TRUE
)

emulator_cv <- map_dfr(
  pdf_files,
  read_cv_pdf
)

# ============================================================
# Add site metadata
# ============================================================

emulator_cv <- emulator_cv %>%
  mutate(
    Station = ifelse(Station == "CZ-BK", "CZ-BK1", Station)
    ) %>%
  join_site_metadata()

# ============================================================
# Save processed dataset
# ============================================================

saveRDS(
  emulator_cv,
  file.path(
    path_derived,
    "emulator_cv.rds"
  )
)

message("Emulator cross-validation dataset successfully created.")

# ============================================================
# Plant Hydraulics Sensitivity Analysis
#
# Script:
#   04_process_ensemble.R
#
# Purpose:
#   Read ensemble output files from all stations, convert them
#   to a tidy dataset and save it for subsequent analyses.
# ============================================================

# ============================================================
# Load project settings
# ============================================================

source("scripts/00_project_settings.R")
source("scripts/helper_functions.R")

# ============================================================
# Locate output files
# ============================================================

ensemble_files <- list.files(
  path = path_ensemble,
  pattern = "\\.txt$",
  recursive = TRUE,
  full.names = TRUE
) %>%
  keep(str_detect(., "outputs"))

if (length(ensemble_files) == 0) {
  stop("No ensemble output files found in: ", path_ensemble)
}

# ============================================================
# Read one ensemble file
# ============================================================

read_ensemble_file <- function(file){
  
  metadata <- extract_ensemble_metadata(file)
  
  values <- readr::read_table(
    file,
    col_names = "Value",
    show_col_types = FALSE
  )
  
  if (nrow(values) == 0) {
    stop("Empty ensemble file: ", basename(file))
  }
  
  tibble(
    
    Station = metadata$Station,
    
    Month = metadata$Month,
    
    OutputVariable = str_replace_all(
      metadata$OutputVariable,
      output_names
    ),
    
    EnsembleMember = seq_len(nrow(values)),
    
    Value = values$Value
    
  )
  
}

# ============================================================
# Read all files
# ============================================================

ensemble_data <- map_dfr(
  ensemble_files,
  read_ensemble_file
)

# ============================================================
# Save processed dataset
# ============================================================

saveRDS(
  ensemble_data,
  file.path(
    path_processed,
    "ensemble_data.rds"
  )
)

message("Ensemble dataset successfully created.")

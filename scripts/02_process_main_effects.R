# ============================================================
# Plant Hydraulics Sensitivity Analysis
#
# Script:
#   02_process_main_effects.R
#
# Purpose:
#   Read all GEM-SA main effect (.out) files, combine
#   climatology and yearly analyses into one tidy dataset.
# ============================================================

# ============================================================
# Load project settings
# ============================================================

source("scripts/00_project_settings.R")
source("scripts/helper_functions.R")

# ============================================================
# Settings
# ============================================================

n_inputs <- length(effect_names)

# ============================================================
# Read one ME file
# ============================================================

read_ME_file <- function(file,
                         analysis = "climatology"){
  
  metadata <- extract_filename_metadata(
    file,
    yearly = analysis == "yearly",
    file_type = "ME"
  )
  
  df <- read.table(
    file,
    header = FALSE,
    stringsAsFactors = FALSE
  )
  
  n_realizations <- nrow(df) / n_inputs
  
  if(n_realizations != floor(n_realizations)){
    
    stop(
      paste(
        "Number of rows not divisible by",
        n_inputs,
        ":",
        basename(file)
      )
    )
    
  }
  
  df <- df %>%
    mutate(
      Input = rep(
        paste0("X",1:n_inputs),
        each = n_realizations
      )
    )
  
  df_long <- df %>%
    pivot_longer(
      cols = starts_with("V"),
      names_to = "GridPoint",
      values_to = "Value"
    ) %>%
    mutate(
      
      GridPoint = as.integer(
        str_remove(GridPoint,"V")
      ),
      
      Input = str_replace_all(
        Input,
        effect_names
      ),
      
      Input = factor(
        Input,
        levels = main_effect_levels
      ),
      
      Station = metadata$Station,
      
      Year = metadata$Year,
      
      OutputVariable = metadata$OutputVariable,
      
      Month = metadata$Month,
      
      Analysis = analysis
      
    )
  
  return(df_long)
  
}

# ============================================================
# Read climatology ME
# ============================================================

climatology_ME_files <- list.files(
  path_climatology_ME,
  pattern = "^ME_.*\\.out$",
  full.names = TRUE
)

ME_climatology <- map_dfr(
  climatology_ME_files,
  read_ME_file,
  analysis = "climatology"
)

# ============================================================
# Read yearly ME
# ============================================================

yearly_ME_files <- list.files(
  path_yearly_ME,
  pattern = "^ME_.*\\.out$",
  full.names = TRUE
)

ME_yearly <- map_dfr(
  yearly_ME_files,
  read_ME_file,
  analysis = "yearly"
)

# ============================================================
# Combine
# ============================================================

main_effect_data <- bind_rows(
  ME_climatology,
  ME_yearly
)

# ============================================================
# Add metadata
# ============================================================

main_effect_data <- add_metadata(
  main_effect_data)

# ============================================================
# Save
# ============================================================

saveRDS(
  main_effect_data,
  file.path(
    path_processed,
    "main_effect_data.rds"
  )
)

message("Main effect dataset successfully created.")
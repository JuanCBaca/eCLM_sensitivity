# ============================================================
# Plant Hydraulics Sensitivity Analysis
#
# Script:
#   helper_functions.R
#
# Purpose:
#   Define common functions for extracting metadata from
#   filenames, processing ensemble data and adding site-specific
#   and other metadata to analysis datasets.
# ============================================================

# ------------------------------------------------------------
# Extract metadata from filename
# ------------------------------------------------------------

extract_filename_metadata <- function(filename,
                                      yearly = FALSE,
                                      file_type = c("pdf","ME","JE")) {
  
  file_type <- match.arg(file_type)
  
  parts <- strsplit(basename(filename), "_|\\.")[[1]]
  
  if(file_type == "pdf"){
    
    if(yearly){
      
      tibble(
        Station = parts[1],
        Year = as.integer(parts[2]),
        OutputVariable = parts[3],
        Month = as.integer(parts[4])
      )
      
    } else {
      
      tibble(
        Station = parts[1],
        Year = NA_integer_,
        OutputVariable = parts[2],
        Month = as.integer(parts[3])
      )
      
    }
    
  } else {
    
    if(yearly){
      
      tibble(
        Station = parts[2],
        Year = as.integer(parts[3]),
        OutputVariable = parts[4],
        Month = as.integer(parts[5])
      )
      
    } else {
      
      tibble(
        Station = parts[2],
        Year = NA_integer_,
        OutputVariable = parts[3],
        Month = as.integer(parts[4])
      )
      
    }
    
  }
  
}

# ------------------------------------------------------------
# Extract metadata from ensemble filename
# ------------------------------------------------------------

extract_ensemble_metadata <- function(file){
  
  parts <- strsplit(
    tools::file_path_sans_ext(basename(file)),
    "_"
  )[[1]]
  
  tibble(
    
    Station = basename(dirname(dirname(file))),
    
    Month = match(parts[1], month.abb),
    
    OutputVariable = paste(parts[-1], collapse = "")
    
  )
  
}

# ------------------------------------------------------------
# Add common metadata
# ------------------------------------------------------------

add_metadata <- function(df){
  
  df <- df %>%
    mutate(
      Station = ifelse(Station == "CZ-BK", "CZ-BK1", Station)
    ) %>%
    mutate(
      
      season = case_when(
        Month == 12 | Month < 3  ~ "winter",
        Month >= 3 & Month <= 5  ~ "spring",
        Month >= 6 & Month <= 8  ~ "summer",
        TRUE                     ~ "autumn"
      ),
      
      season = factor(
        season,
        levels = season_levels
      ),
      
      Analysis = factor(
        Analysis,
        levels = c("climatology", "yearly")
      )
      
    )
  
  if("Effect" %in% names(df)){
    
    df <- df %>%
      mutate(
        Effect = str_replace_all(
          Effect,
          effect_names
        ),
        Effect = factor(
          Effect,
          levels = effect_levels
        )
      )
    
  }
  
  if("Input" %in% names(df)){
    
    df <- df %>%
      mutate(
        Input = factor(
          Input,
          levels = main_effect_levels
        )
      )
    
  }
  
  return(df)
  
}

# ------------------------------------------------------------
# Add site-specific metadata
# ------------------------------------------------------------

join_site_metadata <- function(df){
  
  df %>%
    left_join(
      site_description,
      by = join_by(Station == Site_code)
    )
  
}

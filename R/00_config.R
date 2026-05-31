# 00_config.R
# Project-level settings. Edit here, not inside downstream scripts.

# Run all scripts from the repository root, e.g.:
#   source("run_all.R")

REQUIRED_PACKAGES <- c(
  "readr", "dplyr", "tidyr", "stringr", "janitor", "readxl", "purrr", "tibble"
)

# Years to include in final outputs.
TARGET_YEARS <- 2010:2024

# Main population total to split into age-sex cells.
# This column is in data/raw/population/population_madagascar.csv.
POPULATION_TOTAL_COL <- "worldpop100m_biascorr_change"

# Your uploaded population file currently runs through 2024.
# The pipeline is configured to stop at 2024, so no extrapolation is needed.
EXTEND_POPULATION_TO_TARGET_END <- FALSE
EXTRAPOLATION_BASE_YEARS <- 2015:2024

# WPP source preference:
# - The old /wpp/Download/Files URLs now 404 for these files.
# - The script uses the current official WPP assets URLs for Excel files.
# - CSV is intentionally disabled here because the current public path is unstable;
#   the Excel assets are the reproducible source used by this pipeline.
WPP_SINGLE_AGE_CSV_URL <- NA_character_
WPP_SINGLE_AGE_MALE_XLSX_URL <- "https://population.un.org/wpp/assets/Excel%20Files/1_Indicator%20%28Standard%29/EXCEL_FILES/2_Population/WPP2024_POP_F01_2_POPULATION_SINGLE_AGE_MALE.xlsx"
WPP_SINGLE_AGE_FEMALE_XLSX_URL <- "https://population.un.org/wpp/assets/Excel%20Files/1_Indicator%20%28Standard%29/EXCEL_FILES/2_Population/WPP2024_POP_F01_3_POPULATION_SINGLE_AGE_FEMALE.xlsx"

# Location label used by WPP.
WPP_LOCATION <- "Madagascar"

# Age bands used in the final output. These are mutually exclusive and match
# what can be derived from the RGPH-3 functional age tables.
FINAL_AGE_BANDS <- c(
  "0", "1-2", "3", "4", "5", "6-8", "9", "10-13", "14",
  "15-17", "18", "19", "20-24", "25-48", "49", "50-59", "60+"
)

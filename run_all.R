# run_all.R
# Execute from the repository root:
#   source("run_all.R")

source("R/00_config.R")
source("R/00_packages.R")
source("R/01_clean_rgph3.R")
source("R/02_download_clean_wpp.R")
source("R/03_clean_population_totals.R")
source("R/04_build_crosswalk_template.R")
source("R/05_downscale_age_sex.R")
source("R/06_quality_checks.R")
source("R/07_export_outputs.R")
source("R/08_export_health_age_groups.R")



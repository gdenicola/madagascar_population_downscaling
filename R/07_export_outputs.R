# 07_export_outputs.R
# Lightweight export/manifest script. Main outputs are already written as CSVs.

source("R/00_packages.R")

outputs <- list.files("data/output", full.names = FALSE)
manifest <- tibble::tibble(
  file = outputs,
  path = file.path("data/output", outputs),
  size_bytes = file.info(file.path("data/output", outputs))$size
) |>
  dplyr::arrange(file)

readr::write_csv(manifest, "data/output/output_manifest.csv")
message("Output manifest written: data/output/output_manifest.csv")

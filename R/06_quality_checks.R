# 06_quality_checks.R
# Produce QA tables proving the outputs reconcile.

source("R/00_packages.R")

pop <- readr::read_csv("data/intermediate/target_population_by_fs_uid_year.csv", show_col_types = FALSE)
age_sex <- readr::read_csv("data/output/fs_uid_year_age_sex_population.csv", show_col_types = FALSE)
sex_only <- readr::read_csv("data/output/fs_uid_year_sex_population.csv", show_col_types = FALSE)

qa_fs_year <- age_sex |>
  dplyr::group_by(fs_uid, year) |>
  dplyr::summarise(output_total = sum(population, na.rm = TRUE), .groups = "drop") |>
  dplyr::left_join(pop, by = c("fs_uid", "year")) |>
  dplyr::mutate(diff = output_total - total_population, abs_diff = abs(diff))

qa_sex <- sex_only |>
  dplyr::group_by(year, sex) |>
  dplyr::summarise(population = sum(population, na.rm = TRUE), .groups = "drop") |>
  tidyr::pivot_wider(names_from = sex, values_from = population) |>
  dplyr::mutate(total = male + female, pct_female = female / total)

qa_age <- age_sex |>
  dplyr::group_by(year, age_group, age_order) |>
  dplyr::summarise(population = sum(population, na.rm = TRUE), .groups = "drop") |>
  dplyr::arrange(year, age_order)

qa_summary <- tibble::tibble(
  check = c(
    "Number of fs_uid",
    "Minimum year",
    "Maximum year",
    "Maximum absolute fs_uid-year reconciliation error",
    "Total population in first year",
    "Total population in last year"
  ),
  value = c(
    dplyr::n_distinct(pop$fs_uid),
    min(pop$year),
    max(pop$year),
    max(qa_fs_year$abs_diff, na.rm = TRUE),
    sum(pop$total_population[pop$year == min(pop$year)], na.rm = TRUE),
    sum(pop$total_population[pop$year == max(pop$year)], na.rm = TRUE)
  )
)

readr::write_csv(qa_fs_year, "data/output/qa_reconcile_fs_uid_year.csv")
readr::write_csv(qa_sex, "data/output/qa_national_sex_totals_by_year.csv")
readr::write_csv(qa_age, "data/output/qa_national_age_totals_by_year.csv")
readr::write_csv(qa_summary, "data/output/qa_summary.csv")

if (max(qa_fs_year$abs_diff, na.rm = TRUE) > 1e-6) {
  stop("Reconciliation error exceeds tolerance. See data/output/qa_reconcile_fs_uid_year.csv", call. = FALSE)
}

message("QA checks passed. Wrote QA files to data/output/.")

# R/08_export_health_age_groups.R
# Export WPP-adjusted healthshed-year-age-sex population aggregated to
# health-analysis age groups: <1, 1-4, 5-14, 15-24, 25-59, 60+.

source("R/00_config.R")
source("R/00_packages.R")

message("Creating health-age-group outputs...")

dir.create("data/output", recursive = TRUE, showWarnings = FALSE)

input_file <- file.path("data/output", "fs_uid_year_age_sex_population.csv")

if (!file.exists(input_file)) {
  stop("Missing input file: ", input_file, ". Run R/05_downscale_age_sex.R first.")
}

age_sex <- readr::read_csv(input_file, show_col_types = FALSE)

required_cols <- c(
  "fs_uid", "year", "region", "district", "sex", "age_group", "population"
)

missing_cols <- setdiff(required_cols, names(age_sex))

if (length(missing_cols) > 0) {
  stop(
    "Input file is missing required columns: ",
    paste(missing_cols, collapse = ", ")
  )
}

# Collapse the fine mutually-exclusive age groups to the health-analysis groups:
# <1, 1-4, 5-14, 15-24, 25-59, 60+
health_age_groups_long <- age_sex |>
  dplyr::mutate(
    health_age_group = dplyr::case_when(
      age_group == "0" ~ "LT1",
      age_group %in% c("1-2", "3", "4") ~ "1_4",
      age_group %in% c("5", "6-8", "9", "10-13", "14") ~ "5_14",
      age_group %in% c("15-17", "18", "19", "20-24") ~ "15_24",
      age_group %in% c("25-48", "49", "50-59") ~ "25_59",
      age_group == "60+" ~ "60P",
      TRUE ~ NA_character_
    ),
    health_age_group_label = dplyr::case_when(
      health_age_group == "LT1" ~ "<1",
      health_age_group == "1_4" ~ "1-4",
      health_age_group == "5_14" ~ "5-14",
      health_age_group == "15_24" ~ "15-24",
      health_age_group == "25_59" ~ "25-59",
      health_age_group == "60P" ~ "60+",
      TRUE ~ NA_character_
    )
  )

unmapped_age_groups <- health_age_groups_long |>
  dplyr::filter(is.na(health_age_group)) |>
  dplyr::distinct(age_group)

if (nrow(unmapped_age_groups) > 0) {
  print(unmapped_age_groups)
  stop("Some age groups were not mapped to health-analysis age groups.")
}

health_age_groups_long <- health_age_groups_long |>
  dplyr::group_by(
    fs_uid,
    year,
    region,
    district,
    sex,
    health_age_group,
    health_age_group_label
  ) |>
  dplyr::summarise(
    population = sum(population, na.rm = TRUE),
    .groups = "drop"
  ) |>
  dplyr::arrange(
    fs_uid,
    year,
    sex,
    factor(
      health_age_group,
      levels = c("LT1", "1_4", "5_14", "15_24", "25_59", "60P")
    )
  )

# Wide version with one row per healthshed-year.
# Column names are explicit and stable for downstream health-data joins.
health_age_groups_wide_age <- health_age_groups_long |>
  dplyr::mutate(
    output_col = dplyr::case_when(
      sex == "female" & health_age_group == "LT1" ~ "female_pop_lt1",
      sex == "female" & health_age_group == "1_4" ~ "female_pop_1_4",
      sex == "female" & health_age_group == "5_14" ~ "female_pop_5_14",
      sex == "female" & health_age_group == "15_24" ~ "female_pop_15_24",
      sex == "female" & health_age_group == "25_59" ~ "female_pop_25_59",
      sex == "female" & health_age_group == "60P" ~ "female_pop_60plus",
      sex == "male" & health_age_group == "LT1" ~ "male_pop_lt1",
      sex == "male" & health_age_group == "1_4" ~ "male_pop_1_4",
      sex == "male" & health_age_group == "5_14" ~ "male_pop_5_14",
      sex == "male" & health_age_group == "15_24" ~ "male_pop_15_24",
      sex == "male" & health_age_group == "25_59" ~ "male_pop_25_59",
      sex == "male" & health_age_group == "60P" ~ "male_pop_60plus",
      TRUE ~ NA_character_
    )
  ) |>
  dplyr::select(
    fs_uid,
    region,
    district,
    year,
    output_col,
    population
  ) |>
  tidyr::pivot_wider(
    names_from = output_col,
    values_from = population
  )

sex_totals <- health_age_groups_long |>
  dplyr::group_by(
    fs_uid,
    region,
    district,
    year,
    sex
  ) |>
  dplyr::summarise(
    sex_population = sum(population, na.rm = TRUE),
    .groups = "drop"
  ) |>
  dplyr::mutate(
    output_col = dplyr::if_else(sex == "female", "female_pop", "male_pop")
  ) |>
  dplyr::select(-sex) |>
  tidyr::pivot_wider(
    names_from = output_col,
    values_from = sex_population
  )

health_age_groups_wide <- sex_totals |>
  dplyr::left_join(
    health_age_groups_wide_age,
    by = c("fs_uid", "region", "district", "year")
  ) |>
  dplyr::mutate(
    total_pop = female_pop + male_pop
  ) |>
  dplyr::select(
    fs_uid,
    region,
    district,
    year,
    total_pop,
    female_pop,
    male_pop,
    female_pop_lt1,
    female_pop_1_4,
    female_pop_5_14,
    female_pop_15_24,
    female_pop_25_59,
    female_pop_60plus,
    male_pop_lt1,
    male_pop_1_4,
    male_pop_5_14,
    male_pop_15_24,
    male_pop_25_59,
    male_pop_60plus
  ) |>
  dplyr::arrange(fs_uid, year)

# QA: verify the collapsed outputs are internally consistent.
qa_health_age_groups <- health_age_groups_wide |>
  dplyr::mutate(
    female_age_sum =
      female_pop_lt1 +
      female_pop_1_4 +
      female_pop_5_14 +
      female_pop_15_24 +
      female_pop_25_59 +
      female_pop_60plus,
    male_age_sum =
      male_pop_lt1 +
      male_pop_1_4 +
      male_pop_5_14 +
      male_pop_15_24 +
      male_pop_25_59 +
      male_pop_60plus,
    sex_sum = female_pop + male_pop,
    diff_female_age_vs_female_total = female_age_sum - female_pop,
    diff_male_age_vs_male_total = male_age_sum - male_pop,
    diff_sex_sum_vs_total_pop = sex_sum - total_pop
  ) |>
  dplyr::summarise(
    n_rows = dplyr::n(),
    n_fs_uid = dplyr::n_distinct(fs_uid),
    min_year = min(year, na.rm = TRUE),
    max_year = max(year, na.rm = TRUE),
    max_abs_female_age_vs_female_total =
      max(abs(diff_female_age_vs_female_total), na.rm = TRUE),
    max_abs_male_age_vs_male_total =
      max(abs(diff_male_age_vs_male_total), na.rm = TRUE),
    max_abs_sex_sum_vs_total_pop =
      max(abs(diff_sex_sum_vs_total_pop), na.rm = TRUE)
  )

# Write outputs.
readr::write_csv(
  health_age_groups_long,
  file.path("data/output", "fs_uid_year_sex_age_population_health_age_groups_long.csv")
)

readr::write_csv(
  health_age_groups_wide,
  file.path("data/output", "fs_uid_year_population_health_age_groups_wide.csv")
)

readr::write_csv(
  qa_health_age_groups,
  file.path("data/output", "qa_health_age_groups_export.csv")
)

message("Wrote health-age-group outputs to data/output/.")
print(qa_health_age_groups)

# 03_clean_population_totals.R
# Clean yearly target populations to be split into sex and age-sex cells.

source("R/00_packages.R")

pop_raw <- readr::read_csv(
  "data/raw/population/population_madagascar.csv",
  show_col_types = FALSE,
  na = c("", "NA", "NaN")
) |>
  janitor::clean_names()

if (!"fs_uid" %in% names(pop_raw)) {
  stop("population_madagascar.csv must contain fs_uid.", call. = FALSE)
}
if (!"year" %in% names(pop_raw)) {
  stop("population_madagascar.csv must contain year.", call. = FALSE)
}
if (!POPULATION_TOTAL_COL %in% names(pop_raw)) {
  stop("Configured POPULATION_TOTAL_COL not found: ", POPULATION_TOTAL_COL, call. = FALSE)
}

pop_clean <- pop_raw |>
  dplyr::transmute(
    fs_uid = as.character(fs_uid),
    year = as.integer(year),
    total_population = as.numeric(.data[[POPULATION_TOTAL_COL]]),
    population_source_column = POPULATION_TOTAL_COL
  ) |>
  dplyr::filter(year %in% TARGET_YEARS) |>
  dplyr::arrange(fs_uid, year)

if (any(is.na(pop_clean$total_population))) {
  bad <- pop_clean |> dplyr::filter(is.na(total_population)) |> dplyr::slice_head(n = 10)
  print(bad)
  stop("Missing values found in selected population column.", call. = FALSE)
}

present_years <- sort(unique(pop_clean$year))
missing_years <- setdiff(TARGET_YEARS, present_years)

if (length(missing_years) > 0) {
  if (!EXTEND_POPULATION_TO_TARGET_END) {
    stop(
      "Population input is missing target years: ", paste(missing_years, collapse = ", "),
      ". Add those years to data/raw/population/population_madagascar.csv or set EXTEND_POPULATION_TO_TARGET_END <- TRUE in R/00_config.R.",
      call. = FALSE
    )
  }

  message("Extending population totals to missing target years using CAGR from ",
          min(EXTRAPOLATION_BASE_YEARS), "-", max(EXTRAPOLATION_BASE_YEARS), ".")

  base <- pop_clean |>
    dplyr::filter(year %in% EXTRAPOLATION_BASE_YEARS) |>
    dplyr::group_by(fs_uid) |>
    dplyr::summarise(
      first_year = min(year),
      last_year = max(year),
      first_pop = total_population[year == first_year][1],
      last_pop = total_population[year == last_year][1],
      cagr = (last_pop / first_pop)^(1 / (last_year - first_year)) - 1,
      .groups = "drop"
    )

  extension <- tidyr::expand_grid(
    fs_uid = unique(pop_clean$fs_uid),
    year = missing_years
  ) |>
    dplyr::left_join(
      pop_clean |> dplyr::group_by(fs_uid) |> dplyr::filter(year == max(year)) |> dplyr::ungroup() |>
        dplyr::select(fs_uid, base_year = year, base_population = total_population),
      by = "fs_uid"
    ) |>
    dplyr::left_join(base |> dplyr::select(fs_uid, cagr), by = "fs_uid") |>
    dplyr::mutate(
      total_population = base_population * (1 + cagr)^(year - base_year),
      population_source_column = paste0(POPULATION_TOTAL_COL, "_extrapolated")
    ) |>
    dplyr::select(fs_uid, year, total_population, population_source_column)

  pop_clean <- dplyr::bind_rows(pop_clean, extension) |>
    dplyr::filter(year %in% TARGET_YEARS) |>
    dplyr::arrange(fs_uid, year)
}

# Final checks
stopifnot(!any(is.na(pop_clean$total_population)))
stopifnot(all(TARGET_YEARS %in% unique(pop_clean$year)))

readr::write_csv(pop_clean, "data/intermediate/target_population_by_fs_uid_year.csv")

message("Wrote target population totals to data/intermediate/target_population_by_fs_uid_year.csv")

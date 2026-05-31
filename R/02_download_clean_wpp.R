# 02_download_clean_wpp.R
# Download and clean national WPP 2024 age-sex data for Madagascar.
# Output: national age/sex shares and adjustment factors for the final age bands.

source("R/00_packages.R")

options(timeout = max(600, getOption("timeout")))

wpp_dir <- "data/external/wpp"
ensure_dir(wpp_dir)

csv_file <- file.path(wpp_dir, "WPP2024_Population1JanuaryBySingleAgeSex_Medium.csv.gz")
male_xlsx <- file.path(wpp_dir, "WPP2024_POP_F01_2_POPULATION_SINGLE_AGE_MALE.xlsx")
female_xlsx <- file.path(wpp_dir, "WPP2024_POP_F01_3_POPULATION_SINGLE_AGE_FEMALE.xlsx")

safe_download <- function(url, dest) {
  if (is.na(url) || length(url) == 0 || !nzchar(url)) return(FALSE)
  if (file.exists(dest) && file.info(dest)$size > 0) return(TRUE)

  message("Downloading: ", url)
  ok <- tryCatch({
    utils::download.file(url, destfile = dest, mode = "wb", quiet = FALSE, method = "auto")
    file.exists(dest) && file.info(dest)$size > 0
  }, error = function(e) {
    message("Download failed: ", conditionMessage(e))
    FALSE
  }, warning = function(w) {
    message("Download warning: ", conditionMessage(w))
    FALSE
  })

  if (!ok && file.exists(dest) && file.info(dest)$size == 0) unlink(dest)
  ok
}

first_existing_col <- function(df, patterns, label, required = TRUE) {
  nms <- names(df)
  hits <- purrr::map(patterns, ~stringr::str_subset(nms, .x)) |> unlist()
  hits <- unique(hits)
  if (length(hits) == 0) {
    if (required) {
      stop("Could not identify ", label, " column. Available columns: ", paste(nms, collapse = ", "), call. = FALSE)
    }
    return(NA_character_)
  }
  hits[[1]]
}

read_wpp_excel_sheet <- function(file, sheet) {
  skips <- c(16, 15, 14, 13, 12, 0)

  for (sk in skips) {
    raw <- tryCatch(
      readxl::read_excel(file, sheet = sheet, skip = sk),
      error = function(e) NULL
    )

    if (is.null(raw) || nrow(raw) == 0 || ncol(raw) == 0) next

    raw <- raw |>
      janitor::clean_names() |>
      dplyr::filter(!if_all(everything(), ~is.na(.x)))

    nms <- names(raw)
    has_location <- any(stringr::str_detect(nms, "^location$|country.*area|country"))
    has_year <- any(stringr::str_detect(nms, "^time$|^year$|reference_date|date"))
    has_age <- any(stringr::str_detect(nms, "age_grp$|age_group$|^age$|^x?[0-9]{1,3}$|^x?[0-9]{1,3}_plus$|^x?[0-9]{4}$"))

    if (has_location && (has_year || has_age)) return(raw)
  }

  stop("Could not read WPP Excel sheet with recognizable headers: ", basename(file), " / ", sheet, call. = FALSE)
}

standardize_wpp_csv <- function(file) {
  raw <- readr::read_csv(file, show_col_types = FALSE) |>
    janitor::clean_names()

  location_col <- first_existing_col(raw, c("^location$", "country.*area", "country"), "location")
  year_col <- first_existing_col(raw, c("^time$", "^year$"), "year")
  age_col <- first_existing_col(raw, c("age_grp$", "age_group$", "^age$", "age"), "age")
  male_col <- first_existing_col(raw, c("pop_male", "male.*population", "population.*male", "pop_m"), "male population")
  female_col <- first_existing_col(raw, c("pop_female", "female.*population", "population.*female", "pop_f"), "female population")

  raw |>
    dplyr::transmute(
      location = .data[[location_col]],
      year = as.integer(.data[[year_col]]),
      age_raw = as.character(.data[[age_col]]),
      male = as.numeric(.data[[male_col]]) * 1000,
      female = as.numeric(.data[[female_col]]) * 1000
    ) |>
    dplyr::filter(location == WPP_LOCATION, year %in% TARGET_YEARS) |>
    tidyr::pivot_longer(c(male, female), names_to = "sex", values_to = "population") |>
    dplyr::mutate(age = readr::parse_number(age_raw))
}

standardize_wpp_excel_sheet_one_sex <- function(file, sheet, sex_value) {
  raw <- read_wpp_excel_sheet(file, sheet)

  location_col <- first_existing_col(raw, c("^location$", "country.*area", "country"), "location")
  variant_col <- first_existing_col(raw, c("^variant$"), "variant", required = FALSE)
  year_col <- first_existing_col(raw, c("^time$", "^year$", "reference_date", "date"), "year", required = FALSE)
  age_col <- first_existing_col(raw, c("age_grp$", "age_group$", "^age$"), "age", required = FALSE)
  pop_col <- first_existing_col(raw, c("population", "pop", "pop_m", "pop_f", "popmale", "popfemale"), "population", required = FALSE)

  if (!is.na(variant_col)) {
    raw <- raw |>
      dplyr::filter(
        is.na(.data[[variant_col]]) |
          stringr::str_detect(as.character(.data[[variant_col]]), stringr::regex("estimate|medium", ignore_case = TRUE))
      )
  }

  # Case 1: already long: one row per location-year-age.
  if (!is.na(year_col) && !is.na(age_col) && !is.na(pop_col)) {
    return(
      raw |>
        dplyr::transmute(
          location = as.character(.data[[location_col]]),
          year = as.integer(.data[[year_col]]),
          age_raw = as.character(.data[[age_col]]),
          sex = sex_value,
          population = suppressWarnings(as.numeric(.data[[pop_col]])) * 1000
        ) |>
        dplyr::filter(location == WPP_LOCATION, year %in% TARGET_YEARS) |>
        dplyr::mutate(age = readr::parse_number(age_raw))
    )
  }

  # Case 2: one row per location-year, ages are columns named 0, 1, ..., 100+.
  age_cols <- names(raw)[stringr::str_detect(names(raw), "^x?[0-9]{1,3}$|^x?[0-9]{1,3}_plus$")]
  if (!is.na(year_col) && length(age_cols) > 0) {
    return(
      raw |>
        dplyr::filter(as.character(.data[[location_col]]) == WPP_LOCATION) |>
        dplyr::transmute(
          location = as.character(.data[[location_col]]),
          year = as.integer(.data[[year_col]]),
          dplyr::across(dplyr::all_of(age_cols), ~suppressWarnings(as.numeric(.x)) * 1000)
        ) |>
        dplyr::filter(year %in% TARGET_YEARS) |>
        tidyr::pivot_longer(dplyr::all_of(age_cols), names_to = "age_raw", values_to = "population") |>
        dplyr::mutate(
          sex = sex_value,
          age = readr::parse_number(age_raw)
        )
    )
  }

  # Case 3: one row per location-age, years are columns named 1950, ..., 2100.
  year_cols <- names(raw)[stringr::str_detect(names(raw), "^x?[0-9]{4}$")]
  if (!is.na(age_col) && length(year_cols) > 0) {
    return(
      raw |>
        dplyr::filter(as.character(.data[[location_col]]) == WPP_LOCATION) |>
        dplyr::transmute(
          location = as.character(.data[[location_col]]),
          age_raw = as.character(.data[[age_col]]),
          dplyr::across(dplyr::all_of(year_cols), ~suppressWarnings(as.numeric(.x)) * 1000)
        ) |>
        tidyr::pivot_longer(dplyr::all_of(year_cols), names_to = "year_raw", values_to = "population") |>
        dplyr::mutate(
          year = as.integer(readr::parse_number(year_raw)),
          sex = sex_value,
          age = readr::parse_number(age_raw)
        ) |>
        dplyr::filter(year %in% TARGET_YEARS)
    )
  }

  stop(
    "Could not standardize WPP Excel sheet: ", basename(file), " / ", sheet,
    ". Columns were: ", paste(names(raw), collapse = ", "),
    call. = FALSE
  )
}

standardize_wpp_excel_one_sex <- function(file, sex_value) {
  sheets <- readxl::excel_sheets(file)
  preferred <- sheets[stringr::str_detect(sheets, stringr::regex("estimate|medium", ignore_case = TRUE))]
  if (length(preferred) == 0) preferred <- sheets[[1]]

  purrr::map_dfr(preferred, ~standardize_wpp_excel_sheet_one_sex(file, .x, sex_value)) |>
    dplyr::filter(!is.na(age), !is.na(year), !is.na(population)) |>
    dplyr::mutate(age = as.integer(age)) |>
    dplyr::group_by(location, year, age, sex) |>
    dplyr::summarise(population = dplyr::first(population), .groups = "drop")
}

age_to_final_band <- function(age) {
  dplyr::case_when(
    age == 0 ~ "0",
    age %in% 1:2 ~ "1-2",
    age == 3 ~ "3",
    age == 4 ~ "4",
    age == 5 ~ "5",
    age %in% 6:8 ~ "6-8",
    age == 9 ~ "9",
    age %in% 10:13 ~ "10-13",
    age == 14 ~ "14",
    age %in% 15:17 ~ "15-17",
    age == 18 ~ "18",
    age == 19 ~ "19",
    age %in% 20:24 ~ "20-24",
    age %in% 25:48 ~ "25-48",
    age == 49 ~ "49",
    age %in% 50:59 ~ "50-59",
    age >= 60 ~ "60+",
    TRUE ~ NA_character_
  )
}

csv_ok <- safe_download(WPP_SINGLE_AGE_CSV_URL, csv_file)

if (csv_ok) {
  wpp_single_age <- standardize_wpp_csv(csv_file)
} else {
  male_ok <- safe_download(WPP_SINGLE_AGE_MALE_XLSX_URL, male_xlsx)
  female_ok <- safe_download(WPP_SINGLE_AGE_FEMALE_XLSX_URL, female_xlsx)

  if (!male_ok || !female_ok) {
    stop(
      "Could not download WPP Excel files. Manually download the male and female single-age WPP 2024 Excel files into data/external/wpp/, then rerun this script.",
      call. = FALSE
    )
  }

  wpp_single_age <- dplyr::bind_rows(
    standardize_wpp_excel_one_sex(male_xlsx, "male"),
    standardize_wpp_excel_one_sex(female_xlsx, "female")
  )
}

wpp_bands <- wpp_single_age |>
  dplyr::mutate(age_group = age_to_final_band(age)) |>
  dplyr::filter(!is.na(age_group)) |>
  dplyr::group_by(year, sex, age_group) |>
  dplyr::summarise(national_population = sum(population, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(age_group = factor(age_group, levels = FINAL_AGE_BANDS)) |>
  dplyr::arrange(year, sex, age_group)

missing_years <- setdiff(TARGET_YEARS, unique(wpp_bands$year))
if (length(missing_years) > 0) {
  stop("WPP data missing target years: ", paste(missing_years, collapse = ", "), call. = FALSE)
}

wpp_sex_shares <- wpp_bands |>
  dplyr::group_by(year, sex) |>
  dplyr::summarise(national_sex_population = sum(national_population, na.rm = TRUE), .groups = "drop") |>
  dplyr::group_by(year) |>
  dplyr::mutate(national_sex_share = national_sex_population / sum(national_sex_population, na.rm = TRUE)) |>
  dplyr::ungroup()

wpp_shares <- wpp_bands |>
  dplyr::group_by(year, sex) |>
  dplyr::mutate(national_age_share_within_sex = national_population / sum(national_population, na.rm = TRUE)) |>
  dplyr::ungroup() |>
  dplyr::left_join(wpp_sex_shares, by = c("year", "sex"))

base_age <- wpp_shares |>
  dplyr::filter(year == 2018) |>
  dplyr::select(sex, age_group, national_age_share_within_sex_2018 = national_age_share_within_sex)

base_sex <- wpp_sex_shares |>
  dplyr::filter(year == 2018) |>
  dplyr::select(sex, national_sex_share_2018 = national_sex_share)

wpp_age_adjustment <- wpp_shares |>
  dplyr::left_join(base_age, by = c("sex", "age_group")) |>
  dplyr::mutate(age_adjustment_vs_2018 = national_age_share_within_sex / national_age_share_within_sex_2018) |>
  dplyr::select(year, sex, age_group, national_population, national_age_share_within_sex, national_age_share_within_sex_2018, age_adjustment_vs_2018)

wpp_sex_adjustment <- wpp_sex_shares |>
  dplyr::left_join(base_sex, by = "sex") |>
  dplyr::mutate(sex_adjustment_vs_2018 = national_sex_share / national_sex_share_2018)

yr_min <- min(TARGET_YEARS)
yr_max <- max(TARGET_YEARS)
readr::write_csv(wpp_bands, sprintf("data/intermediate/wpp_madagascar_age_sex_counts_%s_%s.csv", yr_min, yr_max))
readr::write_csv(wpp_age_adjustment, sprintf("data/intermediate/wpp_age_adjustment_factors_%s_%s.csv", yr_min, yr_max))
readr::write_csv(wpp_sex_adjustment, sprintf("data/intermediate/wpp_sex_adjustment_factors_%s_%s.csv", yr_min, yr_max))

# Also write stable filenames used downstream.
readr::write_csv(wpp_bands, "data/intermediate/wpp_madagascar_age_sex_counts.csv")
readr::write_csv(wpp_age_adjustment, "data/intermediate/wpp_age_adjustment_factors.csv")
readr::write_csv(wpp_sex_adjustment, "data/intermediate/wpp_sex_adjustment_factors.csv")

message("Wrote WPP cleaned files and adjustment factors to data/intermediate/.")

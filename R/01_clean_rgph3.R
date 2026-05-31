# 01_clean_rgph3.R
# Clean RGPH-3 source tables and derive mutually exclusive regional age-sex bands.

source("R/00_packages.R")

rgph_dir <- "data/raw/rgph3"

regional_raw <- readr::read_csv(
  file.path(rgph_dir, "regional_functional_age_sex_source_groups.csv"),
  show_col_types = FALSE
) |>
  janitor::clean_names() |>
  dplyr::mutate(
    males = as.numeric(males),
    females = as.numeric(females),
    total = as.numeric(total)
  )

district_sex <- readr::read_csv(
  file.path(rgph_dir, "district_sex_source_table8.csv"),
  show_col_types = FALSE
) |>
  janitor::clean_names() |>
  dplyr::mutate(
    males = as.numeric(males),
    females = as.numeric(females),
    total_population = as.numeric(total_population)
  )

district_residence <- readr::read_csv(
  file.path(rgph_dir, "district_sex_residence_source_table9.csv"),
  show_col_types = FALSE
) |>
  janitor::clean_names()

raw_wide <- regional_raw |>
  dplyr::select(region, source_age_group, males, females) |>
  tidyr::pivot_wider(
    names_from = source_age_group,
    values_from = c(males, females),
    names_sep = "__"
  )

v <- function(sex, group) {
  nm <- paste0(sex, "__", group)
  if (!nm %in% names(raw_wide)) {
    stop("Missing RGPH-3 source age group: ", nm, call. = FALSE)
  }
  raw_wide[[nm]]
}

make_band <- function(age_group, age_min, age_max, age_order, males, females, derivation) {
  tibble::tibble(
    region = raw_wide$region,
    age_group = age_group,
    age_min = age_min,
    age_max = age_max,
    age_order = age_order,
    males = as.numeric(males),
    females = as.numeric(females),
    total = as.numeric(males) + as.numeric(females),
    derivation = derivation,
    source = "RGPH-3 Tome 2, Tables 2-6; derived from overlapping functional age groups"
  )
}

age_0_m <- v("males", "<1")
age_0_f <- v("females", "<1")
age_1_2_m <- v("males", "1-2")
age_1_2_f <- v("females", "1-2")
age_3_m <- v("males", "<4") - v("males", "<3")
age_3_f <- v("females", "<4") - v("females", "<3")
age_4_m <- v("males", "<5") - v("males", "<4")
age_4_f <- v("females", "<5") - v("females", "<4")
age_5_m <- v("males", "1-5") - v("males", "1-4")
age_5_f <- v("females", "1-5") - v("females", "1-4")
age_10_13_m <- v("males", "<14") - v("males", "<10")
age_10_13_f <- v("females", "<14") - v("females", "<10")
age_9_m <- v("males", "9-13") - age_10_13_m
age_9_f <- v("females", "9-13") - age_10_13_f
age_6_8_m <- v("males", "5-9") - age_5_m - age_9_m
age_6_8_f <- v("females", "5-9") - age_5_f - age_9_f
age_14_m <- v("males", "<15") - v("males", "<14")
age_14_f <- v("females", "<15") - v("females", "<14")
age_15_17_m <- v("males", "15-17")
age_15_17_f <- v("females", "15-17")
age_18_m <- v("males", "18-24") - v("males", "19-24")
age_18_f <- v("females", "18-24") - v("females", "19-24")
age_19_m <- v("males", "19-24") - v("males", "20-24")
age_19_f <- v("females", "19-24") - v("females", "20-24")
age_20_24_m <- v("males", "20-24")
age_20_24_f <- v("females", "20-24")
age_49_m <- v("males", "49+") - v("males", "50-59") - v("males", "60+")
age_49_f <- v("females", "49+") - v("females", "50-59") - v("females", "60+")
age_25_48_m <- v("males", "25-49") - age_49_m
age_25_48_f <- v("females", "25-49") - age_49_f
age_50_59_m <- v("males", "50-59")
age_50_59_f <- v("females", "50-59")
age_60p_m <- v("males", "60+")
age_60p_f <- v("females", "60+")

regional_age_sex_wide <- dplyr::bind_rows(
  make_band("0", 0, 0, 1, age_0_m, age_0_f, "<1"),
  make_band("1-2", 1, 2, 2, age_1_2_m, age_1_2_f, "1-2"),
  make_band("3", 3, 3, 3, age_3_m, age_3_f, "<4 - <3"),
  make_band("4", 4, 4, 4, age_4_m, age_4_f, "<5 - <4"),
  make_band("5", 5, 5, 5, age_5_m, age_5_f, "1-5 - 1-4"),
  make_band("6-8", 6, 8, 6, age_6_8_m, age_6_8_f, "5-9 - age 5 - age 9"),
  make_band("9", 9, 9, 7, age_9_m, age_9_f, "9-13 - 10-13"),
  make_band("10-13", 10, 13, 8, age_10_13_m, age_10_13_f, "<14 - <10"),
  make_band("14", 14, 14, 9, age_14_m, age_14_f, "<15 - <14"),
  make_band("15-17", 15, 17, 10, age_15_17_m, age_15_17_f, "15-17"),
  make_band("18", 18, 18, 11, age_18_m, age_18_f, "18-24 - 19-24"),
  make_band("19", 19, 19, 12, age_19_m, age_19_f, "19-24 - 20-24"),
  make_band("20-24", 20, 24, 13, age_20_24_m, age_20_24_f, "20-24"),
  make_band("25-48", 25, 48, 14, age_25_48_m, age_25_48_f, "25-49 - age 49"),
  make_band("49", 49, 49, 15, age_49_m, age_49_f, "49+ - 50-59 - 60+"),
  make_band("50-59", 50, 59, 16, age_50_59_m, age_50_59_f, "50-59"),
  make_band("60+", 60, NA_real_, 17, age_60p_m, age_60p_f, "60+")
) |>
  dplyr::arrange(region, age_order)

if (any(regional_age_sex_wide$males < 0 | regional_age_sex_wide$females < 0)) {
  stop("Negative derived regional age-sex counts detected. Inspect RGPH-3 source groups.", call. = FALSE)
}

regional_age_sex_long <- regional_age_sex_wide |>
  dplyr::select(region, age_group, age_min, age_max, age_order, males, females, derivation, source) |>
  tidyr::pivot_longer(
    cols = c(males, females),
    names_to = "sex",
    values_to = "population"
  ) |>
  dplyr::mutate(
    sex = dplyr::recode(sex, males = "male", females = "female"),
    population = as.numeric(population)
  ) |>
  dplyr::group_by(region, sex) |>
  dplyr::mutate(age_share_within_sex_2018 = population / sum(population, na.rm = TRUE)) |>
  dplyr::ungroup()

regional_residual_by_region <- district_sex |>
  dplyr::group_by(region) |>
  dplyr::summarise(
    district_males = sum(males, na.rm = TRUE),
    district_females = sum(females, na.rm = TRUE),
    district_total = sum(total_population, na.rm = TRUE),
    .groups = "drop"
  )

regional_known_by_region <- regional_age_sex_wide |>
  dplyr::group_by(region) |>
  dplyr::summarise(
    known_males = sum(males, na.rm = TRUE),
    known_females = sum(females, na.rm = TRUE),
    known_total = sum(total, na.rm = TRUE),
    .groups = "drop"
  )

regional_residual <- dplyr::bind_rows(
  tibble::tibble(
    region = "MADAGASCAR",
    district_males = sum(district_sex$males, na.rm = TRUE),
    district_females = sum(district_sex$females, na.rm = TRUE),
    district_total = sum(district_sex$total_population, na.rm = TRUE)
  ),
  regional_residual_by_region
) |>
  dplyr::left_join(regional_known_by_region, by = "region") |>
  dplyr::mutate(
    residual_males = district_males - known_males,
    residual_females = district_females - known_females,
    residual_total = district_total - known_total
  )

district_sex_shares <- district_sex |>
  dplyr::select(region, district, males, females, total_population) |>
  tidyr::pivot_longer(
    cols = c(males, females),
    names_to = "sex",
    values_to = "population_2018"
  ) |>
  dplyr::mutate(
    sex = dplyr::recode(sex, males = "male", females = "female"),
    district_sex_share_2018 = population_2018 / total_population
  )

readr::write_csv(regional_age_sex_wide, "data/intermediate/rgph3_regional_age_sex_2018_wide.csv")
readr::write_csv(regional_age_sex_long, "data/intermediate/rgph3_regional_age_sex_2018_long.csv")
readr::write_csv(regional_residual, "data/intermediate/rgph3_regional_age_residual.csv")
readr::write_csv(district_sex, "data/intermediate/rgph3_district_sex_2018.csv")
readr::write_csv(district_sex_shares, "data/intermediate/rgph3_district_sex_shares_2018.csv")
readr::write_csv(district_residence, "data/intermediate/rgph3_district_sex_residence_2018.csv")

message("Wrote RGPH-3 cleaned files to data/intermediate/.")

# 05_downscale_age_sex.R
# Split each fs_uid-year population total into sex and mutually exclusive age-sex groups.
# Method:
#   1. District 2018 sex shares anchor local sex composition.
#   2. WPP national sex adjustment lets sex shares vary by year.
#   3. Regional 2018 within-sex age shares anchor local age composition.
#   4. WPP national age-within-sex adjustment lets age structure vary by year.
#   5. Normalize so each fs_uid-year sums exactly to the target total.

source("R/00_packages.R")

crosswalk_path <- "data/raw/crosswalk/fs_uid_region_district_crosswalk.csv"
if (!file.exists(crosswalk_path)) {
  stop("Missing crosswalk. Run R/04_build_crosswalk_template.R and fill data/raw/crosswalk/fs_uid_region_district_crosswalk.csv.", call. = FALSE)
}

pop <- readr::read_csv("data/intermediate/target_population_by_fs_uid_year.csv", show_col_types = FALSE)
crosswalk <- readr::read_csv(crosswalk_path, show_col_types = FALSE) |>
  janitor::clean_names() |>
  dplyr::select(fs_uid, region, district)

district_sex <- readr::read_csv("data/intermediate/rgph3_district_sex_shares_2018.csv", show_col_types = FALSE) |>
  dplyr::select(region, district, sex, district_sex_share_2018)

regional_age <- readr::read_csv("data/intermediate/rgph3_regional_age_sex_2018_long.csv", show_col_types = FALSE) |>
  dplyr::select(region, sex, age_group, age_min, age_max, age_order, age_share_within_sex_2018)

wpp_age_adj <- readr::read_csv("data/intermediate/wpp_age_adjustment_factors.csv", show_col_types = FALSE) |>
  dplyr::select(year, sex, age_group, age_adjustment_vs_2018)

wpp_sex_adj <- readr::read_csv("data/intermediate/wpp_sex_adjustment_factors.csv", show_col_types = FALSE) |>
  dplyr::select(year, sex, sex_adjustment_vs_2018)

# Hard stops for missing/blank geography.
blank_geo <- crosswalk |>
  dplyr::filter(is.na(region) | is.na(district) | region == "" | district == "")
if (nrow(blank_geo) > 0) {
  stop("Crosswalk contains blank region/district rows. Fill data/raw/crosswalk/fs_uid_region_district_crosswalk.csv before downscaling.", call. = FALSE)
}

missing_crosswalk <- pop |>
  dplyr::distinct(fs_uid) |>
  dplyr::anti_join(crosswalk, by = "fs_uid")
if (nrow(missing_crosswalk) > 0) {
  readr::write_csv(missing_crosswalk, "data/intermediate/missing_crosswalk_fs_uid.csv")
  stop("Some fs_uid values lack crosswalk rows. See data/intermediate/missing_crosswalk_fs_uid.csv", call. = FALSE)
}

# Adjust sex shares by year, then normalize within fs_uid-year.
sex_shares <- pop |>
  dplyr::select(fs_uid, year) |>
  dplyr::left_join(crosswalk, by = "fs_uid") |>
  dplyr::left_join(district_sex, by = c("region", "district")) |>
  dplyr::left_join(wpp_sex_adj, by = c("year", "sex")) |>
  dplyr::mutate(raw_sex_share = district_sex_share_2018 * sex_adjustment_vs_2018) |>
  dplyr::group_by(fs_uid, year) |>
  dplyr::mutate(adjusted_sex_share = raw_sex_share / sum(raw_sex_share, na.rm = TRUE)) |>
  dplyr::ungroup()

if (any(is.na(sex_shares$adjusted_sex_share))) {
  bad <- sex_shares |> dplyr::filter(is.na(adjusted_sex_share))
  readr::write_csv(bad, "data/intermediate/bad_sex_share_rows.csv")
  stop("Missing adjusted sex shares. See data/intermediate/bad_sex_share_rows.csv", call. = FALSE)
}

# Adjust age shares within sex by year, then normalize within fs_uid-year-sex.
age_shares <- pop |>
  dplyr::select(fs_uid, year) |>
  dplyr::left_join(crosswalk, by = "fs_uid") |>
  dplyr::left_join(regional_age, by = "region") |>
  dplyr::left_join(wpp_age_adj, by = c("year", "sex", "age_group")) |>
  dplyr::mutate(raw_age_share_within_sex = age_share_within_sex_2018 * age_adjustment_vs_2018) |>
  dplyr::group_by(fs_uid, year, sex) |>
  dplyr::mutate(adjusted_age_share_within_sex = raw_age_share_within_sex / sum(raw_age_share_within_sex, na.rm = TRUE)) |>
  dplyr::ungroup()

if (any(is.na(age_shares$adjusted_age_share_within_sex))) {
  bad <- age_shares |> dplyr::filter(is.na(adjusted_age_share_within_sex))
  readr::write_csv(bad, "data/intermediate/bad_age_share_rows.csv")
  stop("Missing adjusted age shares. See data/intermediate/bad_age_share_rows.csv", call. = FALSE)
}

age_sex <- pop |>
  dplyr::left_join(crosswalk, by = "fs_uid") |>
  dplyr::left_join(
    sex_shares |> dplyr::select(fs_uid, year, sex, adjusted_sex_share),
    by = c("fs_uid", "year")
  ) |>
  dplyr::left_join(
    age_shares |>
      dplyr::select(fs_uid, year, sex, age_group, age_min, age_max, age_order, adjusted_age_share_within_sex),
    by = c("fs_uid", "year", "sex")
  ) |>
  dplyr::mutate(
    age_sex_share = adjusted_sex_share * adjusted_age_share_within_sex,
    population = total_population * age_sex_share
  ) |>
  dplyr::select(
    fs_uid, region, district, year, sex, age_group, age_min, age_max, age_order,
    total_population, adjusted_sex_share, adjusted_age_share_within_sex,
    age_sex_share, population, population_source_column
  ) |>
  dplyr::arrange(fs_uid, year, sex, age_order)

# Final normalization safeguard: ensure fs_uid-year sums exactly to target total up to floating precision.
age_sex <- age_sex |>
  dplyr::group_by(fs_uid, year) |>
  dplyr::mutate(
    population = population * total_population[1] / sum(population, na.rm = TRUE)
  ) |>
  dplyr::ungroup()

readr::write_csv(age_sex, "data/output/fs_uid_year_age_sex_population.csv")

sex_only <- age_sex |>
  dplyr::group_by(fs_uid, region, district, year, sex) |>
  dplyr::summarise(population = sum(population, na.rm = TRUE), .groups = "drop")
readr::write_csv(sex_only, "data/output/fs_uid_year_sex_population.csv")

message("Wrote age-sex and sex-only outputs to data/output/.")

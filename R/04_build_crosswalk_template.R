# 04_build_crosswalk_template.R
# Create/check the fs_uid -> RGPH-3 region/district crosswalk.
#
# Default behavior: if data/raw/crosswalk/fs_uid_region_district_crosswalk.csv
# already exists, validate it and move on. This keeps the pipeline lightweight.
#
# Optional behavior: set REBUILD_CROSSWALK_FROM_RDS <- TRUE in R/00_config.R
# or in your R session to regenerate the crosswalk from healthsheds2022.rds.

source("R/00_packages.R")

crosswalk_path <- "data/raw/crosswalk/fs_uid_region_district_crosswalk.csv"
healthsheds_rds_path <- "data/raw/crosswalk/healthsheds2022.rds"

rebuild_crosswalk <- if (exists("REBUILD_CROSSWALK_FROM_RDS")) {
  isTRUE(REBUILD_CROSSWALK_FROM_RDS)
} else {
  FALSE
}

pop <- readr::read_csv("data/intermediate/target_population_by_fs_uid_year.csv", show_col_types = FALSE)
district_ref <- readr::read_csv("data/intermediate/rgph3_district_sex_2018.csv", show_col_types = FALSE) |>
  dplyr::distinct(region, district) |>
  dplyr::arrange(region, district)

readr::write_csv(district_ref, "data/intermediate/rgph3_region_district_reference.csv")

normalize_admin_name <- function(x) {
  x |>
    as.character() |>
    stringr::str_squish() |>
    stringr::str_to_lower() |>
    iconv(from = "UTF-8", to = "ASCII//TRANSLIT") |>
    stringr::str_replace_all("[']", "") |>
    stringr::str_replace_all("[-_]+", " ") |>
    stringr::str_replace_all("\\([^)]*\\)", "") |>
    stringr::str_squish()
}

validate_crosswalk <- function(crosswalk, pop, district_ref) {
  required <- c("fs_uid", "region", "district")
  missing_cols <- setdiff(required, names(crosswalk))
  if (length(missing_cols) > 0) {
    stop("Crosswalk missing required columns: ", paste(missing_cols, collapse = ", "), call. = FALSE)
  }

  blank_geo <- crosswalk |>
    dplyr::filter(is.na(region) | is.na(district) | region == "" | district == "")
  if (nrow(blank_geo) > 0) {
    readr::write_csv(blank_geo, "data/intermediate/crosswalk_blank_rows.csv")
    stop("Crosswalk has blank region/district rows. See data/intermediate/crosswalk_blank_rows.csv", call. = FALSE)
  }

  duplicate_fs <- crosswalk |>
    dplyr::count(fs_uid) |>
    dplyr::filter(n > 1)
  if (nrow(duplicate_fs) > 0) {
    readr::write_csv(duplicate_fs, "data/intermediate/crosswalk_duplicate_fs_uid.csv")
    stop("Duplicate fs_uid values in crosswalk. See data/intermediate/crosswalk_duplicate_fs_uid.csv", call. = FALSE)
  }

  missing_fs <- pop |>
    dplyr::distinct(fs_uid) |>
    dplyr::anti_join(crosswalk |> dplyr::distinct(fs_uid), by = "fs_uid")
  if (nrow(missing_fs) > 0) {
    readr::write_csv(missing_fs, "data/intermediate/missing_crosswalk_fs_uid.csv")
    stop("Some population fs_uid values are absent from the healthshed crosswalk. See data/intermediate/missing_crosswalk_fs_uid.csv", call. = FALSE)
  }

  bad_admin <- crosswalk |>
    dplyr::distinct(region, district) |>
    dplyr::anti_join(district_ref, by = c("region", "district"))
  if (nrow(bad_admin) > 0) {
    readr::write_csv(bad_admin, "data/intermediate/crosswalk_bad_region_district.csv")
    stop("Some crosswalk region/district names do not match RGPH-3 reference. See data/intermediate/crosswalk_bad_region_district.csv", call. = FALSE)
  }

  TRUE
}

# Healthshed admin names sometimes use current/alternative names, while RGPH-3
# Tome 2 uses 2018 census-region names. These recodes are the complete set
# needed for healthsheds2022.rds to match the RGPH-3 district reference.
region_recode <- c(
  "Vatovavy" = "Vatovavy Fitovinany",
  "Fitovinany" = "Vatovavy Fitovinany"
)

district_recode <- c(
  "Fenoarivo Atsinanana" = "Fenerive Est",
  "Nosy Boraha (Sainte Marie)" = "Sainte Marie",
  "Beloha Androy" = "Beloha",
  "Amboasary Sud" = "Amboasary-Atsimo",
  "Ankazoabo Atsimo" = "Ankazoabo",
  "Midongy du Sud" = "Midongy-Atsimo",
  "Vohibinany (Brickaville)" = "Brickaville",
  "Ambatoboeny" = "Ambato Boeni",
  "Ikongo (Fort_Carnot)" = "Ikongo",
  "Vohimarina (Vohémar)" = "Vohemar",
  "Befandriana Avaratra" = "Befandriana Nord",
  "Boriziny (Port Berge)" = "Port-Berge (Boriziny-Vaovao)"
)

# First choice: use the already generated crosswalk CSV unless explicitly told
# to rebuild it from the spatial RDS.
if (file.exists(crosswalk_path) && !rebuild_crosswalk) {
  crosswalk <- readr::read_csv(crosswalk_path, show_col_types = FALSE) |>
    janitor::clean_names()

  validate_crosswalk(crosswalk, pop, district_ref)

  diagnostics <- tibble::tibble(
    check = c(
      "crosswalk_rows",
      "unique_fs_uid_in_crosswalk",
      "unique_fs_uid_in_population_csv",
      "population_fs_uid_missing_from_crosswalk",
      "crosswalk_fs_uid_not_in_population_csv",
      "unique_rgph3_regions",
      "unique_rgph3_districts"
    ),
    value = c(
      nrow(crosswalk),
      dplyr::n_distinct(crosswalk$fs_uid),
      dplyr::n_distinct(pop$fs_uid),
      nrow(pop |> dplyr::distinct(fs_uid) |> dplyr::anti_join(crosswalk |> dplyr::distinct(fs_uid), by = "fs_uid")),
      nrow(crosswalk |> dplyr::anti_join(pop |> dplyr::distinct(fs_uid), by = "fs_uid")),
      dplyr::n_distinct(crosswalk$region),
      dplyr::n_distinct(crosswalk$district)
    )
  )

  readr::write_csv(diagnostics, "data/raw/crosswalk/crosswalk_diagnostics.csv")
  message("Validated existing crosswalk: ", crosswalk_path)
  message("Rows: ", nrow(crosswalk), "; RGPH-3 districts: ", dplyr::n_distinct(crosswalk$district))

} else if (file.exists(healthsheds_rds_path)) {
  hs_raw <- readRDS(healthsheds_rds_path)

  # Robustly drop sf geometry before any name repair or dplyr/tibble operation.
  if (inherits(hs_raw, "sf")) {
    if (requireNamespace("sf", quietly = TRUE)) {
      hs_raw <- sf::st_drop_geometry(hs_raw)
    } else {
      sf_col <- attr(hs_raw, "sf_column")
      if (!is.null(sf_col) && sf_col %in% names(hs_raw)) {
        hs_raw[[sf_col]] <- NULL
      }
      class(hs_raw) <- setdiff(class(hs_raw), "sf")
      attr(hs_raw, "sf_column") <- NULL
      attr(hs_raw, "agr") <- NULL
    }
  }

  hs <- as.data.frame(hs_raw, stringsAsFactors = FALSE)

  is_geometry_or_list_col <- vapply(
    hs,
    function(x) inherits(x, "sfc") || inherits(x, "sfg") || is.list(x),
    logical(1)
  )
  hs <- hs[, !is_geometry_or_list_col, drop = FALSE]
  names(hs) <- janitor::make_clean_names(names(hs))

  required_hs_cols <- c("fs_uid", "region_name", "district_name")
  missing_hs_cols <- setdiff(required_hs_cols, names(hs))
  if (length(missing_hs_cols) > 0) {
    stop(
      "healthsheds2022.rds is missing required columns: ",
      paste(missing_hs_cols, collapse = ", "),
      call. = FALSE
    )
  }

  ref_norm <- district_ref |>
    dplyr::mutate(
      region_norm = normalize_admin_name(region),
      district_norm = normalize_admin_name(district)
    )

  hs_crosswalk <- hs |>
    dplyr::mutate(
      source_region = region_name,
      source_district = district_name,
      region_candidate = dplyr::recode(source_region, !!!region_recode, .default = source_region),
      district_candidate = dplyr::recode(source_district, !!!district_recode, .default = source_district),
      region_norm = normalize_admin_name(region_candidate),
      district_norm = normalize_admin_name(district_candidate)
    ) |>
    dplyr::left_join(
      ref_norm |>
        dplyr::select(region, district, region_norm, district_norm),
      by = c("region_norm", "district_norm")
    )

  unmatched <- hs_crosswalk |>
    dplyr::filter(is.na(region) | is.na(district)) |>
    dplyr::distinct(source_region, source_district, region_candidate, district_candidate) |>
    dplyr::arrange(source_region, source_district)

  if (nrow(unmatched) > 0) {
    readr::write_csv(unmatched, "data/intermediate/crosswalk_unmatched_region_district.csv")
    stop(
      "Some healthshed source region/district names do not map to RGPH-3 names. See data/intermediate/crosswalk_unmatched_region_district.csv",
      call. = FALSE
    )
  }

  pop_fs <- pop |>
    dplyr::distinct(fs_uid) |>
    dplyr::mutate(in_population_file = TRUE)

  optional_crosswalk_cols <- intersect(
    c("fs_type", "fs_name", "fs_ll", "n_components", "n_fkt_uid", "n_fkt_instat"),
    names(hs_crosswalk)
  )
  optional_crosswalk_cols <- optional_crosswalk_cols[
    vapply(hs_crosswalk[optional_crosswalk_cols], function(x) is.atomic(x) || is.factor(x), logical(1))
  ]

  # Include optional source columns only if they actually exist.
  base_cols <- c(
    "fs_uid", "region", "district", "source_region", "source_district",
    "in_population_file", "notes"
  )
  source_id_cols <- intersect(c("region_uid", "district_uid", "fs_pop"), names(hs_crosswalk))

  crosswalk <- hs_crosswalk |>
    dplyr::left_join(pop_fs, by = "fs_uid") |>
    dplyr::mutate(
      in_population_file = dplyr::coalesce(in_population_file, FALSE),
      notes = dplyr::if_else(
        source_region != region | source_district != district,
        "Source admin name recoded to RGPH-3 name",
        ""
      )
    ) |>
    dplyr::select(
      dplyr::all_of(c(
        "fs_uid", "region", "district", "source_region", "source_district",
        source_id_cols, optional_crosswalk_cols, "in_population_file", "notes"
      ))
    ) |>
    dplyr::arrange(region, district, fs_uid)

  if ("region_uid" %in% names(crosswalk)) {
    crosswalk <- dplyr::rename(crosswalk, source_region_uid = region_uid)
  }
  if ("district_uid" %in% names(crosswalk)) {
    crosswalk <- dplyr::rename(crosswalk, source_district_uid = district_uid)
  }
  if ("fs_pop" %in% names(crosswalk)) {
    crosswalk <- dplyr::rename(crosswalk, fs_pop_2022 = fs_pop)
  }

  validate_crosswalk(crosswalk, pop, district_ref)

  missing_fs <- pop |>
    dplyr::distinct(fs_uid) |>
    dplyr::anti_join(crosswalk, by = "fs_uid")

  recodes <- crosswalk |>
    dplyr::filter(source_region != region | source_district != district) |>
    dplyr::distinct(source_region, source_district, region, district) |>
    dplyr::arrange(source_region, source_district)

  diagnostics <- tibble::tibble(
    check = c(
      "rows_in_healthsheds_rds",
      "unique_fs_uid_in_healthsheds_rds",
      "unique_fs_uid_in_population_csv",
      "population_fs_uid_missing_from_crosswalk",
      "crosswalk_fs_uid_not_in_population_csv",
      "unique_rgph3_regions",
      "unique_rgph3_districts",
      "healthsheds_with_recoded_admin_names"
    ),
    value = c(
      nrow(crosswalk),
      dplyr::n_distinct(crosswalk$fs_uid),
      dplyr::n_distinct(pop$fs_uid),
      nrow(missing_fs),
      nrow(crosswalk |> dplyr::filter(!in_population_file)),
      dplyr::n_distinct(crosswalk$region),
      dplyr::n_distinct(crosswalk$district),
      nrow(crosswalk |> dplyr::filter(notes != ""))
    )
  )

  readr::write_csv(crosswalk, crosswalk_path)
  readr::write_csv(recodes, "data/raw/crosswalk/healthsheds_to_rgph3_admin_name_recodes.csv")
  readr::write_csv(diagnostics, "data/raw/crosswalk/crosswalk_diagnostics.csv")

  message("Created validated crosswalk from ", healthsheds_rds_path, ": ", crosswalk_path)
  message("Rows: ", nrow(crosswalk), "; RGPH-3 districts: ", dplyr::n_distinct(crosswalk$district))

} else {
  template <- pop |>
    dplyr::distinct(fs_uid) |>
    dplyr::arrange(fs_uid) |>
    dplyr::mutate(
      region = NA_character_,
      district = NA_character_,
      notes = "Fill region and district using exact spelling from data/intermediate/rgph3_region_district_reference.csv"
    )
  readr::write_csv(template, crosswalk_path)
  message("Created crosswalk template: ", crosswalk_path)
  message("Fill region and district, then rerun from script 04 onward.")
}

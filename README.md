# Madagascar healthshed age-sex population downscaling

This repository produces reproducible healthshed-level population estimates by year, sex, and age group for Madagascar, 2010-2024.

# Author

Giacomo De Nicola
Contact: gdenicola@hsph.harvard.edu

## Inputs

The main population input is:

```text
data/raw/population/population_madagascar.csv
```

The pipeline uses the column:

```text
worldpop100m_biascorr_change
```

This input is a bias-corrected healthshed population series based on WorldPop 100 m. It uses official 2022 healthshed population as the baseline, applies annual WorldPop 100 m changes, extends 2010-2014 using the average 2015-2024 change rate, and uses WorldPop 100 m directly for the one healthshed with zero official 2022 population.

Other inputs:

```text
data/raw/rgph3/
data/raw/crosswalk/
data/external/wpp/
```

These provide RGPH-3 district sex shares, RGPH-3 regional age-sex shares, the healthshed-to-district/region crosswalk, and WPP national age-sex trends.

## Method

For each healthshed-year total, the pipeline:

1. Splits population by sex using RGPH-3 2018 district sex shares.
2. Splits sex-specific population by age using RGPH-3 2018 regional age-sex shares.
3. Adjusts age-sex shares over time using WPP 2024 national age-sex trends.
4. Normalizes outputs so every healthshed-year sums back to the input total.

## Run

From the repository root:

```r
source("run_all.R")
```

To also export health-data age groups:

```r
source("R/08_export_health_age_groups.R")
```

## Main outputs

Fine mutually exclusive age groups:

```text
data/output/fs_uid_year_age_sex_population.csv
```

Sex-only output:

```text
data/output/fs_uid_year_sex_population.csv
```

Health-data age groups:

```text
data/output/fs_uid_year_population_health_age_groups_wide.csv
```

Health age groups are:

```text
<1, 1-4, 5-14, 15-24, 25-59, 60+
```

## QA

Check:

```text
data/output/qa_summary.csv
data/output/qa_reconcile_fs_uid_year.csv
data/output/qa_health_age_groups_export.csv
```

The key QA check is that age-sex estimates sum back to each original healthshed-year total. In validation, the maximum reconciliation error was effectively zero, around `5.82e-11`.

## Notes

Outputs are fractional population estimates. Do not naively round unless a controlled rounding procedure is added.

The estimates use district sex structure, regional age-sex structure, and national WPP age-sex evolution. They should be interpreted as modeled downscaled estimates, not directly observed age-sex counts for each healthshed-year.

Population estimates by healthshed, sex, and health age group
===============================================================

Version 1
Coverage: Madagascar healthsheds, 2010-2024

File:
fs_uid_year_population_health_age_groups_wide.csv

Description:
This dataset contains modeled healthshed-level population estimates by year, sex, and age group for Madagascar. The age groups are aligned with common health-data age bands: <1, 1-4, 5-14, 15-24, 25-59, and 60+.

Main identifiers:
HSID: Healthshed identifier.
REG_NAME: Region name.
DIST_NAME: District name.
YEAR: Year of population estimate.
HS_POP: Total healthshed population.

Sex population variables:
FEM_POP_HS: Estimated female population in each healthshed-year.
MALE_POP_HS: Estimated male population in each healthshed-year.

Age-sex population variables:
FEM_POP_LT1_HS: Female population age <1.
FEM_POP_1_4_HS: Female population age 1-4.
FEM_POP_5_14_HS: Female population age 5-14.
FEM_POP_15_24_HS: Female population age 15-24.
FEM_POP_25_59_HS: Female population age 25-59.
FEM_POP_60P_HS: Female population age 60+.

MALE_POP_LT1_HS: Male population age <1.
MALE_POP_1_4_HS: Male population age 1-4.
MALE_POP_5_14_HS: Male population age 5-14.
MALE_POP_15_24_HS: Male population age 15-24.
MALE_POP_25_59_HS: Male population age 25-59.
MALE_POP_60P_HS: Male population age 60+.

Input population totals:
Healthshed-year totals are based on the bias-corrected WorldPop 100 m series in population_madagascar.csv, column worldpop100m_biascorr_change. That series uses official 2022 healthshed population as the baseline, applies annual WorldPop 100 m changes, extends 2010-2014 using the average 2015-2024 change rate, and uses WorldPop 100 m directly for the one healthshed with zero official 2022 population.

Downscaling method:
1. Healthshed-year totals were split by sex using RGPH-3 2018 district-level sex shares.
2. Sex-specific totals were split by age using RGPH-3 2018 regional age-sex shares.
3. Age-sex shares were adjusted over time using UN World Population Prospects 2024 national age-sex trends.
4. Outputs were normalized so that age-sex cells sum back to the original healthshed-year total.

Important notes:
- Population values are fractional modeled estimates, not rounded integer counts.
- The estimates preserve each input healthshed-year total up to floating-point precision.
- District sex shares are from RGPH-3 2018.
- Regional age-sex shares are from RGPH-3 2018.
- WPP 2024 is used only to adjust the national age-sex structure over time; it is not used for healthshed total population levels.

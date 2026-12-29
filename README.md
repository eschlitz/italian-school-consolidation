# Italian School Consolidation

How has the Italian state school network been reorganised over the last decade? This project uses
R and open data to measure the fall in the number of school institutes and to describe the
institutes that remain.

An *institute* is an administrative unit led by one head office. It can run several *school sites*.

## Questions

1. How much of the fall in institutes between 2016/17 and 2026/27 comes from closures, and how much from mergers?
2. How many sites and municipalities does each institute cover today, and how many include mountain or small municipalities?
3. How have head offices and school sites changed since 2015/16?
4. How are institutes distributed across the official complexity bands (A, B, C)?

## Contents

| File | Purpose | Files written to `output/` |
|---|---|---|
| `R/functions.R` | Shared functions | - |
| `R/01_import_data.R` | Settings and data import | - |
| `R/02_closures_vs_mergers.R` | Question 1 | `closures_vs_mergers.csv`, `registry_cleaning_summary.csv` |
| `R/03_institute_profile.R` | Question 2 | `institute_profile.csv`, `profile_averages.csv`, `profile_distributions.csv` |
| `R/04_trends_and_bands.R` | Questions 3 and 4 | `school_trend.csv`, `school_trend.png`, `complexity_bands.csv`, `band_a_by_province.csv`, `institution_types.csv` |
| `data/raw/` | Original data files | - |
| `data/DATA_SOURCES.txt` | Origin, links and variables of each data file | - |

The files in `output/` come from the original analysis, with names and categories translated into English. The scripts here are a reorganised version of the original code; running them writes the full set of files listed above.

## Method

- **Cleaning.** Boarding schools are excluded. Codes without a head office are linked to an institute through the official *omnicomprensivo* field, when possible.
- **Closures and mergers.** School sites are matched by code across the two years.
  - *Net closures*: old institutes with no surviving site, minus new institutes with no earlier site.
  - *Net mergers*: the fall in the number of institutes that share the surviving sites.
  - The two components add up to the total decrease.
- **Institute profile.** Each institute in the official complexity list is linked to its sites, then to municipal population and mountain status.
- **Postal codes.** `n_postal_codes` counts the different postal codes among an institute's sites. It is a rough sign of dispersion, not a distance.

## Usage

1. Install the packages: `install.packages(c("dplyr", "tidyr", "stringr", "readr", "readxl"))`. R 4.1 or later is required.
2. Download the repository. The data are already in `data/raw/`; `data/DATA_SOURCES.txt` explains where each file comes from.
3. Change the settings at the top of `R/01_import_data.R`, if needed.
4. Run from the repository root:

```r
source("R/02_closures_vs_mergers.R")
source("R/03_institute_profile.R")
source("R/04_trends_and_bands.R")
```

## Limitations

- The reorganised scripts have been tested on simulated data only. They have not been rerun on the real data to reproduce the files in `output/`.
- An institute counts as closed when none of its site codes survives. A change of code therefore looks like a closure.
- The 2016/17 registry is dated 31 August 2017 (end of the school year), while the 2026/27 registry is dated 1 September 2026 (start of the year).
- Some codes cannot be linked to a head office. They are left out of question 1 and counted as `unassigned` in `registry_cleaning_summary.csv`.
- Question 1 derives institutes from the registry, while questions 2 and 4 use the official complexity list. Their totals can differ.
- The long-term series was entered by hand from the ministry portal. `registry_school_sites` provides a cross-check for the years whose registry file is available.
- One municipal merger (code and population) is corrected by hand in the settings.
- The criteria for the complexity bands were revised for 2024/25, so 2023/24 is not fully comparable with later years.
- Missing population or mountain data are left empty, not estimated.
- The state school registry does not cover the school systems of Valle d'Aosta, Trento and Bolzano.

## Source

Italian Ministry of Education and Merit (MIM), school open data portal (IODL 2.0 licence) and departmental decrees; Istat, municipality codes and resident population. The original files are included in `data/raw/` with unchanged content; some have been renamed in English. The data remain subject to the terms of their original sources. See `data/DATA_SOURCES.txt` for details.

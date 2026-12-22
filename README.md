# Synthetic EHR Quality Dashboard

An interactive R Shiny dashboard I built to explore healthcare indicators using synthetic electronic health record data from Synthea. It includes time trends, demographic comparisons, and illustrative benchmark comparisons.

[Open The Dashboard](https://mollymurphy.shinyapps.io/synthetic-ehr-quality-dashboard/)

## Data

The dashboard uses synthetic data, not real patient records. Its unit of analysis is the active patient-year, derived from encounter records. The included processed data supports running the app without downloading or regenerating the raw data.

Raw inputs are Synthea CSV exports: `patients.csv`, `encounters.csv`, and `observations.csv`. They are excluded from this repository. Synthea is the source of the simulated records.

## Run Locally

Open R or RStudio with this repository’s root folder as the working directory. Install the packages once:

```r
install.packages(c("shiny", "tidyverse", "plotly", "lubridate"))
```

Then start the dashboard:

```r
shiny::runApp(".")
```

The app reads `data/processed/dashboard_patient_year.csv` and `data/processed/benchmarks.csv`.

## Features

- Overview of patients, patient-years, and selected healthcare indicators.
- Interactive year-range and metric controls.
- Trends and comparisons by race, ethnicity, gender, and age group.
- Benchmark comparisons and methods notes.

The measures cover blood pressure, A1C, obesity, and depression screening. Results demonstrate an analytics workflow rather than real clinic performance. Benchmark definitions and populations may differ from those used in the dashboard.

## Rebuild The Processed Files (Optional)

To use your own Synthea CSV exports, place `patients.csv`, `encounters.csv`, and `observations.csv` in `data/raw/`. From an R session at the repository root, run:

```r
source("scripts/clean_synthea_data.R", chdir = TRUE)
source("scripts/make_benchmark_df.R", chdir = TRUE)
```

These commands replace the processed files. `chdir = TRUE` runs each script from its own directory so its relative data paths resolve correctly. The app does not need this step when using the included processed files.

## Project Files

- `app.R`: dashboard interface and server logic.
- `scripts/clean_synthea_data.R`: prepares patient-year data from Synthea exports.
- `scripts/make_benchmark_df.R`: creates the benchmark reference table.
- `data/processed/`: files read by the app.

## Deployment

The live app is hosted on shinyapps.io. A deployment bundle needs only `app.R` and the two processed CSV files.

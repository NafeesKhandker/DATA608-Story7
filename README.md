# New York Hospital Prices: What Hospitals Bill vs. What Care Costs — DATA 608 Story 7

A Shiny app that compares what New York hospitals bill with what the same care costs them, by type of hospital stay, how sick the patient was, county and year (2018–2024).

## Getting the data

All data comes from the New York State Department of Health open data portal (health.data.ny.gov):

| Dataset | ID | Used for |
|---|---|---|
| Hospital Inpatient Discharges (SPARCS De-Identified): 2018 | `yjgt-tq93` | Every hospital stay in 2018 |
| … 2019 | `4ny4-j5zv` | 2019 |
| … 2020 | `nxi5-zj9x` | 2020 |
| … 2021 | `tg3i-cinn` | 2021 |
| … 2022 | `5dtw-tffi` | 2022 |
| … 2023 | `46xm-urtu` | 2023 |
| … 2024 | `sf4k-39ay` | 2024 |
| [Health Facility General Information](https://health.data.ny.gov/d/vn5v-hh5r) | `vn5v-hh5r` | Hospital locations for the maps |

Each yearly dataset has about two million rows (one per hospital stay). `prepare_data.R` uses the Socrata Open Data API to summarise them on the server, by hospital, reason for stay (APR-DRG), severity and year, and writes three small files to `data/`:

- `data/hospital_stays.csv.gz`: stays, mean and median billed charges, mean and median costs
- `data/hospitals.csv`: hospital name, county and location
- `data/stay_types.csv`: names of the reasons for stay

To rebuild the data from scratch, run this from the project folder (takes a few minutes, needs internet):

```r
source("prepare_data.R")
```

## Running locally

```r
install.packages(c("shiny", "bslib", "dplyr", "tidyr", "ggplot2", "ggiraph", "DT", "scales", "readr", "maps"))
shiny::runApp("path/to/this/folder")
```

## Files

- `app.R`: the app (UI and server)
- `prepare_data.R`: downloads and summarises the source data into `data/`
- `data/`: the summarised data the app reads
- `manifest.json`: package list for Posit Connect Cloud

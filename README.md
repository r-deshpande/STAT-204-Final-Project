# STAT-204-Final-Project
STAT 204 Final Project Repository -- Alexander Bould, Rucha Deshpande

## Overview
We look at five years of San Jose traffic crash data to answer the following:
1. Where are crashes and severe crashes concentrated, and how do collision type, lighting, and traffic control relate to severity?
2. When do crashes happen: does crash frequency vary by time of day, weekday vs. weekend, season, and year?

## Data
- **Source:** City of San Jose Open Data Portal, "Crash Locations Last Five Years" ([https://data.sanjoseca.gov/dataset/crash-locations-last-five-years])
- **Initial Download:** [11/2026]
- **Location in repo:** `data/raw/Crash_Locations_Last_Five_Years.csv`

Please note: The raw data is never edited. All cleaning happens in the R scripts.

## Repository Structure

```
STAT-204-Final-Project/
├── run_analysis.qmd           # runs the full analysis (start here)
├── R/
│   ├── Spatial_Analysis01.R   # where crashes happen (grid, hotspots, logistic regression, map)
│   └── Time_Analysis01.R      # when crashes happen (time/day/season, Poisson models)
├── data/
│   └── raw/                   # original crash data (csv)
├── renv.lock                  # exact package versions
└── README.md
```

## Reproduce the Report
1. Clone this repository.
2. Open in your R environment of choice.
3. Run `quarto render report.qmd` from the repository root or follow the instructions in `run_analysis.qmd` for more details.

The first render will install the packages from `renv.lock` which may take a few minutes and will download the San Jose boundary from the US Census via `tigris`. An internet connection is required the first time the code is run.

## System Requirements
- R (version [4.5.0]) and Quarto ([1.6.43])
- Internet connection on the first run
- Every other installation will be taken care of `run_analysis.qmd`

## Expected Output
`run_analysis.html`: all tables, plots, model results, the interactive map, and `sessionInfo()`.

## AI Statement
We used AI (ChatGPT) to assist us with making our repository reproducible. We also used it to add tests within our scripts to aid with our reproducibility checklist. 

We also used AI to resolve .git issues.
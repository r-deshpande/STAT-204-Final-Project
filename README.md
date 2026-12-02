# STAT 204 Final Project

## Overview

We analyze reported traffic crashes using the City of San José’s *Crash Locations Last Five Years* dataset. The copy used in this project is included in the repository at `data/raw/Crash_Locations_Last_Five_Years.csv`. We classify a crash as severe if at least one person was killed or seriously injured (`KSIINJURIES >= 1`). [City of San José dataset](https://geo.sanjoseca.gov/server/rest/services/OPN/OPN_OpenDataService/MapServer/553)

## Research questions

- Where are crashes most concentrated, and where are severe crashes most concentrated?
- Does the crash rate differ between weekdays and weekends or across months, years, and seasons?

We map crash counts on a grid, use logistic regression to study crash severity, and use Poisson regression to model crash counts over time.

## Steps to reproduce

1. Clone this repository and open the project folder in Positron.
2. In the R console, run `renv::restore()` to install the package versions recorded in `renv.lock`.
3. From the project folder, run `quarto render run_analysis.qmd` in the terminal, or open `run_analysis.qmd` in Positron and click **Preview**.

## Team members

- Alexander Bould
- Rucha Deshpande

## AI statement

We used ChatGPT to help make the repository reproducible, add checks to the analysis scripts, and resolve Git issues.

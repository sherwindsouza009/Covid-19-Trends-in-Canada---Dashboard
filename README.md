#  COVID-19 Trends Explorer (Canada)

An interactive **Shiny dashboard** for exploring long-term COVID-19 trends across Canada, including time-series data, demographic breakdowns, and vaccination coverage.

---

## Overview

Many official COVID-19 dashboards in Canada have been retired or are no longer updated. This project fills that gap by providing a **centralized, interactive dashboard** to analyze historical pandemic trends.

The dashboard enables users to:

* Explore **case and death trends over time**
* Analyze **regional and provincial differences**
* Investigate **demographic impacts (age & sex)**
* Track **vaccination progress across provinces**

---

## Intended Users

This tool is designed for:

* Public health analysts
* Policy makers & regional planners
* Researchers
* General users interested in COVID-19 trends

---

## 🚀 Features

### 1. Overview Dashboard

* Interactive **time-series plots** (cases & deaths)
* **Scatterplots** comparing provinces
* **Ranking charts** for regions/provinces
* Custom filters for:

  * Date range
  * Province or region

---

### 2. Age & Sex Dashboard

* Analyze:

  * Cases
  * Hospitalizations
  * ICU admissions
  * Deaths
* Visualizations include:

  * Time-series trends
  * Age distribution
  * Gender distribution

---

### 3. Vaccination Dashboard

* National vaccination trends over time
* Provincial comparison of vaccination rates
* Snapshot-based ranking of provinces
* Multiple dose types:

  * At least 1 dose
  * Fully vaccinated
  * Additional doses

---

## Data Sources

All data comes from publicly available **Government of Canada datasets**, including:

* National & provincial time-series data
* Demographic (age & gender) data
* Vaccination coverage data

---

## Data Processing

Key preprocessing steps include:

* Cleaning and standardizing datasets
* Computing:

  * Daily cases & deaths
  * 7-day moving averages
  * Case fatality rate (CFR)
* Handling missing and inconsistent values
* Creating regional groupings
* Normalizing per 100,000 population
* Smoothing vaccination trends

---

## Tech Stack

* **R**
* **Shiny**
* **ggplot2**
* **plotly**
* **dplyr / tidyr / lubridate**
* **bslib** (UI theming)

---

## 📊 Example Insights

The dashboard allows users to:

* Identify **COVID-19 waves and seasonality**
* Compare **regional severity**
* Understand **demographic risk patterns**
* Track **vaccination rollout differences**

---

## Limitations

* Data is **not updated in real time**
* No geographic maps (yet)
* Limited advanced analytics customization

---

## 🔮 Future Improvements

* Add **interactive maps (choropleths)**
* Expand **demographic breakdowns**
* Enable **data export & downloads**
* Improve **accessibility features**

---

# ASEAN Climate MLE Studio — Central Vietnam (1960–2014)

An interactive ShinyR statistical modeling application applying Maximum Likelihood Estimation (MLE), Observed Fisher Information, and Wilks' Profile Likelihood Confidence Intervals to 55 years of daily climatological records for Central Vietnam.

## Data Source & Provenance
- **Portal:** NASA Earthdata / GLDAS-2.0 Noah Land Surface Model L4 Daily ($0.25^\circ \times 0.25^\circ$)
- **Region:** Central Vietnam ($107^\circ\text{E}–108^\circ\text{E},\; 15^\circ\text{N}–16^\circ\text{N}$)
- **Period & Sample Size:** January 1, 1960 – December 31, 2014 ($n = 20,089$ daily observations)
- **Variables:**
  1. `Precip_mm`: Daily precipitation rate ($\text{mm/day}$, converted from $\text{kg m}^{-2}\text{ s}^{-1}$)
  2. `Temp_C`: Near-surface air temperature ($^\circ\text{C}$, converted from $\text{K}$)
  3. `wind_ms`: Near-surface wind speed ($\text{m/s}$)
  4. `Solar_Wm2`: Downward shortwave solar radiation ($\text{W/m}^2$)

## Repository Structure
- `app.R` — Main `bslib` + `plotly` Shiny dashboard (Data Explorer, MLE Engine, Likelihood Surfaces, and Inference & Diagnostics)
- `R/merge_raw_nasa.R` — Reproducible ingestion and unit-conversion pipeline merging the 4 raw NASA GLDAS-2.0 parameter CSVs
- `R/clean_data.R` — Data validation, missing-value filtering, and seasonal/era stratification
- `R/mle_core.R` — Custom negative log-likelihoods, analytical score functions, `optim()` wrappers, Observed Fisher Information, and Wilks' Profile Likelihood CIs
- `data/central_vietnam_clean.csv` — Processed 55-year daily climate dataset ready for modeling
- `data-raw/` — Raw NASA GLDAS-2.0 parameter time-series CSV exports
- `renv.lock` — Reproducible R package dependency manifest

## How to Run Locally
1. Clone or download this repository and open the folder in RStudio.
2. Restore exact R package versions from `renv.lock`:
   ```r
   install.packages("renv")
   renv::restore()
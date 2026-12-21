# Car fleet stock-flow model
R code for the stock-flow cohort model of the GB car fleet
# UK Vehicle Fleet Modelling Pipeline

This repository contains the R pipeline used to build, project, and analyse the UK car fleet
from 2024 through 2037, covering fuel-mix composition, vehicle age, manufacturing
origin, mileage, and CO₂ emissions under multiple policy scenarios.

The work underpins a paper examining how ZEV mandate rowback and car-sharing assumptions
affect the UK's ability to meet its Climate Change Committee (CCC) surface-transport carbon
budget.

---

## Repository layout

| File | Purpose |
|------|---------|
| `00_setup.R`                        | Packages, helper functions, folders (`base_dir`, `data_dir`, `out_dir`) and shared constants |
| `01_data_prep.R`                    | Load and clean raw DVLA/DfT vehicle licensing data; BEV kerb-weight matching |
| `02_fleet_classification.R`         | Engine-size classification by fuel type; fleet age distribution and cut-off |
| `03_origin_analysis.R`              | Vehicle dimensions (`dimension_lookup.csv`); MOT mileage by fuel, year and age with the BEV/HEV/PHEV old-age fix (`DVLA_collapsed_v3.rds`), calibrated to DfT road traffic estimates 2015–2024; manufacturing origin; writes `join_final_complete.parquet`; fuel-share forecasts (`fuel_forecasts_updated.csv.gz`) |
| `04_survival_retirement.R`          | BEV origin by region; missing-dimension imputation; kerb-weight model (`weight_model`) and T&E size growth (`growth_rates`); survival curves and retirement rates with the BEV/PHEV/HEV adjustments |
| `05_fleet_projection.R`             | NATCOP fleet targets, SMMT sales forecast, fuel shares, `project_fleet()` and the baseline projection 2025–2037 |
| `06_origin_projection.R`            | Manufacturing-origin scenarios (`origin_scenarios_year`), origin figures and tables, max-age sensitivity |
| `07_fleet_all_mileage.R`            | 2024 base-fleet analysis, validation, fleet figures, mileage model and `fleet_all` with Region/Origin |
| `08_policy_scenarios.R`             | The four policy scenarios (incl. fixed 2M sales) and combined scenario figures |
| `09_emissions_car_sharing.R`        | Exhaust-emissions model vs the CCC target; car-sharing scenarios and sensitivity |
| `10_tables_mileage_reallocation.R`  | Paper tables, age-disparity analysis, VKT-conserving mileage reallocation, CCC car allocation |
| `11_workbook.R`                     | Mileage patches (BEV/HEV/PHEV, DfT NRTP 22 Core calibration), type-approval CO2, Excel workbook and `Fleet_Composition_Full.csv.gz` (input to the Python LCA); origin figures, sensitivity analysis and 2019→2024 back-test |

---

## Data inputs

The pipeline reads the following inputs (paths configured via `base_dir` in `00_setup.R`):

### Public data (freely available)

- **`VEH0120`** — DfT / DVLA "Vehicles at the end of the quarter by licence status, body
  type, make, generic model and mode: Great Britain."
  <https://www.gov.uk/government/statistical-data-sets/vehicle-licensing-statistics-data-files>

- **`VEH0220`** — DfT / DVLA "Vehicles registered for the first time by body type, make,
  generic model, model, engine size, and licence status." Same source as above.

- **`VEH0124`** — DfT / DVLA "Vehicles registered for the first time by body type, make,
  model, year of first registration and licence status: Great Britain." Same source.

  The repository refers to two derived splits of VEH0124:

  - `df_VEH0124_NZ (updated).xlsx`
  - `df_VEH0124_AM (updated).xlsx`

  **Note:** the `_NZ` and `_AM` suffixes are internal labels used in this project to
  distinguish two pre-processed partitions of the published VEH0124 file. They are not
  part of the public dataset naming.

- **DfT road traffic estimates** — total GB vehicle mileage by year, used for calibration
  validation. <https://roadtraffic.dft.gov.uk/>

- **NAEI 2019 cumulative survival curve** — reference survival probabilities by vehicle
  age and fuel type. <https://naei.beis.gov.uk/>

- **DfT National Road Traffic Projections 2022 (NRTP 22), Core Scenario** — growth in car
  traffic (England and Wales) used to project car mileage for 2025–2037. The values are
  written into `11_workbook.R`, so no file is needed.
  <https://www.gov.uk/government/publications/national-road-traffic-projections>

- **NTEM 8.0 Core / NATCOP** — National Trip End Model household car-ownership probability
  files for 2021, 2026, 2031, 2036, 2041, 2046. supplied via DfT (Roger Witte)

### Third-party data provided for this project

- **`BEVrevenueWeight2024.csv`** — DVLA revenue weight for Battery Electric Vehicles,
  supplied via RAC Foundation (Tim Chatterton).

- **`uk_fleet_enriched_v2.zip`** — enriched vehicle dimension file (kerb weight, length,
  width, height, wheelbase) by Make / Model / Year, supplied via RAC Foundation.

- **`Mileage_CO2_data.csv`** — MOT-derived average annual mileage and CO₂ emissions by
  vehicle age, engine size band, and fuel type, supplied via RAC Foundation. Car mileage
  for 2015–2024 comes from this file, calibrated to the DfT road traffic estimates
  (256.1 bn vehicle miles in 2024). Mileage for 2025–2037 follows the growth in the DfT
  National Road Traffic Projections 2022 Core Scenario (see above).
- **`your_forecast_core_trend_2024_2037.csv`** — NATCOP core-trend fleet forecast 2024–2037.
### Intermediate files made by this project

- **`join_final_complete.parquet`** — fleet stock by year, age, fuel, engine size and
  origin, written by `03_origin_analysis.R` and read by `04` and `11`.
- **`fuel_forecasts_updated.csv.gz`** — fuel-share forecasts for new sales 2025–2037,
  written by `03_origin_analysis.R` (an existing `fuel_forecasts_updated.zip` is used first).
- **`DVLA_collapsed_v3.rds`** — mileage by fuel, year and age (with `Mileage_Source`),
  written by `03_origin_analysis.R` and read by `11_workbook.R`.

### Policy / reference inputs (embedded in code)

- **CCC Sixth Carbon Budget** — surface-transport carbon budget trajectory (2024–2035)
  and the 2035 car allocation.
- **SMMT** new-car sales forecast for 2025–2027.
- **T&E (2025)** and **ICCT (2024)** real-world emissions factors for PHEV and HEV.
- **Nguyen-Tien et al. (2024, CEP/LSE)** — BEV longevity analysis (>300 M MOT records).

Full citations appear inline in the relevant scripts.

---

## Setup

```r
# 1. Open 00_setup.R and set base_dir to the folder holding your data files.
#    Outputs (.rds checkpoints, workbook, Fleet_Composition_Full.csv.gz) are written
#    to the same folder.
# 2. Source the scripts in numeric order, in ONE R session (04-10 use objects
#    created by the scripts before them):

source("00_setup.R")
source("01_data_prep.R")
source("02_fleet_classification.R")
source("03_origin_analysis.R")
source("04_survival_retirement.R")
source("05_fleet_projection.R")
source("06_origin_projection.R")
source("07_fleet_all_mileage.R")
source("08_policy_scenarios.R")
source("09_emissions_car_sharing.R")
source("10_tables_mileage_reallocation.R")
source("11_workbook.R")        # requires openxlsx; can also be run on its own after 00_setup.R
```

Expected check printed by `11_workbook.R` (total car-km): about 416 bn km (2024),
445 bn km (2030) and 471 bn km (2037).

## Declaration of AI use

Text was proofread with the help of AI tools (Copilot, Grammarly and Claude), and parts of
the R code were written with the help of generative AI tools (Claude, Anthropic; DeepSeek),
following the authors' specifications. All text, code and results were checked,
validated and reviewed by the authors, who take full responsibility for this work.

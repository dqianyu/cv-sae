# On cross-validation for small area estimators — reproduction code

Code accompanying *"On cross-validation for small area estimators"* (Dong & Li).
All numerical results are based on the 2024 Zambia DHS.

## Repository layout

```
R/
  helpers/      sourced function libraries (sampling, model fitting, scoring, bounds)
  simulation/   modeling code for the design-based simulation study
  realdata/     modeling code for the real-data application
  figures/      plotting code that turns saved results into manuscript figures
Zambia_data/    INPUT data (not tracked — see "Data access" below)
Zambia_results/ generated model fits / scores (not tracked)
manuscript/     main paper and supplementary PDFs
```

`Zambia_data/` and `Zambia_results/` are git-ignored. Populate `Zambia_data/`
locally before running; `Zambia_results/` is created by the scripts.

## Software

- R (>= 4.x), `INLA`
- `surveyPrev`, `SUMMER` (from richardli/ on GitHub)
- `qs`, `here`, `patchwork`, `ggplot2`, `tidyr`, `dplyr`, `purrr`

## Data access

- **DHS microdata** — the 2024 Zambia DHS cannot be redistributed. Register and
  download at https://dhsprogram.com.
- **WorldPop** — 2022 population raster for Zambia, used to build the synthetic
  sampling frame.

## Run order

Simulation study:
1. `R/simulation/sim_data_prep.R` — build the synthetic population / sampling frame.
2. `R/simulation/sim_province_50clusters.R` — moderate sample size (50 clusters/stratum); main paper Section 4.2 and Supplement B, C.
3. `R/simulation/sim_province_40clusters.R` — small sample size (40 clusters/stratum); Supplement D, E.
4. `R/simulation/sim_district.R` — 115-district comparison; Supplement F.1.
5. `R/simulation/loao_simulation.R` — leave-one-area-out simulation; Figure 5.

Real-data application:
6. `R/realdata/realdata_prep.R` then `R/realdata/realdata_model.R` — female literacy, Section 4.3.
7. `R/realdata/loao_realdata.R` — LOAO on real data; Supplement G.

Figures: run scripts in `R/figures/` against the saved results
(see `R/figures/PLOT_INVENTORY.md` for the figure-to-script mapping).

## Known cleanup TODOs

- The copied scripts still `source()` helpers and read/write data using the
  old layout, e.g. `here("code", "helper.R")`, `here("Zambia_data", ...)`.
  Update the `source()` paths to `R/helpers/` when finalizing.
- `sim_province_40clusters.R` is a duplicate of the 50-cluster script with
  `nCluster` set to 40 and the output label changed to `LIT-3040*`; verify the
  data-folder naming matches `sim_data_prep.R`.

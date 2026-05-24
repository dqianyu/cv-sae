# On cross-validation for small area estimators — reproduction code

Code accompanying *"On cross-validation for small area estimators"* (Dong & Li).
All numerical results are based on the 2024 Zambia DHS.

## Repository layout

```
code/
  helpers/           sourced function libraries (sampling, fitting, scoring, bounds)
  simulation/        modeling + data-prep for the design-based simulation study
  realdata/          modeling for the real-data application
  figures/           plotting code; see code/figures/_setup.R for shared config
    _setup.R         libraries, CONFIG paths, helper sources (sourced by every figure script)
    reusable/        scripts parametrized by `d` (sample-size setting)
    one_off/         scripts for a single figure / setting
    real_data/       scripts that consume the 2024 Zambia DHS directly
  test_figures.R     smoke test — sources every figure script under tryCatch
Zambia_data/         INPUT data (git-ignored — see Data access below)
Zambia_results/      simulation outputs + fitted real-data models (git-ignored)
plot/                rendered figures (git-ignored)
manuscript/          paper + supplementary PDFs
```

`Zambia_data/`, `Zambia_results/`, and `plot/` are git-ignored. Populate
`Zambia_data/` locally before running; the others are produced by the scripts.

## Software

- R (>= 4.x), `INLA` (https://www.r-inla.org)
- `surveyPrev`, `SUMMER` — install from https://github.com/richardli
- `rdhs` — DHS API client (CRAN)
- `qs`, `here`, `patchwork`, `ggplot2`, `tidyr`, `dplyr`, `purrr`, `sf`, `geofacet`

## Data access

The two external datasets are not redistributed with this repo:

### 1. DHS microdata — 2024 Zambia DHS

1. Register at https://dhsprogram.com, create a project, and request access to
   the 2024 Zambia DHS. Approval typically takes 1–2 days.
2. Edit `DHS_EMAIL` and `DHS_PROJECT` at the top of
   `code/simulation/get_ED_LITR_W_LIT.R`.
3. Run that script once — it downloads the IR and GE files via `rdhs`,
   processes the literacy indicator with `surveyPrev`, and writes:
   - `Zambia_data/ED_LITR_W_LIT/2024/basic.Rdata`
     (`geo`, `poly.adm1/2`, `cluster.info`, `admin.info1/2`)
   - `Zambia_data/ED_LITR_W_LIT/2024/ED_LITR_W_LIT.qs`
     (processed indicator data)

These two files feed both the synthetic population generation for the simulation
(`get_data_ZM.R`) and the real-data analysis.

### 2. WorldPop population raster — Zambia, 2022, age/sex, 100 m, constrained

Used to build the simulation sampling frame (one pixel per enumeration area).

- Download page: https://hub.worldpop.org/geodata/listing?id=87
- Specifically: *Global per country 2015–2030 — Constrained 100m — Age and sex
  structures*, Zambia (ZMB), 2022.
- Place all seven TIFFs (`zmb_f_15_2022_CN_100m_R2025A_v1.tif`,
  `zmb_f_20_…`, …, `zmb_f_45_…`) into `Zambia_data/worldpop/`.
- `code/simulation/get_worldpop_base_ZM.R` consumes these and writes
  `Zambia_data/pop_cluster_set.rds`.

## Run order

### Simulation study (Main §4.2, Supp B–F)

1. `code/simulation/get_ED_LITR_W_LIT.R` — downloads DHS, builds
   `basic.Rdata` + indicator data.
2. `code/simulation/get_worldpop_base_ZM.R` — converts WorldPop rasters into
   the sampling frame.
3. `code/simulation/get_data_ZM.R` — draws synthetic surveys for one `d`
   setting; writes to `Zambia_data/<d>/`.
4. `code/simulation/sim_province_ad1.R` — province-level (admin-1) simulation.
   Re-run with `d="LIT-3050"` (Main §4.2 + Supp B/C), then `d="LIT-3040"`
   (Supp D/E).
5. `code/simulation/sim_district_ad2.R` — district-level (admin-2) simulation
   with `d="LIT-3060-ad2"`; Supp F.1.
6. `code/simulation/loao_simulation.R` — leave-one-area-out comparison;
   Main Fig 5.

### Real-data application (Main §4.3, Supp F.2, G)

7. `code/realdata/fit_real_data.R` — fits all admin-1 and admin-2 models for
   female literacy; writes three `.qs` bundles to `Zambia_results/` consumed
   by the figure scripts (Section 4.3 + Supp F.2).
8. `code/realdata/loao_realdata.R` — LOAO on real data; Supplement G.





## Reproducibility notes

- DHS microdata cannot be ; use `get_ED_LITR_W_LIT.R` to recreate
  the inputs locally.
- Each figure script starts with a `PRE-SPECIFICATION` block exposing `d`,
  `nn` / `n_keep`, `admin_col`, and `method` where applicable.
- The `reusable/` figure scripts are parametrized by `d`; rerun with a
  different `d` to get the corresponding sample-size variant.

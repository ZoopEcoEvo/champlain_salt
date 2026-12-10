---

editor_options: 
  markdown: 
    wrap: sentence
---

# Effects of road salt and its major ions on survival and thermal limits of Lake Champlain copepods

[Author 1]<sup>1</sup>, [Author 2]<sup>2</sup>, [Author 3]<sup>3</sup>

1.  [Affiliation]
2.  [Affiliation]
3.  [Affiliation]

This repository holds the data and code for a study of how salt exposure affects survival and upper thermal limits (CTmax) of calanoid copepods from Lake Champlain (Burlington, VT, USA). Adult females were exposed to a range of chloride concentrations for about 5 days, with survival checked roughly every 24 h, and CTmax was then measured on survivors from control and salt treatments.

The data come from three sets of experiments:

- **Winter 2024:** *Leptodiaptomus sicilis*, road salt (survival and CTmax). An Instant Ocean comparison was also run, but it is excluded from the analyses.
- **Summer 2024:** *Skistodiaptomus* spp., road salt (survival only).
- **Fall 2025 to spring 2026:** *L. sicilis*, *L. minutus* and *Skistodiaptomus* spp., NaCl and MgCl2 (survival); *L. sicilis* and *L. minutus* (CTmax).

<a href="[DOI LINK]"><img src="https://img.shields.io/badge/Publication%20Here-Here?style=for-the-badge&amp;labelColor=grey&amp;color=577D58"/></a> <a href="[PREPRINT LINK]"><img src="https://img.shields.io/badge/Preprint%20Here-Here?style=for-the-badge&amp;labelColor=grey&amp;color=6F92B8"/></a> <a href="[DATA LINK]"><img src="https://img.shields.io/badge/Dataset%20Here-Here?style=for-the-badge&amp;labelColor=grey&amp;color=EAB221"/></a>

## Directory structure

- `Raw_data/` - raw data, one CSV per assay, named `YYYY-MM-DD_<type>[_repN].csv`. `rename_log.csv` maps the original file names to the current ones.
- `Scripts/` - the R code.
  - `02_controller.R` runs the workflow. Run the project from here, not from individual files: paths are set relative to the project root.
  - `01_data_processing.R` combines the raw survival and CTmax files from all three sets of experiments into tidy tables in `Output/Output_data/`.
  - `project_functions.R` holds the helper functions: `expand_surv()` and `make_surv()` turn dish counts into one row per animal, and `est_ctmax()` matches 2024 CTmax times to temperature-logger records.
- `Output/`
  - `Output_data/` - processed data written by `01_data_processing.R`.
  - `Reports/` - `report.Rmd` (all models and figures), `manuscript_narrative.Rmd` (figure outline for the manuscript) and `prelim_data.Rmd` (2023-24 pilot work), with their knitted versions.
  - `Figures/` - figures written when the reports are knitted.
- `Manuscript/` - the manuscript R Markdown (`sharp_etal_2027.Rmd`), bibliography and templates.
- `Background/` - protocols for the survival and heat assays, the original project outline and data-entry templates.

## Workflow

Open `champlain_salt.Rproj` and run `Scripts/02_controller.R`. Three switches at the top choose what runs:

1.  `process_data` - re-runs `01_data_processing.R` on the raw files and rewrites `Output/Output_data/`.
2.  `make_report` - reads the processed data and knits `Output/Reports/report.Rmd` (and the narrative), rebuilding the figures in `Output/Figures/report/`.
3.  `knit_manuscript` - knits `Manuscript/sharp_etal_2027.Rmd` to PDF and Word in `Output/Drafts/`.

**Analyses in `report.Rmd`:**

- Survival: a Weibull accelerated failure time model of time to death against species, salt and chloride dose (`survival::survreg`).
- LC50: a binomial model per species x salt, giving LC50 over the course of each experiment.
- CTmax: a linear mixed model of salt treatment by species (`lme4`/`lmerTest`, `emmeans`).

## Data description

Road salt doses are recorded as mg/L of road salt and converted to chloride-equivalent doses in `01_data_processing.R` (`est_chloride` = dose x 0.7; [source of factor]). NaCl and MgCl2 doses are recorded directly as mg/L chloride.

### Raw data

- `Raw_data/2024_data/surv_data/` - 2024 survival assays. Files starting `trial_` are pilots and are not analysed.
  - *salt* - RoadSalt or InstantOcean
  - *treatment* - dose (mg/L salt)
  - *sex* - summer 2024 only; winter files are all females
  - *replicate* - dish label within a dose (A, B, ...)
  - *hour_N* - number of live copepods at hour N
- `Raw_data/2024_data/ctmax_data/` - 2024 CTmax assays, as pairs of files.
  - `_obs` files, one row per tube: *experiment_date*, *lab_temp* (°C), *experiment* (replicate), *salt*, *treatment* (control or salt), *replicate*, *tube*, *ctmax_minute* and *ctmax_second* (time from the start of the ramp when the copepod stopped responding).
  - `_temp` files: logger records every 5 s from three sensors (*Temp1* to *Temp3*, °C). The logger's clock was not set, so the *Date* column is wrong and is not used.
- `Raw_data/2025_data/surv_data/` - 2025-26 survival assays, one row per dish.
  - *Treatment* - NaCl or MgCl2
  - *Species*, *Replication* (experimental replicate)
  - *Collection Date*, *Acclimation Date*, *Collection Time*, *Acclimation Time*
  - *Lake Temperature (Degrees C)*, *Lab Temperature* (°C)
  - *Cl Concentration (mg/L)*, *Dose Group* (C = control, D1 to D8 = doses)
  - *Number Gravid* - gravid females in the dish (some files)
  - *N Hour* - number of live copepods at hour N
- `Raw_data/2025_data/ctmax_data/` - 2025-26 CTmax assays, one row per copepod.
  - *Collection Date*, *Lake Temperature (Degrees C)*, *Lab Temperature*, *Start Temperature* (°C)
  - *Assay Date*, *Species*, *exp_rep*, *Treatment* (NaCl or MgCl2), *Tube*
  - *Dose Assignment* (C = control, D = dose), *Cl Concentrations* (mg/L)
  - *CTMax Temp* (°C) and *CTMax Time* (time into the ramp)
- `Raw_data/2025_data/ramp_data/` - temperature of the CTmax water bath over each 2025-26 ramp (*Time*, *Temp* in °C).
- `Raw_data/2025_data/2025_body_size_measurements.csv` - prosome length of CTmax animals: *assay_date* (M_DD_YY, with a suffix for repeat assays), *body_size_mm*, *tube_number*, *species*.
- `Raw_data/2025_data/2025_water_sample_full_data.csv` - lake Na and Mg from ICP-OES: *sample_number*, *Intensity\_* and *Concentration\_* (mg/L) for each ion, *collection_date*.
- `Raw_data/2025_data/2025_column_data.pdf` - [description].

### Processed data (`Output/Output_data/`)

- `surv_data.csv` - one row per copepod: *species*, *sex*, *salt*, *treatment* (recorded dose), *est_chloride* (mg/L Cl), *replicate* (dish), *exp_date*, *ID*, *initial* (copepods in the dish at hour 0), *hour* (hour of death or of the last check), *ind_surv* (1 = died, 0 = alive at the last check).
- `daily_prop_data.csv` - one row per dish per check: *n_surviving*, *initial*, *prop_surv* (proportion alive), *hour*, *day*, plus the dose columns above.
- `ctmax_data.csv` - one row per CTmax measurement: *species*, *salt*, *dose_group* (Control or Salt), *cl_conc* (g/L Cl, 2025-26 only), *dose_assignment*, *ctmax* (°C), *assay_date*, *collection_date*, *collection_temp*, *lab_temp*, *start_temperature*, *tube*, *exp_rep*, *acc_time*.

## Versioning

[Paste `sessionInfo()` from the machine used for the final analysis, or point to an `renv.lock` file.]

**Packages used:** tidyverse, lubridate, rmarkdown, knitr, survival, survminer, lme4, lmerTest, emmeans, car, ggpubr, janitor, monochromeR, here.

## License

CC BY 4.0. See `LICENSE.txt`.

## Funding

This study was funded by [grants].

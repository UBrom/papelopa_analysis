# PAPELOPA Analysis

R Project for the analysis of the PAPELOPA study.

## Project structure

```
papelopa_analysis/
├── papelopa_analysis.Rproj   # Open this in RStudio
├── config.R                  # Central config: all paths and study parameters
├── renv.lock                 # Package lockfile (created after renv::init())
├── R/                        # Reusable helper functions
│   └── calibration_helpers.R
├── scripts/                  # Analysis scripts, numbered in order
│   └── 01_calibration_plots.R
├── outputs/
│   ├── figures/              # Figures produced within this project
│   └── tables/               # Tables produced within this project
└── docs/                     # Notes, analysis plan, pre-registration
```

Plots and derived data written to the BIDS `derivatives/` folder are
configured in `config.R` and live outside this project directory.

## Setup

1. Open `papelopa_analysis.Rproj` in RStudio
2. Install `renv` if needed: `install.packages("renv")`
3. Initialise package management: `renv::init()`
4. Install required packages:
   ```r
   install.packages(c("here", "R.matlab", "ggplot2", "patchwork"))
   ```
5. Snapshot the environment: `renv::snapshot()`

## Running scripts

Every script sources `config.R` at the top. Either:
- Open a script in RStudio and run interactively, or
- Run from the terminal:
  ```bash
  Rscript scripts/01_calibration_plots.R
  ```

Always run scripts with the R Project open (or from the project root),
so that `here::here()` resolves paths correctly.

## Adding a new analysis script

1. Create `scripts/NN_descriptive_name.R`
2. Start with:
   ```r
   source(here::here("config.R"))
   ```
3. Add any new reusable functions to `R/`
4. Run `renv::snapshot()` after installing new packages

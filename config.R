# config.R
#
# Central configuration for the PAPELOPA analysis project.
# Source this file at the top of every script:
#
#   source(here::here("config.R"))
#
# All other scripts should use the variables defined here rather than
# hardcoding paths or parameters directly.

# library(here)  # here() always resolves relative to the .Rproj root

# ── DATA PATHS ────────────────────────────────────────────────────────────────
RANDOMIZATION_TABLE <- "C:/Users/bromberg/papelopa/papelopa_randomization_table.csv"

# Root of the BIDS sourcedata folder
# SOURCEDATA_DIR <- "/mnt/c/Users/bromberg/papelopa/sourcedata"
SOURCEDATA_DIR  <- "C:/Users/bromberg/papelopa/sourcedata"

# Phenotype folder (aggregated paper-based data)
# PHENOTYPE_DIR  <- "/mnt/c/Users/bromberg/papelopa/phenotype"
PHENOTYPE_DIR   <- "C:/Users/bromberg/papelopa/phenotype"

# Derivatives: processed outputs from analysis scripts
# DERIVATIVES_DIR <- "/mnt/c/Users/bromberg/papelopa/derivatives"
DERIVATIVES_DIR <- "C:/Users/bromberg/papelopa/derivatives"

# Convenience sub-paths under derivatives
CALIB_PLOTS_DIR <- file.path(DERIVATIVES_DIR, "calibration_plots")
FTP_PLOTS_DIR   <- file.path(DERIVATIVES_DIR, "FTP_plots")

# cpar testdata
CPAR_TESTDATA_DIR <- "C:/Users/bromberg/papelopa_testdata"

# ── PROJECT OUTPUT PATHS ──────────────────────────────────────────────────────
# Figures and tables produced by analysis scripts within this R project

# FIGURES_DIR <- here("outputs", "figures")
# TABLES_DIR  <- here("outputs", "tables")
FIGURES_DIR <- "C:/Users/bromberg/papelopa_analysis/outputs/figures"
TABLES_DIR  <- "C:/Users/bromberg/papelopa_analysis/outputs/tables"


# ── STUDY PARAMETERS ──────────────────────────────────────────────────────────

N_SUBJECTS_TARGET  <- 90       # intended n
N_SUBJECTS_MAX     <- 150      # directories created up to this number

N_MRI_SESSIONS     <- 2
N_INTERVENTION_DAYS <- 5
N_MRI_BLOCKS       <- 4

# Session labels (matching folder names in sourcedata)
SESSIONS <- list(
  baseline     = "sess-00",
  mri_01       = "sess-mri-01",
  mri_02       = "sess-mri-02",
  intervention = paste0("sess-int-0", 1:5)
)

# Calibration: VAS targets used in heat protocol
VAS_TARGETS_HEAT <- c(10, 30, 90)

# Plot colours (consistent across all figures)
COLOR_LEFT  <- "#E07B54"   # orange — left arm
COLOR_RIGHT <- "#5B8DB8"   # blue   — right arm

# ── CREATE OUTPUT DIRS IF NEEDED ──────────────────────────────────────────────
# Called once when config is sourced; safe to run repeatedly

for (d in c(CALIB_PLOTS_DIR, FTP_PLOTS_DIR, FIGURES_DIR, TABLES_DIR)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

# __ EXCLUDED SUBJECTS _________________________________________________________
EXCLUDED_SUBS <- c(6, 10, 11, 14, 16, 17, 21, 23, 24, 37)


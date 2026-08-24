# config.R
#
# Central configuration for the PAPELOPA analysis project.
# Source via the anchor pattern (works regardless of caller's cwd):
#
#   library(rprojroot); library(this.path)
#   PROJECT_ROOT <- find_root(is_rstudio_project, path = this.dir())
#   source(file.path(PROJECT_ROOT, "config.R"))
#
# All other scripts should use the variables defined here rather than
# hardcoding paths or parameters directly.

# ── PROJECT ROOT (self-anchoring) ──────────────────────────────────────────────
library(rprojroot)
library(this.path)
library(tidyverse)
library(vroom)

if (!exists("PROJECT_ROOT")) {
  PROJECT_ROOT <- find_root(is_rstudio_project, path = this.dir())
}

# ── RAW DATA PATHS (papelopa/, sibling repo) ───────────────────────────────────
RANDOMIZATION_TABLE <- "C:/Users/bromberg/papelopa/papelopa_randomization_table_analyses.csv"
SOURCEDATA_DIR       <- "C:/Users/bromberg/papelopa/sourcedata"
PHENOTYPE_DIR        <- "C:/Users/bromberg/papelopa/phenotype"

CPAR_TESTDATA_DIR <- "C:/Users/bromberg/papelopa_testdata"

# ── ANALYSIS OUTPUT PATHS (papelopa_analysis/derivatives — current tree) ──────
DERIVATIVES_DIR <- file.path(PROJECT_ROOT, "derivatives")
INDIV_DIR       <- file.path(DERIVATIVES_DIR, "indiv")
GRP_DIR         <- file.path(DERIVATIVES_DIR, "grp")

CALIB_PLOTS_DIR             <- file.path(INDIV_DIR, "calibration")
FTP_PLOTS_DIR                <- file.path(INDIV_DIR, "ftp")
EXERCISE_HR_PLOTS_DIR         <- file.path(INDIV_DIR, "exercise_hr")
NBACK_PLOTS_DIR               <- file.path(INDIV_DIR, "nback")
INTERVENTION_VAS_PLOTS_DIR    <- file.path(INDIV_DIR, "intervention_vas")
MRI_VAS_PLOTS_DIR              <- file.path(INDIV_DIR, "mri_vas")
MRI_VAS_ACCURACY_PLOTS_DIR     <- file.path(INDIV_DIR, "mri_vas_accuracy")

GRP_INTERVENTION_VAS_DIR <- file.path(GRP_DIR, "intervention_vas")
GRP_MRI_VAS_DIR            <- file.path(GRP_DIR, "mri_vas")
GRP_VAS_SUMMARY_DIR <- file.path(GRP_DIR, "summary_vas")
GRP_VAS_DEVIATION_DIR <- file.path(GRP_DIR, "deviation_vas")
GRP_MRI_VAS_ACCURACY_DIR <- file.path(GRP_DIR, "mri_vas_accuracy")

MANUAL_DATA_DIR <- file.path(PROJECT_ROOT, "manually_inserted_data")
POC_DIR         <- file.path(PROJECT_ROOT, "poc", "derivatives")

# NOTE: FIGURES_DIR / TABLES_DIR (old outputs/figures, outputs/tables) removed —
# that folder no longer exists post-reorg. See flag below before deleting for real.

# ── Groups to include ─────────────────────────────────────────────
# Uncomment the line you want:
# GROUPS_TO_PLOT <- c("controle")
# GROUPS_TO_PLOT <- c("controle", "cognition")
GROUPS_TO_PLOT <- c("controle", "cognition", "exercise")


# ── Colours ───────────────────────────────────────────────────────────────────
GROUP_COLS_ALL <- c(
  cognition = "#2471A3",
  controle  = "#717D7E",
  exercise  = "#1E8449"
)


GROUP_COLS <- GROUP_COLS_ALL[GROUPS_TO_PLOT]

COL_PRE  <- "#F4D03F"
COL_POST <- "#E67E22"

BLOCK_COLS <- c(COL_PRE,COL_POST)

# ── STUDY PARAMETERS ────────────────────────────────────────────────────────────
N_SUBJECTS_TARGET  <- 90
N_SUBJECTS_MAX     <- 150

N_MRI_SESSIONS      <- 2
N_INTERVENTION_DAYS <- 5
N_MRI_BLOCKS         <- 4

SESSIONS <- list(
  baseline     = "sess-00",
  mri_01       = "sess-mri-01",
  mri_02       = "sess-mri-02",
  intervention = paste0("sess-int-0", 1:5)
)

VAS_TARGETS_HEAT <- c(10, 30, 90)

COLOR_LEFT  <- "#E07B54"
COLOR_RIGHT <- "#5B8DB8"

# ── CREATE OUTPUT DIRS IF NEEDED ─────────────────────────────────────────────────
for (d in c(CALIB_PLOTS_DIR, FTP_PLOTS_DIR, EXERCISE_HR_PLOTS_DIR, NBACK_PLOTS_DIR,
            INTERVENTION_VAS_PLOTS_DIR, MRI_VAS_PLOTS_DIR, MRI_VAS_ACCURACY_PLOTS_DIR,
            GRP_INTERVENTION_VAS_DIR, GRP_MRI_VAS_DIR, POC_DIR)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

# ── EXCLUDED SUBJECTS ────────────────────────────────────────────────────────────
EXCLUDED_SUBS <- c(6, 10, 11, 14, 16, 17, 21, 23, 24, 37, 38)
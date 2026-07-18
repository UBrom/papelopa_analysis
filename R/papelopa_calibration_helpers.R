# R/papelopa_calibration_helpers.R
#
# Reusable functions for reading calibration data from PAPELOPA files.
#
# Source via: source("C:/Users/bromberg/papelopa_analysis/R/papelopa_calibration_helpers.R")

library(R.matlab)


# ── REGRESSION PARAMETER HELPERS ─────────────────────────────────────────────

#' Extract linear regression parameters from calib_heats_*.mat
#' Heat structure: mat$calibrated.heats[[1]][[1]] — positional fields:
#'   1=interceptLinear, 2=slopeLinear, 3=interceptSigmoid, 4=slopeSigmoid,
#'   5=painThresholdAwiszus, 6=predHeatLinear, 7=predHeatSigmoid, 8=predTempsLin
get_heat <- function(mat) {
  d <- mat$calibrated.heats[[1]][[1]]
  list(
    intercept  = as.numeric(d[[1]]),
    slope      = as.numeric(d[[2]]),
    thresh     = as.numeric(d[[5]]),
    pred_temps = as.numeric(d[[8]]),
    pred_heat  = as.numeric(d[[6]])
  )
}


#' Extract linear regression parameters from calib_pressures_*.mat
#' Pressure structure: mat$calibrated.pressures[[1]] — named fields
get_pressure <- function(mat) {
  d <- mat$calibrated.pressures[[1]]
  list(
    intercept = as.numeric(d[[1]]),
    slope     = as.numeric(d[[2]]),
    thresh    = as.numeric(d[[5]]),
    pred_kpa  = as.numeric(d[[8]]),
    pred_vas  = as.numeric(d[[9]])
  )
}


#' Load all four calib_*.mat files for one subject
#' Returns named list with h_l, h_r, p_l, p_r, or NULL if files are missing
load_calib <- function(sub_id, sourcedata) {
  calib_dir <- file.path(sourcedata, sub_id, "calibration")
  required <- c(
    h_l = file.path(calib_dir, "calib_heats_l.mat"),
    h_r = file.path(calib_dir, "calib_heats_r.mat"),
    p_l = file.path(calib_dir, "calib_pressures_l.mat"),
    p_r = file.path(calib_dir, "calib_pressures_r.mat")
  )
  missing <- names(required)[!sapply(required, function(f)
    length(list.files(dirname(f), pattern = basename(f))) > 0)]
  
  if (length(missing) == 4) {
    message(sub_id, ": missing — ", paste(missing, collapse = ", "))
    return(NULL)
  }
  if (length(missing) > 0)
    message(sub_id, ": missing — ", paste(missing, collapse = ", "), " (partial)")
  lapply(setNames(names(required), names(required)), function(nm)
    if (nm %in% missing) NULL else readMat(required[nm]))
}


# ── RAW DATA HELPERS (CSV-based) ──────────────────────────────────────────────

#' Load raw heat calibration data for one arm from CSV
#'
#' Reads parameters_subXXX_heat_l_raw.csv or _heat_r_raw.csv
#' Returns data.frame(temp_C, vas, trial_type), or NULL if file missing/empty
#'
#' @param sub_id     e.g. "sub-003"
#' @param arm        "l" or "r"
#' @param sourcedata path to sourcedata root
get_heat_raw <- function(sub_id, arm, sourcedata) {
  sub_num  <- gsub("-", "", sub_id)   # sub-003 -> sub003
  csv_file <- file.path(sourcedata, sub_id, "calibration",
                         sprintf("parameters_%s_heat_%s_raw.csv", sub_num, arm))
  if (length(list.files(dirname(csv_file), pattern = basename(csv_file))) == 0) return(NULL)
  
  tryCatch({
    d <- read.csv(csv_file)
    if (nrow(d) == 0) return(NULL)
    # rename temp_C to temp for consistency with plot function
    names(d)[names(d) == "temp_C"] <- "temp"
    d
  }, error = function(e) {
    message(sub_id, " heat_", arm, " CSV: ", conditionMessage(e))
    NULL
  })
}


#' Load recalibration heat parameters for one arm from CSV
#'
#' Reads parameters_subXXX_recal_heat_l.csv or _r.csv (written by
#' papelopa_export_calibration_to_csv.m). Returns a named list with the
#' same fields as get_heat() so plot_heat() can consume both identically.
#' Returns NULL if no recalibration file exists for this arm.
#'
#' @param sub_id     e.g. "sub-008"
#' @param arm        "l" or "r"
#' @param sourcedata path to sourcedata root
get_heat_recal <- function(sub_id, arm, sourcedata) {
  sub_num  <- gsub("-", "", sub_id)
  csv_file <- file.path(sourcedata, sub_id, "calibration",
                        sprintf("parameters_%s_recal_heat_%s.csv", sub_num, arm))
  if (length(list.files(dirname(csv_file), pattern = basename(csv_file))) == 0)
    return(NULL)
  tryCatch({
    d <- read.csv(csv_file)
    if (nrow(d) == 0) return(NULL)
    list(
      intercept  = d$interceptLinear,
      slope      = d$slopeLinear,
      thresh     = d$predHeatLinear,
      pred_temps = c(d$predTempsLin_1, d$predTempsLin_2, d$predTempsLin_3),
      pred_heat  = d$predHeatLinear
    )
  }, error = function(e) {
    message(sub_id, " recal_heat_", arm, " CSV: ", conditionMessage(e))
    NULL
  })
}



#'
#' Reads parameters_subXXX_pressure_raw.csv
#' Returns a list:
#'   $data — data.frame(kpa, vas), or NULL if not available
#'   $arm  — "l" or "r" indicating which arm was saved
#'
#' @param sub_id     e.g. "sub-003"
#' @param sourcedata path to sourcedata root
#' 
get_pressure_raw <- function(sub_id, sourcedata) {
  sub_num   <- gsub("-", "", sub_id)
  calib_dir <- file.path(sourcedata, sub_id, "calibration")
  
  # New format (sub-029+): per-arm CSVs
  csv_l <- file.path(calib_dir, sprintf("parameters_%s_pressure_l_raw.csv", sub_num))
  csv_r <- file.path(calib_dir, sprintf("parameters_%s_pressure_r_raw.csv", sub_num))
  exists_l <- length(list.files(dirname(csv_l), pattern = basename(csv_l))) > 0
  exists_r <- length(list.files(dirname(csv_r), pattern = basename(csv_r))) > 0
  if (exists_l || exists_r) {
    read_arm_csv <- function(f) {
      if (length(list.files(dirname(f), pattern = basename(f))) == 0) return(NULL)
      tryCatch({
        d <- read.csv(f)
        if (nrow(d) == 0) return(NULL)
        data.frame(kpa = d$kpa, vas = d$vas)
      }, error = function(e) NULL)
    }
    return(list(l = read_arm_csv(csv_l), r = read_arm_csv(csv_r)))
  }
  
  # Old format: single CSV, one arm saved
  csv_file <- file.path(calib_dir, sprintf("parameters_%s_pressure_raw.csv", sub_num))
  if (length(list.files(dirname(csv_file), pattern = basename(csv_file))) == 0)
    return(list(l = NULL, r = NULL))
  tryCatch({
    d <- read.csv(csv_file, stringsAsFactors = FALSE)
    if (nrow(d) == 0) return(list(l = NULL, r = NULL))
    arm  <- as.character(d$arm[1])
    data <- data.frame(kpa = d$kpa, vas = d$vas)
    list(l = if (arm == "l") data else NULL,
         r = if (arm == "r") data else NULL)
  }, error = function(e) {
    message(sub_id, " pressure CSV: ", conditionMessage(e))
    list(l = NULL, r = NULL)
  })
}
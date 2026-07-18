# =============================================================================
# R/papelopa_cpar_helpers.R
# Reusable functions for reading CPAR .mat and trial-log files.
#
# MAT structure:
#   cparData$data  →  (1 x n_peaks) flat struct array with fields:
#   Pressure01, Pressure02, Target01, Target02,
#   VAS, Final01, Final02, FinalVAS, t
#
# Trial-log CSV columns (written by MATLAB export):
#   block, peak, isi_onset, isi_dur, stim_onset, stim_offset, stim_dur,
#   block_onset, stimPressure, riseTime, stimPlateau, stimTotalDur, flushPause
# =============================================================================

library(R.matlab)
library(dplyr)
library(readr)

# -----------------------------------------------------------------------------
# find_cpar_file()
# Returns path to the first cpardata .mat file found under subject_dir.
# -----------------------------------------------------------------------------

find_cpar_file <- function(subject_dir) {
  hits <- list.files(
    path        = subject_dir,
    pattern     = "cpardata.*\\.mat$",
    recursive   = TRUE,
    full.names  = TRUE,
    ignore.case = TRUE
  )
  if (length(hits) == 0) stop("No cpardata .mat file found in: ", subject_dir)
  if (length(hits) >  1) warning("Multiple cpar files found; using first: ", hits[1])
  hits[1]
}

# -----------------------------------------------------------------------------
# find_trial_log()
# Returns path to the first trial_log_table .csv file found under subject_dir.
# -----------------------------------------------------------------------------

find_trial_log <- function(subject_dir) {
  hits <- list.files(
    path        = subject_dir,
    pattern     = "trial_log_table.*\\.csv$",
    recursive   = TRUE,
    full.names  = TRUE,
    ignore.case = TRUE
  )
  if (length(hits) == 0) stop("No trial_log_table .csv found in: ", subject_dir)
  if (length(hits) >  1) warning("Multiple trial logs found; using first: ", hits[1])
  hits[1]
}

# -----------------------------------------------------------------------------
# read_cpar_mat()
# Reads one cpardata .mat + its trial_log_table .csv and returns a tidy
# data frame with columns:
#   time_abs_s   absolute time within session (stim_onset + t)
#   pressure_kpa
#   target_kpa
#   final_kpa
#   peak
#   arm          "left" | "right"
#   subject
#
# Only arms with non-zero pressure are included.
# t within each peak is already zero-referenced; stim_onset shifts it to the
# continuous session timeline so ISI/ITI gaps appear naturally in the plot.
# -----------------------------------------------------------------------------

read_cpar_mat <- function(mat_path, trial_log_path, subject_id) {

  mat   <- readMat(mat_path)
  peaks <- mat[["cparData"]][["data", 1, 1]]   # (1 x n_peaks) flat struct array
  n_peaks <- dim(peaks)[3]

  # Read trial log for absolute onset times
  tlog <- read_csv(trial_log_path, show_col_types = FALSE)

  all_rows <- vector("list", n_peaks * 2)
  idx <- 1L

  for (p in seq_len(n_peaks)) {

    # peaks is a (1 x n_peaks) flat struct array:
    # fields in dimnames[[1]], peaks in dimnames[[2]]
    t_vec  <- as.numeric(peaks[["t", 1, p]])

    # Absolute onset from trial log (match on peak number)
    onset <- tlog$stim_onset[tlog$peak == p]
    if (length(onset) == 0) {
      warning(subject_id, ": no trial log row for peak ", p, " — skipping")
      next
    }
    t_abs <- onset + t_vec

    for (arm in c("left", "right")) {
      suffix <- if (arm == "left") "01" else "02"

      p_vec <- as.numeric(peaks[[paste0("Pressure", suffix), 1, p]])
      if (all(p_vec == 0)) next

      all_rows[[idx]] <- data.frame(
        time_abs_s   = t_abs,
        pressure_kpa = p_vec,
        target_kpa   = as.numeric(peaks[[paste0("Target", suffix), 1, p]]),
        final_kpa    = as.numeric(peaks[[paste0("Final",  suffix), 1, p]]),
        peak         = p,
        arm          = arm,
        subject      = subject_id,
        stringsAsFactors = FALSE
      )
      idx <- idx + 1L
    }
  }

  bind_rows(all_rows[seq_len(idx - 1L)])
}

# -----------------------------------------------------------------------------
# load_cpar_subjects()
# Loads a list of subjects from a data root directory.
#
# subjects_df : data frame with columns  id, condition
# data_root   : path containing one subfolder per subject id
#
# Returns a combined tidy data frame with 'condition' column added.
# -----------------------------------------------------------------------------

load_cpar_subjects <- function(subjects_df, data_root) {

  results <- vector("list", nrow(subjects_df))

  for (i in seq_len(nrow(subjects_df))) {
    s       <- subjects_df[i, ]
    sub_dir <- file.path(data_root, s$id)

    if (!dir.exists(sub_dir)) {
      warning("Subject directory not found: ", sub_dir)
      next
    }

    mat_path <- tryCatch(find_cpar_file(sub_dir),
                         error = function(e) { warning(conditionMessage(e)); NULL })
    log_path <- tryCatch(find_trial_log(sub_dir),
                         error = function(e) { warning(conditionMessage(e)); NULL })
    if (is.null(mat_path) || is.null(log_path)) next

    cat(" ", s$id, "(", s$condition, ") —",
        basename(mat_path), "+", basename(log_path), "\n")

    df <- tryCatch(
      read_cpar_mat(mat_path, log_path, s$id),
      error = function(e) { warning(s$id, ": ", conditionMessage(e)); NULL }
    )
    if (is.null(df)) next

    df$condition <- s$condition
    results[[i]] <- df
  }

  bind_rows(results)
}

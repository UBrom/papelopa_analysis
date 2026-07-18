# scripts/papelopa_participant_log.R
#
# Builds and updates the PAPELOPA participant log.
# Checks for presence of all expected data files per subject,
# computes automatic quality flags, and writes to:
#   derivatives/participant_log.csv
#
# Safe to re-run — manually edited columns (notes, manual QC overrides)
# are preserved if the CSV already exists.
#
# Usage: source in RStudio, or Rscript scripts/papelopa_participant_log.R

source("C:/Users/bromberg/papelopa_analysis/config.R")
library(R.matlab)

OUTPUT_FILE <- file.path(DERIVATIVES_DIR, "participant_log.csv")

# ── STUDY DESIGN ──────────────────────────────────────────────────────────────

# All planned subjects
ALL_SUBS <- sprintf("sub-%03d", 1:150)

# Randomization table — built row by row from PDF to avoid length mismatches
design_raw <- rbind(
  # sub, group,       side,    domain
  c(1,  "cognition", "Right", "Pressure"),
  c(2,  "controle",  "Right", "Pressure"),
  c(3,  "cognition", "Right", "Heat"),
  c(4,  "exercise",  "Right", "Pressure"),
  c(5,  "controle",  "Right", "Pressure"),
  c(6,  "cognition", "Left",  "Heat"),
  c(7,  "cognition", "Right", "Heat"),
  c(8,  "cognition", "Right", "Heat"),
  c(9,  "controle",  "Right", "Pressure"),
  c(10, "exercise",  "Left",  "Heat"),
  c(11, "controle",  "Right", "Heat"),
  c(12, "cognition", "Left",  "Pressure"),
  c(13, "exercise",  "Left",  "Pressure"),
  c(14, "controle",  "Left",  "Pressure"),
  c(15, "exercise",  "Left",  "Heat"),
  c(16, "exercise",  "Left",  "Heat"),
  c(17, "controle",  "Right", "Pressure"),
  c(18, "controle",  "Left",  "Pressure"),
  c(19, "cognition", "Left",  "Heat"),
  c(20, "controle",  "Left",  "Pressure"),
  c(21, "exercise",  "Right", "Heat"),
  c(22, "cognition", "Left",  "Pressure"),
  c(23, "controle",  "Right", "Pressure"),
  c(24, "controle",  "Right", "Pressure"),
  c(25, "cognition", "Left",  "Heat"),
  c(26, "exercise",  "Right", "Heat"),
  c(27, "exercise",  "Left",  "Heat"),
  c(28, "cognition", "Left",  "Heat"),
  c(29, "cognition", "Left",  "Pressure"),
  c(30, "controle",  "Right", "Heat"),
  c(31, "controle",  "Right", "Pressure"),
  c(32, "controle",  "Left",  "Pressure"),
  c(33, "controle",  "Left",  "Heat"),
  c(34, "cognition", "Left",  "Pressure"),
  c(35, "controle",  "Right", "Pressure"),
  c(36, "cognition", "Right", "Pressure"),
  c(37, "exercise",  "Left",  "Heat"),
  c(38, "exercise",  "Right", "Pressure"),
  c(39, "exercise",  "Left",  "Pressure"),
  c(40, "exercise",  "Right", "Heat"),
  c(41, "exercise",  "Left",  "Heat"),
  c(42, "exercise",  "Right", "Pressure"),
  c(43, "cognition", "Right", "Heat"),
  c(44, "cognition", "Right", "Heat"),
  c(45, "cognition", "Left",  "Pressure"),
  c(46, "controle",  "Left",  "Pressure"),
  c(47, "exercise",  "Left",  "Heat"),
  c(48, "controle",  "Left",  "Pressure"),
  c(49, "controle",  "Left",  "Heat"),
  c(50, "controle",  "Right", "Pressure"),
  c(51, "controle",  "Right", "Pressure"),
  c(52, "exercise",  "Right", "Heat"),
  c(53, "exercise",  "Right", "Heat"),
  c(54, "exercise",  "Left",  "Pressure"),
  c(55, "cognition", "Left",  "Heat"),
  c(56, "exercise",  "Left",  "Heat"),
  c(57, "cognition", "Left",  "Pressure"),
  c(58, "cognition", "Left",  "Heat"),
  c(59, "cognition", "Left",  "Pressure"),
  c(60, "exercise",  "Left",  "Heat"),
  c(61, "cognition", "Right", "Pressure"),
  c(62, "cognition", "Left",  "Heat"),
  c(63, "cognition", "Left",  "Heat"),
  c(64, "exercise",  "Right", "Heat"),
  c(65, "exercise",  "Right", "Pressure"),
  c(66, "controle",  "Left",  "Pressure"),
  c(67, "controle",  "Right", "Heat"),
  c(68, "cognition", "Right", "Heat"),
  c(69, "exercise",  "Left",  "Heat"),
  c(70, "exercise",  "Left",  "Pressure"),
  c(71, "controle",  "Right", "Pressure"),
  c(72, "exercise",  "Left",  "Heat"),
  c(73, "controle",  "Right", "Pressure"),
  c(74, "cognition", "Right", "Heat"),
  c(75, "cognition", "Right", "Pressure"),
  c(76, "controle",  "Right", "Heat"),
  c(77, "controle",  "Right", "Pressure"),
  c(78, "controle",  "Right", "Heat"),
  c(79, "controle",  "Left",  "Heat"),
  c(80, "cognition", "Left",  "Pressure"),
  c(81, "controle",  "Right", "Heat"),
  c(82, "cognition", "Right", "Heat"),
  c(83, "cognition", "Left",  "Pressure"),
  c(84, "exercise",  "Left",  "Pressure"),
  c(85, "exercise",  "Left",  "Heat"),
  c(86, "exercise",  "Right", "Pressure"),
  c(87, "controle",  "Right", "Heat"),
  c(88, "exercise",  "Right", "Heat"),
  c(89, "cognition", "Left",  "Pressure"),
  c(90, "exercise",  "Right", "Pressure")
)

DESIGN <- data.frame(
  sub_id       = sprintf("sub-%03d", as.integer(design_raw[,1])),
  group        = design_raw[,2],
  side_first   = design_raw[,3],
  domain_first = design_raw[,4],
  stringsAsFactors = FALSE
)


# ── HELPER FUNCTIONS ──────────────────────────────────────────────────────────

# Check if any file matching a glob pattern exists in a directory
any_file <- function(dir, pattern) {
  length(list.files(dir, pattern = glob2rx(pattern))) > 0
}

# Count files matching a pattern
count_files <- function(dir, pattern) {
  length(list.files(dir, pattern = glob2rx(pattern)))
}

# Count complete MRI blocks (all 5 TSV files present)
count_complete_blocks <- function(sess_dir) {
  n_complete <- 0L
  for (b in 1:4) {
    block_dir <- file.path(sess_dir, sprintf("block-%02d", b))
    n_tsv <- length(list.files(block_dir, pattern = "\\.tsv$"))
    if (n_tsv >= 5) n_complete <- n_complete + 1L
  }
  n_complete
}

# Auto QC for heat calibration
# Flag FALSE if: slope <= 0, or predicted VAS=70 temp outside 38-48°C
check_heat_ok <- function(calib_dir, arm) {
  mat_file <- file.path(calib_dir, sprintf("calib_heats_%s.mat", arm))
  if (!file.exists(mat_file)) return(NA)
  tryCatch({
    mat   <- readMat(mat_file)
    d     <- mat$calibrated.heats[[1]][[1]]
    slope <- as.numeric(d[[2]])
    temp70 <- as.numeric(d[[8]][3])   # pred_temps[3] = VAS70
    slope > 0 & temp70 >= 38 & temp70 <= 48
  }, error = function(e) NA)
}

# Auto QC for pressure calibration
# Flag FALSE if: slope <= 0, or predicted kPa for VAS=70 outside 5-100 kPa
check_pressure_ok <- function(calib_dir, arm) {
  mat_file <- file.path(calib_dir, sprintf("calib_pressures_%s.mat", arm))
  if (!file.exists(mat_file)) return(NA)
  tryCatch({
    mat    <- readMat(mat_file)
    d      <- mat$calibrated.pressures[[1]]
    slope  <- as.numeric(d[[2]])
    kpa70  <- as.numeric(d[[8]][7])   # pred_kpa[7] = VAS70
    slope > 0 & kpa70 >= 5 & kpa70 <= 100
  }, error = function(e) NA)
}


# ── BUILD LOG ─────────────────────────────────────────────────────────────────

sub_dirs <- sort(list.dirs(SOURCEDATA_DIR, full.names = FALSE,
                            recursive = FALSE))
sub_dirs <- sub_dirs[grepl("^sub-\\d+$", sub_dirs)]

rows <- list()

for (sub_id in sub_dirs) {
  sub_dir   <- file.path(SOURCEDATA_DIR, sub_id)
  sub_num   <- as.integer(gsub("sub-0*", "", sub_id))
  sub_pad   <- gsub("sub-", "", sub_id)   # "003"
  calib_dir <- file.path(sub_dir, "calibration")
  mri_dir   <- file.path(sub_dir, "MRI")
  beh_dir   <- file.path(sub_dir, "beh")
  ftp_dir   <- file.path(sub_dir, "FTP")

  # Design info
  design_row <- DESIGN[DESIGN$sub_id == sub_id, ]
  group        <- if (nrow(design_row) > 0) design_row$group        else NA_character_
  side_first   <- if (nrow(design_row) > 0) design_row$side_first   else NA_character_
  domain_first <- if (nrow(design_row) > 0) design_row$domain_first else NA_character_

  # ── CALIBRATION ────────────────────────────────────────────────────
  calib_heat_l    <- file.exists(file.path(calib_dir, "calib_heats_l.mat"))
  calib_heat_r    <- file.exists(file.path(calib_dir, "calib_heats_r.mat"))
  calib_press_l   <- file.exists(file.path(calib_dir, "calib_pressures_l.mat"))
  calib_press_r   <- file.exists(file.path(calib_dir, "calib_pressures_r.mat"))
  calib_raw_heat_l  <- file.exists(file.path(calib_dir,
                         sprintf("parameters_sub%s_heat_l_raw.csv", sub_pad)))
  calib_raw_heat_r  <- file.exists(file.path(calib_dir,
                         sprintf("parameters_sub%s_heat_r_raw.csv", sub_pad)))
  # Pressure raw — check which arm is saved
  press_raw_file  <- file.path(calib_dir,
                      sprintf("parameters_sub%s_pressure_raw.csv", sub_pad))
  calib_raw_press_arm <- if (file.exists(press_raw_file)) {
    tryCatch({
      d <- read.csv(press_raw_file, stringsAsFactors = FALSE)
      if (nrow(d) > 0) as.character(d$arm[1]) else "none"
    }, error = function(e) "none")
  } else { "none" }

  # QC flags
  calib_heat_l_ok  <- check_heat_ok(calib_dir, "l")
  calib_heat_r_ok  <- check_heat_ok(calib_dir, "r")
  calib_press_l_ok <- check_pressure_ok(calib_dir, "l")
  calib_press_r_ok <- check_pressure_ok(calib_dir, "r")

  # ── INTERVENTION ───────────────────────────────────────────────────
  int_row <- list()
  for (day in 1:5) {
    sess     <- sprintf("sess-%02d", day)
    sess_dir <- file.path(sub_dir, "intervention", sess)
    pfx      <- sprintf("sub%s", sub_pad)
    pfx_hyph <- sprintf("sub-%s", sub_pad)

    int_row[[paste0("int_vas_mat_",  sess)]] <-
      any_file(sess_dir, sprintf("%s_day-%d_vasdata_*.mat", pfx, day)) |
      any_file(sess_dir, sprintf("%s_day-%d_vasdata_*.mat", pfx_hyph, day)) |
      any_file(sess_dir, sprintf("%s_VAS.mat", pfx))

    int_row[[paste0("int_vas_csv_",  sess)]] <-
      file.exists(file.path(sess_dir,
                             sprintf("%s_%s_vas.csv", sub_id, sess)))

    int_row[[paste0("int_cpar_",     sess)]] <-
      any_file(sess_dir, sprintf("%s_day-%d_cpardata_*.mat", pfx, day)) |
      any_file(sess_dir, sprintf("%s_day-%d_cpardata_*.mat", pfx_hyph, day))

    int_row[[paste0("int_nback_",    sess)]] <-
      any_file(sess_dir, sprintf("%s_day-%d_nbackdata_*.mat", pfx, day)) |
      any_file(sess_dir, sprintf("%s_day-%d_nbackdata_*.mat", pfx_hyph, day))

    int_row[[paste0("int_explog_",   sess)]] <-
      file.exists(file.path(sess_dir, "experiment_log.mat"))

    int_row[[paste0("int_blocksumm_",sess)]] <-
      any_file(sess_dir, sprintf("%s_day-%d_block_summary_*.csv", pfx, day))

    int_row[[paste0("int_triallog_", sess)]] <-
      any_file(sess_dir, sprintf("%s_day-%d_trial_log_table_*.csv", pfx, day))

    int_row[[paste0("int_erg_",      sess)]] <-
      any_file(sess_dir, "*Manual Erg Mode.csv") |
      any_file(sess_dir, "*Manueller ERG-Modus.csv")
  }

  # ── MRI ────────────────────────────────────────────────────────────
  mri_row <- list()
  for (mri_day in 1:2) {
    sess     <- sprintf("sess-%02d", mri_day)
    sess_dir <- file.path(mri_dir, sess)
    pfx      <- sprintf("sub%s", sub_pad)

    mri_row[[paste0("mri_params_",  sess)]] <-
      file.exists(file.path(sess_dir,
                             sprintf("parameters_%s.mat", pfx)))
    mri_row[[paste0("mri_cpar_preexp_", sess)]] <-
      file.exists(file.path(sess_dir,
                             sprintf("%s_CPAR_PreExposure.mat", pfx)))
    mri_row[[paste0("mri_cpar_exp_",    sess)]] <-
      file.exists(file.path(sess_dir,
                             sprintf("%s_CPAR_experiment.mat", pfx)))
    mri_row[[paste0("mri_vas_exp_",     sess)]] <-
      file.exists(file.path(sess_dir,
                             sprintf("%s_VAS_experiment.mat", pfx)))
    mri_row[[paste0("mri_blocks_complete_", sess)]] <-
      count_complete_blocks(sess_dir)
    mri_row[[paste0("mri_physio_",      sess)]] <-
      any_file(sess_dir,
               sprintf("%s_physio_day%d.*", pfx, mri_day))
  }

  # ── QUESTIONNAIRES / BEH ───────────────────────────────────────────
  beh_row <- list()

  # sess-00: day0 questionnaires
  beh_00 <- file.path(beh_dir, "sess-00")
  
  beh_row$beh_BDI     <- any_file(beh_00, sprintf("sub%s_papelopa_day0_BDI.csv",     sub_pad))
  beh_row$beh_PCS_t0  <- any_file(beh_00, sprintf("sub%s_papelopa_day0_PCS.csv",     sub_pad))
  beh_row$beh_PVQA    <- any_file(beh_00, sprintf("sub%s_papelopa_day0_PVQA.csv",    sub_pad))
  beh_row$beh_general <- any_file(beh_00, sprintf("sub%s_papelopa_day0_general.csv", sub_pad))

  # sess-mri-02: PCS repeat
  beh_row$beh_PCS_t1  <- file.exists(file.path(beh_dir, "sess-mri-02",
                                                 "papelopa_day8_PCS.csv"))

  # daily_items per session
  for (day in 1:5) {
    sess <- sprintf("sess-int-%02d", day)
    beh_row[[paste0("daily_items_int_", sprintf("%02d", day))]] <-
      any_file(file.path(beh_dir, sess),
               sprintf("sub%s_day_%d_daily_items_*.csv", sub_pad, day))
  }
  beh_row$daily_items_mri_01 <-
    any_file(file.path(beh_dir, "sess-mri-01"),
             sprintf("sub%s_day_11_daily_items_*.csv", sub_pad))
  beh_row$daily_items_mri_02 <-
    any_file(file.path(beh_dir, "sess-mri-02"),
             sprintf("sub%s_day_12_daily_items_*.csv", sub_pad))

  # ── FTP ────────────────────────────────────────────────────────────
  ftp_present <- length(list.files(ftp_dir)) > 0

  # ── ASSEMBLE ROW ───────────────────────────────────────────────────
  row <- c(
    list(
      sub_id       = sub_id,
      group        = group,
      side_first   = side_first,
      domain_first = domain_first,
      # calibration presence
      calib_heat_l      = calib_heat_l,
      calib_heat_r      = calib_heat_r,
      calib_press_l     = calib_press_l,
      calib_press_r     = calib_press_r,
      calib_raw_heat_l  = calib_raw_heat_l,
      calib_raw_heat_r  = calib_raw_heat_r,
      calib_raw_press_arm = calib_raw_press_arm,
      # calibration QC
      calib_heat_l_ok   = calib_heat_l_ok,
      calib_heat_r_ok   = calib_heat_r_ok,
      calib_press_l_ok  = calib_press_l_ok,
      calib_press_r_ok  = calib_press_r_ok
    ),
    int_row,
    mri_row,
    beh_row,
    list(ftp = ftp_present,
         notes = NA_character_)
  )

  rows[[sub_id]] <- as.data.frame(row, stringsAsFactors = FALSE)
}

log_new <- do.call(rbind, rows)
rownames(log_new) <- NULL

# ── PRESERVE MANUAL EDITS ─────────────────────────────────────────────────────
# If CSV already exists, keep manually edited columns (notes + any _ok columns
# that have been manually overridden)

MANUAL_COLS <- c("notes",
                 "calib_heat_l_ok", "calib_heat_r_ok",
                 "calib_press_l_ok", "calib_press_r_ok")

if (file.exists(OUTPUT_FILE)) {
  log_old <- read.csv(OUTPUT_FILE, stringsAsFactors = FALSE)

  for (col in MANUAL_COLS) {
    if (col %in% names(log_old) && col %in% names(log_new)) {
      # Match by sub_id and restore manual values where they exist
      idx_old <- match(log_new$sub_id, log_old$sub_id)
      manual_vals <- log_old[[col]][idx_old]
      # Only restore where old value is non-NA (manually set)
      has_manual <- !is.na(idx_old) & !is.na(manual_vals)
      log_new[[col]][has_manual] <- manual_vals[has_manual]
    }
  }
  cat("Existing log found — manual edits preserved.\n")
}

# ── WRITE OUTPUT ──────────────────────────────────────────────────────────────
write.csv(log_new, OUTPUT_FILE, row.names = FALSE)

cat(sprintf("\nParticipant log written: %s\n", OUTPUT_FILE))
cat(sprintf("Subjects: %d\n", nrow(log_new)))
cat(sprintf("Columns:  %d\n", ncol(log_new)))

# ── SUMMARY TO CONSOLE ────────────────────────────────────────────────────────
cat("\n=== DATA PRESENCE SUMMARY ===\n")

# Calibration
cat(sprintf("\nCalibration (n with all 4 files): %d\n",
    sum(log_new$calib_heat_l & log_new$calib_heat_r &
        log_new$calib_press_l & log_new$calib_press_r, na.rm = TRUE)))
cat(sprintf("Heat raw CSV (l/r): %d / %d\n",
    sum(log_new$calib_raw_heat_l, na.rm = TRUE),
    sum(log_new$calib_raw_heat_r, na.rm = TRUE)))
cat(sprintf("Pressure raw CSV: %d\n",
    sum(log_new$calib_raw_press_arm != "none", na.rm = TRUE)))
cat(sprintf("Calib QC flags (heat l/r ok): %d / %d\n",
    sum(log_new$calib_heat_l_ok, na.rm = TRUE),
    sum(log_new$calib_heat_r_ok, na.rm = TRUE)))

# Intervention VAS CSVs
cat("\nIntervention VAS CSVs present:\n")
for (day in 1:5) {
  col <- sprintf("int_vas_csv_sess.%02d", day)
  matches <- grep(sprintf("int_vas_csv_sess"), names(log_new), value = TRUE)
  col <- matches[day]
  if (!is.null(col) && col %in% names(log_new))
    cat(sprintf("  sess-%02d: %d subjects\n", day,
                sum(log_new[[col]], na.rm = TRUE)))
}

# MRI blocks
cat("\nMRI complete blocks:\n")
for (mri_day in 1:2) {
  matches <- grep("mri_blocks_complete", names(log_new), value = TRUE)
  col <- if (length(matches) >= mri_day) matches[mri_day] else NULL
  if (!is.null(col))
    cat(sprintf("  sess-%02d: mean=%.1f, range=%d-%d\n", mri_day,
                mean(log_new[[col]], na.rm = TRUE),
                min(log_new[[col]], na.rm = TRUE),
                max(log_new[[col]], na.rm = TRUE)))
}

# Questionnaires
cat(sprintf("\nQuestionnaires (BDI/PCS_t0/PVQA/general): %d/%d/%d/%d\n",
    sum(log_new$beh_BDI,     na.rm = TRUE),
    sum(log_new$beh_PCS_t0,  na.rm = TRUE),
    sum(log_new$beh_PVQA,    na.rm = TRUE),
    sum(log_new$beh_general, na.rm = TRUE)))

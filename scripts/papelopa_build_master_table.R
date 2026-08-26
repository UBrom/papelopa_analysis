# papelopa_build_master_table.R
#
# Assembles all non-MRI intervention data into one analysis-ready data frame.
# Unit of analysis: one row per block per session per subject.
#
# Sources per row:
#   Identity:    sub_id, group, domain, session, block, block_type
#   VAS:         vas_rating (from sub-XXX_sess-xx_vas.csv), vas_z (derived)
#   CPAR:        n_peaks, total_stim_dur, block_onset (from block_summary CSV)
#   Daily items: di_q1..di_q5, di_q1_text (from daily_items CSV)
#   Nback:       nback_hits, nback_false, nback_rt (cognition only; from nbackdata CSV)
#   Exercise:    mean_watts, target_watts, on_target, borg_rating (exercise only)
#   FTP:         ftp_value (from subXXX_FTP.csv)
#
# Output: papelopa_analysis/data/master_table.csv
#
# Run from RStudio with working directory set to the project root
# (parent of papelopa/ and papelopa_analysis/).

library(rprojroot)
library(this.path)
library(dplyr)
library(tidyr)
library(R.matlab)

PROJECT_ROOT <- find_root(is_rstudio_project, path = this.dir())
source(file.path(PROJECT_ROOT, "config.R"))

# ── Configuration ─────────────────────────────────────────────────────────────
SOURCEDATA   <- "C:/Users/bromberg/papelopa/sourcedata"
RAND_TABLE   <- "C:/Users/bromberg/papelopa/mydocs/papelopa_randomization_table_analyses.csv"
OUT_DIR      <- "C:/Users/bromberg/papelopa_analysis/data"
OUT_FILE     <- file.path(OUT_DIR, "master_table.csv")
EXCLUDED_FILE <- file.path(OUT_DIR, "excluded_subjects_table.csv")
# Subjects excluded from all group-level analyses (kept in a separate table
# below rather than dropped outright, in case they're needed for deep-dives).
# EXCLUDED_SUBS is defined in config.R — single source of truth, shared
# with all downstream plotting scripts.

# Protocol constants
N_BLOCKS     <- 16L   # total blocks per session (incl. pre/post)
START_BLOCK  <- 1L    # pre-block index
END_BLOCK    <- 16L   # post-block index
N_SESSIONS   <- 5L

# ── Helpers ───────────────────────────────────────────────────────────────────

# list.files works on /mnt/c/ and C:/ alike
lf <- function(...) list.files(...)

# Safe MAT field accessor using R.matlab dimnames indexing
mat_field <- function(obj, field) {
  tryCatch(obj[[field, 1, 1]], error = function(e) NULL)
}

# Read a .mat file with R.matlab
read_mat_safe <- function(path) {
  tryCatch(readMat(path), error = function(e) {
    message("  Could not read: ", basename(path), " — ", e$message)
    NULL
  })
}

# Within-subject z-score: mean 0, SD 1 per subject, using that subject's own
# non-NA values in x. Returns NA (not Inf/NaN) when a subject has fewer than
# 2 valid values or zero variance, since a z-score is undefined/unstable then.
zscore_safe <- function(x) {
  n_valid <- sum(!is.na(x))
  s <- sd(x, na.rm = TRUE)
  if (n_valid < 2 || is.na(s) || s == 0) return(rep(NA_real_, length(x)))
  (x - mean(x, na.rm = TRUE)) / s
}

if (!dir.exists(OUT_DIR)) dir.create(OUT_DIR, recursive = TRUE)

# ── Randomization table ───────────────────────────────────────────────────────
rand <- read.csv2(RAND_TABLE, stringsAsFactors = FALSE) |>
  rename_with(tolower) |>
  mutate(subid = as.integer(subid))

# ── Main loop ─────────────────────────────────────────────────────────────────
all_rows      <- list()
excluded_rows <- list()

sub_dirs <- lf(SOURCEDATA, pattern = "^sub-\\d+$", full.names = TRUE)

for (sub_dir in sub_dirs) {

  sub_id  <- basename(sub_dir)                                    # sub-019
  sub_num <- as.integer(gsub("sub-0*", "", sub_id))              # 19
  sub_pad <- sprintf("%03d", sub_num)                             # 019

  # Group info
  rand_row <- filter(rand, subid == sub_num)
  if (nrow(rand_row) == 0) {
    message("No randomization entry for ", sub_id, " — skipping")
    next
  }
  group  <- rand_row$group
  domain <- rand_row$domain

  message("Processing ", sub_id, " [", group, " | ", domain, "]")

  # ── FTP ───────────────────────────────────────────────────────────────────
  ftp_value      <- NA_real_
  ftp_zone       <- NA_real_
  ftp_files_csv  <- lf(file.path(sub_dir, "FTP"),
                       pattern = paste0(sub_pad, "_FTP\\.csv"))
  if (length(ftp_files_csv) > 0) {
    ftp_df    <- read.csv(file.path(sub_dir, "FTP", ftp_files_csv[1]))
    ftp_value <- ftp_df$ftp[1]
    ftp_zone  <- ftp_df$ftp_zone[1]
  } else {
    message("  No FTP file found")
  }


  # ── Loop over sessions ────────────────────────────────────────────────────
  for (sess in seq_len(N_SESSIONS)) {

    sess_label <- sprintf("sess-%02d", sess)
    sess_dir   <- file.path(sub_dir, "intervention", sess_label)

    if (!dir.exists(sess_dir)) {
      message("  Missing session folder: ", sess_label)
      next
    }

    # ── block_summary CSV ───────────────────────────────────────────────────
    bs_files <- lf(sess_dir,
                   pattern = sprintf("sub%s_day-%d_block_summary_.*\\.csv", sub_pad, sess))
    bs <- NULL
    if (length(bs_files) > 0) {
      bs <- read.csv(file.path(sess_dir, bs_files[1]))

      # debugging
      message("  bs cols: ", paste(names(bs), collapse=", "))



    } else {
      message("  No block_summary: ", sess_label)
    }

    # ── VAS ratings from CSV ─────────────────────────────────────────────────
    vas_ratings <- rep(NA_real_, N_BLOCKS)
    vas_csv_files <- lf(sess_dir,
                        pattern = sprintf("sub-%s_sess-%02d_vas\\.csv", sub_pad, sess))
    if (length(vas_csv_files) > 0) {
      vas_csv <- read.csv(file.path(sess_dir, vas_csv_files[1]))
      for (i in seq_len(nrow(vas_csv))) {
        blk_idx <- vas_csv$block[i]
        if (blk_idx >= 1 && blk_idx <= N_BLOCKS) {
          vas_ratings[blk_idx] <- vas_csv$vas[i]
        }
      }
    } else {
      message("  No VAS CSV: ", sess_label)
    }

    # ── Daily items CSV ──────────────────────────────────────────────────────
    di_vals <- list(di_q1 = NA_real_, di_q2 = NA_real_, di_q3 = NA_real_,
                    di_q4 = NA_real_, di_q5 = NA_real_)
    di_text <- NA_character_
    di_files <- lf(file.path(sub_dir, "beh", sprintf("sess-int-%02d", sess)),
                   pattern = sprintf("sub%s_day_%d_daily_items_.*\\.csv", sub_pad, sess))
    if (length(di_files) > 0) {
      di_path <- file.path(sub_dir, "beh", sprintf("sess-int-%02d", sess), di_files[1])
      di_raw  <- read.csv2(di_path, stringsAsFactors = FALSE)  # semicolon separated
      # Columns: Frage, Antwort (and optionally Freitext)
      for (q in 1:5) {
        row_q <- filter(di_raw, Frage == q)
        if (nrow(row_q) > 0) {
          di_vals[paste0("di_q", q)] <- as.numeric(row_q$Antwort[1])
          if (q == 1 && !is.na(di_vals["di_q1"]) && di_vals["di_q1"] > 1) {
            if ("Freitext" %in% names(row_q)) di_text <- row_q$Freitext[1]
          }
        }
      }
    }

    # ── Nback (cognition only) ────────────────────────────────────────────────
    nback_by_block <- NULL
    if (group == "cognition") {

      nb_files <- lf(sess_dir,
                     pattern = sprintf("sub%s_day-%d_nbackdata_.*\\.csv", sub_pad, sess))
      if (length(nb_files) > 0) {
        nb <- read.csv(file.path(sess_dir, nb_files[length(nb_files)]),
                       stringsAsFactors = FALSE)
        nback_by_block <- nb |>
          group_by(Block) |>
          summarise(
            nback_hits  = sum(Hit,   na.rm = TRUE) / sum(Target == 1, na.rm = TRUE),
            nback_false = sum(False, na.rm = TRUE) / sum(Target == 0, na.rm = TRUE),
            nback_rt    = mean(rt,   na.rm = TRUE),
            .groups     = "drop"
          ) |>
          rename(block = Block)

      } else {

        message("  No nback CSV: ", sess_label, " (run export_nback_to_csv.m first)")
      }
    }

    # ── Exercise power + BORG (exercise only) ────────────────────────────────
    power_by_block <- NULL
    borg_rating    <- NA_real_
    if (group == "exercise") {
      ex_files <- lf(sess_dir,
                     pattern = sprintf("sub%s_day-%d_exercise\\.csv", sub_pad, sess))
      if (length(ex_files) > 0) {
        ex <- read.csv(file.path(sess_dir, ex_files[1]))
        power_by_block <- ex |> select(block, mean_watts, target_watts, on_target)
        borg_rating    <- ex$borg_rating[1]
      } else {
        message("  No exercise CSV: ", sess_label, " (run export_exercise_to_csv.m first)")
      }
    }

    # ── Assemble rows for this session ────────────────────────────────────────

    # debugging line:
    message("  vas_ratings length: ", length(vas_ratings))



    for (blk in seq_len(N_BLOCKS)) {

      block_type <- if (blk == START_BLOCK) "pre" else
        if (blk == END_BLOCK)   "post" else "active"

      # CPAR block summary
      n_stimuli      <- NA_real_
      total_stim_dur <- NA_real_
      block_onset    <- NA_real_
      if (!is.null(bs)) {
        bs_row <- bs[bs$block == blk, ]
        if (nrow(bs_row) == 1) {
          n_stimuli      <- if ("n_stimuli" %in% names(bs_row)) bs_row$n_stimuli else
            if ("n_peaks"   %in% names(bs_row)) bs_row$n_peaks   else NA_real_
          total_stim_dur <- bs_row$total_stim_dur
          block_onset    <- bs_row$block_onset
        }
      }


      # Nback for this block
      nback_hits  <- NA_real_
      nback_false <- NA_real_
      nback_rt    <- NA_real_
      if (!is.null(nback_by_block)) {
        nb_row <- filter(nback_by_block, block == blk)
        if (nrow(nb_row) > 0) {
          nback_hits  <- nb_row$nback_hits[1]
          nback_false <- nb_row$nback_false[1]
          nback_rt    <- nb_row$nback_rt[1]
        }
      }

      # Power for this block
      mean_watts   <- NA_real_
      target_w     <- NA_real_
      on_target    <- NA
      if (!is.null(power_by_block)) {
        pw_row <- filter(power_by_block, block == blk)
        if (nrow(pw_row) > 0) {
          mean_watts <- pw_row$mean_watts[1]
          target_w   <- pw_row$target_watts[1]
          on_target  <- pw_row$on_target[1]
        }
      }


      row <- data.frame(
        sub_id         = sub_id,
        group          = group,
        domain_first   = domain,
        session        = as.integer(sess),
        block          = as.integer(blk),
        block_type     = block_type,
        vas_rating     = as.numeric(vas_ratings[blk]),

        # n_peaks        = as.numeric(n_peaks),
        n_stimuli      = as.numeric(n_stimuli),

        total_stim_dur = as.numeric(total_stim_dur),
        block_onset    = as.numeric(block_onset),
        di_q1          = as.numeric(di_vals[["di_q1"]]),
        di_q2          = as.numeric(di_vals[["di_q2"]]),
        di_q3          = as.numeric(di_vals[["di_q3"]]),
        di_q4          = as.numeric(di_vals[["di_q4"]]),
        di_q5          = as.numeric(di_vals[["di_q5"]]),
        di_q1_text     = as.character(di_text),
        nback_hits     = as.numeric(nback_hits),
        nback_false    = as.numeric(nback_false),
        nback_rt       = as.numeric(nback_rt),
        mean_watts     = as.numeric(mean_watts),
        target_watts   = as.numeric(target_w),
        on_target      = as.logical(on_target),
        borg_rating    = as.numeric(borg_rating),
        ftp_value      = as.numeric(ftp_value),
        ftp_zone       = as.numeric(ftp_zone),
        stringsAsFactors = FALSE
      )

      if (sub_num %in% EXCLUDED_SUBS) {
        excluded_rows[[length(excluded_rows) + 1]] <- row
      } else {
        all_rows[[length(all_rows) + 1]] <- row
      }
    }
  }
}

# ── Write output ──────────────────────────────────────────────────────────────
master   <- bind_rows(all_rows)
excluded <- bind_rows(excluded_rows)

# ============================================================================
# Apply missing data rules
# ============================================================================
# Load missing data rules (sub, session, block, data_type, reason)
MISSING_DATA_RULES_PATH <- file.path(PROJECT_ROOT, "config", "missing_data_rules.csv")
if (file.exists(MISSING_DATA_RULES_PATH)) {

  # missing_data_rules <- vroom(MISSING_DATA_RULES_PATH, delim = ",", col_types = "ccccc")
  missing_data_rules <- read.csv(MISSING_DATA_RULES_PATH, colClasses = "character")

  # Apply each rule to both master and excluded tables
  for (table_name in c("master", "excluded")) {
    tbl <- if (table_name == "master") master else excluded

    if (nrow(tbl) == 0) next  # Skip if table is empty

    for (i in seq_len(nrow(missing_data_rules))) {
      rule <- missing_data_rules[i, ]
      sub <- rule$sub
      sess <- rule$session
      block_spec <- rule$block
      data_col <- rule$data_type

      # Check if column exists
      if (!data_col %in% names(tbl)) {
        warning(sprintf("Column '%s' not found in %s table for rule: %s %s",
                        data_col, table_name, sub, sess))
        next
      }

      # Build filter: sub_id and session always match
      mask <- tbl$sub_id == sub & tbl$session == sess

      # Add block filter if not "all"
      if (block_spec != "all") {
        block_nums <- as.numeric(strsplit(block_spec, ",")[[1]])
        mask <- mask & tbl$block %in% block_nums
      }

      # Set the column to NA where mask is TRUE
      tbl[[data_col]][mask] <- NA_real_
    }

    # Update the table
    if (table_name == "master") master <- tbl else excluded <- tbl
  }
} else {
  warning(sprintf("Missing data rules file not found: %s", MISSING_DATA_RULES_PATH))
}

# ============================================================================
# Within-subject z-scored VAS
# ============================================================================
# vas_z standardizes each subject's OWN vas_rating values to mean 0, SD 1,
# using every non-NA rating that subject has in this table (all sessions,
# all block types — pre, active, post — pooled). This corrects for
# between-subject differences in how the 0-100 VAS scale gets used (some
# subjects rate consistently higher/lower, or use a narrower/wider range,
# than others), so relative changes become comparable across subjects and
# groups. It is computed once, here, so every downstream script (group- and
# individual-level) reads the same z-scores rather than each recomputing its
# own basis. Applied after the missing-data rules above, so masked-out
# values never contribute to a subject's mean/SD.
master <- master |>
  group_by(sub_id) |>
  mutate(vas_z = zscore_safe(vas_rating)) |>
  ungroup()

if (nrow(excluded) > 0) {
  excluded <- excluded |>
    group_by(sub_id) |>
    mutate(vas_z = zscore_safe(vas_rating)) |>
    ungroup()
}

# ============================================================================
# Within-subject baseline-centered VAS
# ============================================================================
# vas_bc expresses each rating as an offset from that subject's own first
# pre-block rating (session 1, block 1 = START_BLOCK) — collected before any
# active-block/intervention exposure. Unlike vas_z above (pooled mean/SD
# across ALL of a subject's ratings, including the very active/post blocks
# under comparison), vas_bc uses a single, fixed, pre-treatment reference, so
# a real intervention effect can't leak into the normalization itself. Stays
# in raw VAS points: vas_bc = 0 means "same as this subject's first
# pre-rating"; negative = lower, positive = higher. NA throughout for any
# subject whose own session-1/block-1 rating is itself missing.

# vas_bc anchors to each subject's EARLIEST available pre-block rating, not
# hardcoded session 1 — so a subject whose session-01 appointment never took
# place (not lost data, genuinely not conducted) still gets a correct,
# non-fabricated baseline: their actual first exposure, whichever session
# it fell on. vas_baseline_session records which session that was, so it's
# visible (not silent) when a subject's reference point isn't session 1.
add_baseline_centered <- function(df) {
  baseline <- df |>
    filter(block == START_BLOCK, !is.na(vas_rating)) |>
    arrange(sub_id, session) |>
    group_by(sub_id) |>
    slice(1) |>
    ungroup() |>
    select(sub_id, vas_baseline = vas_rating, vas_baseline_session = session)
  
  df |>
    left_join(baseline, by = "sub_id") |>
    mutate(vas_bc = vas_rating - vas_baseline) |>
    select(-vas_baseline)
}

master <- add_baseline_centered(master)
if (nrow(excluded) > 0) {
  excluded <- add_baseline_centered(excluded)
}


# if you ever want to test or plot by exposure count rather than calendar day
# dense_rank(session) gives everyone else 1,2,3,4,5 unchanged, and gives 
# sub-013/026 1,2,3,4 for their sessions 2–5 — a clean "how many times has this 
# subject been through the protocol" variable, independent of calendar slot.
master <- master |>
  group_by(sub_id) |>
  mutate(exposure_num = dense_rank(session)) |>
  ungroup()

#-------------------------------------------------------------------------------
# Reorder columns cleanly (same layout for both tables)
col_order <- c("sub_id", "group", "domain_first", "session", "block", "block_type",
               "vas_rating", "vas_z", "vas_bc", "vas_baseline_session",
               "n_stimuli", "total_stim_dur", "block_onset",
               "di_q1", "di_q2", "di_q3", "di_q4", "di_q5", "di_q1_text",
               "nback_hits", "nback_false", "nback_rt",
               "mean_watts", "target_watts", "on_target", "borg_rating",
               "ftp_value", "ftp_zone")
master <- master |> select(all_of(col_order))
write.csv(master, OUT_FILE, row.names = FALSE)
message("\nMaster table written: ", nrow(master), " rows × ", ncol(master),
        " columns\n→ ", OUT_FILE)
if (nrow(excluded) > 0) {
  excluded <- excluded |> select(all_of(col_order))
  write.csv(excluded, EXCLUDED_FILE, row.names = FALSE)
  message("Excluded-subjects table written: ", nrow(excluded), " rows (",
          length(unique(excluded$sub_id)), " subjects) → ", EXCLUDED_FILE)
}

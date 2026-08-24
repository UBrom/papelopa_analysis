# papelopa_plot_indiv_exercise_hr.R
#
# Plots HR from a GoldenCheetah Manual Erg Mode CSV, with rating breaks
# shaded using block timing from the MATLAB block_summary CSV.
#
# The time offset between GoldenCheetah and MATLAB is computed automatically
# from the timestamps embedded in their filenames:
#   GoldenCheetah : YYYY_MM_DD_HH_MM_SS_Manual Erg Mode.csv
#   MATLAB        : subXXX_day-X_block_summary_YYYYMMDD_HHMMSS.csv
#
# One PNG per subject saved as sub-XXX_sess-XX_exercise_hr.png in FTP/.
# All selected subjects are plotted against the same session.
#
# Usage: source in RStudio (prompts for subject IDs, then a session ID), or
# run from a batch wrapper that sets SKIP_INDIV_PROMPT <- TRUE, SELECTED_SUBS,
# and SELECTED_SESS before sourcing. See R/papelopa_subject_selection_helpers.R.

library(ggplot2)
library(dplyr)
library(rprojroot)
library(this.path)

# ── Configuration ─────────────────────────────────────────────────────────────
PROJECT_ROOT <- find_root(is_rstudio_project, path = this.dir())
source(file.path(PROJECT_ROOT, "config.R"))
source(file.path(PROJECT_ROOT, "R", "papelopa_subject_selection_helpers.R"))

GC_COL_NAMES <- c(
  "secs", "cad", "hr", "km", "kph", "nm", "watts",
  "alt", "lon", "lat", "headwind", "slope", "temp", "interval",
  "lrbalance", "lte", "rte", "lps", "rps", "smo2", "thb",
  "o2hb", "hhb", "target", "rppb", "rppe", "rpppb", "rpppe",
  "lppb", "lppe", "lpppb", "lpppe", "extra"
)

COL_HR_RAW    <- "#C0392B"
COL_HR_SMOOTH <- "#922B21"
COL_BREAK     <- "#AED6F1"
COL_BLOCK_LBL <- "#1A5276"


# ── HELPERS ───────────────────────────────────────────────────────────────────

#' 10-second centered rolling mean
roll_mean <- function(x, n = 10) {
  stats::filter(x, rep(1 / n, n), sides = 2) |> as.numeric()
}

#' Parse "YYYY_MM_DD_HH_MM_SS" from the start of a GoldenCheetah filename,
#' return seconds-since-midnight.
parse_gc_time <- function(gc_file) {
  ts_str <- regmatches(gc_file,
              regexpr("^\\d{4}_\\d{2}_\\d{2}_\\d{2}_\\d{2}_\\d{2}", gc_file))
  if (length(ts_str) == 0) stop("Cannot parse timestamp from GC filename: ", gc_file)
  parts <- as.integer(strsplit(ts_str, "_")[[1]])   # Y M D H M S
  list(secs = parts[4] * 3600 + parts[5] * 60 + parts[6],
       hms  = sprintf("%02d:%02d:%02d", parts[4], parts[5], parts[6]))
}

#' Parse "YYYYMMDD_HHMMSS" out of a MATLAB block_summary filename, return
#' seconds-since-midnight.
parse_matlab_time <- function(bs_file) {
  ts_str <- regmatches(bs_file, regexpr("\\d{8}_\\d{6}", bs_file))
  if (length(ts_str) == 0) stop("Cannot parse timestamp from block_summary filename: ", bs_file)
  hms <- strsplit(ts_str, "_")[[1]][2]
  h <- as.integer(substr(hms, 1, 2)); m <- as.integer(substr(hms, 3, 4)); s <- as.integer(substr(hms, 5, 6))
  list(secs = h * 3600 + m * 60 + s, hms = sprintf("%02d:%02d:%02d", h, m, s))
}


# ── PLOT ──────────────────────────────────────────────────────────────────────

#' Build and save the exercise-HR plot for one subject/session.
#' Throws (via stop()) on any condition that should skip this subject —
#' caller wraps this in tryCatch().
plot_exercise_hr <- function(sub_id, sess_id) {

  sub_id_nohyphen <- gsub("-", "", sub_id)          # sub015
  sess_num        <- gsub("sess-0*", "", sess_id)   # 5 (strip leading zeros)

  intervention_dir <- file.path(SOURCEDATA_DIR, sub_id, "intervention", sess_id)
  contents <- tryCatch(list.files(intervention_dir), error = function(e) character(0))
  if (length(contents) == 0) stop("intervention folder not found or empty: ", intervention_dir)

  # ── Find GoldenCheetah file ──────────────────────────────────────────────
  gc_files <- grep("Manual Erg Mode\\.csv$", contents, value = TRUE)
  if (length(gc_files) == 0) stop("No 'Manual Erg Mode.csv' found in: ", intervention_dir)
  if (length(gc_files) > 1) {
    message("Multiple Manual Erg Mode files — using most recent: ", gc_files[length(gc_files)])
  }
  gc_file <- gc_files[length(gc_files)]
  gc_path <- file.path(intervention_dir, gc_file)

  # ── Find MATLAB block_summary file ──────────────────────────────────────
  bs_pattern <- sprintf("%s_day-%s_block_summary_", sub_id_nohyphen, sess_num)
  bs_files   <- grep(bs_pattern, contents, value = TRUE, fixed = TRUE)
  if (length(bs_files) > 1) {
    message("Multiple block_summary files — using most recent: ", bs_files[length(bs_files)])
  }
  if (length(bs_files) == 0) stop("No block_summary CSV found in: ", intervention_dir)
  bs_file <- bs_files[length(bs_files)]
  bs_path <- file.path(intervention_dir, bs_file)

  # ── Read GoldenCheetah CSV ───────────────────────────────────────────────
  gc <- read.csv(gc_path, header = FALSE, skip = 1,
                 col.names = GC_COL_NAMES, fill = TRUE) |>
    mutate(
      secs  = as.numeric(secs),
      hr    = as.numeric(hr),
      watts = as.numeric(watts),
      cad   = as.numeric(cad),
      min   = secs / 60
    ) |>
    filter(hr > 0)   # drop rows with no HR signal

  if (nrow(gc) == 0) stop("No valid HR data found (all values = 0)")

  # ── Time alignment ───────────────────────────────────────────────────────
  gc_time <- parse_gc_time(gc_file)
  ml_time <- parse_matlab_time(bs_file)
  offset_secs <- gc_time$secs - ml_time$secs   # GC time - MATLAB time
  message(sprintf("GC start: %s | MATLAB start: %s | Offset: %+d s",
                  gc_time$hms, ml_time$hms, offset_secs))

  # ── Read MATLAB block summary ────────────────────────────────────────────
  bs <- read.csv(bs_path) |>
    mutate(
      block_onset_gc   = block_onset   - offset_secs,
      last_stim_off_gc = last_stim_off - offset_secs
    )

  # Rating breaks: gap between last_stim_off of block N and block_onset of block N+1
  breaks <- data.frame(
    xmin = bs$last_stim_off_gc[-nrow(bs)],
    xmax = bs$block_onset_gc[-1]
  ) |> filter(xmax > xmin)

  gc <- gc |> mutate(hr_smooth = roll_mean(hr, 10))

  # ── Axis limits ───────────────────────────────────────────────────────────
  x_max <- max(gc$secs, na.rm = TRUE)
  y_max <- max(gc$hr, na.rm = TRUE) * 1.12

  # ── Block labels (midpoint of each block in GC time) ────────────────────
  block_labels <- bs |>
    mutate(mid_gc = (block_onset_gc + last_stim_off_gc) / 2) |>
    select(block, mid_gc, block_onset_gc, last_stim_off_gc)

  # ── Plot ──────────────────────────────────────────────────────────────────
  p <- ggplot(gc, aes(x = secs)) +

    # Rating break shading
    geom_rect(
      data = breaks,
      aes(xmin = xmin, xmax = xmax, ymin = 0, ymax = Inf),
      fill = COL_BREAK, alpha = 0.45, inherit.aes = FALSE
    ) +

    # Block number labels along top
    geom_text(
      data = block_labels,
      aes(x = mid_gc, y = y_max * 0.97, label = block),
      size = 3, colour = COL_BLOCK_LBL, fontface = "bold", inherit.aes = FALSE
    ) +

    # Raw HR (faint)
    geom_line(aes(y = hr), colour = COL_HR_RAW, alpha = 0.25, linewidth = 0.4) +

    # Smoothed HR
    geom_line(aes(y = hr_smooth), colour = COL_HR_SMOOTH,
              linewidth = 0.9, na.rm = TRUE) +

    scale_x_continuous(
      name   = "Time in GoldenCheetah recording (s)",
      breaks = seq(0, ceiling(x_max / 300) * 300, by = 300),
      expand = expansion(mult = c(0.01, 0.02))
    ) +
    scale_y_continuous(
      name   = "Heart rate (bpm)",
      limits = c(0, y_max),
      expand = expansion(mult = c(0, 0))
    ) +

    # Legend annotations
    annotate("segment",
             x = x_max * 0.65, xend = x_max * 0.68,
             y = y_max * 0.88, yend = y_max * 0.88,
             colour = COL_HR_SMOOTH, linewidth = 1) +
    annotate("text", x = x_max * 0.69, y = y_max * 0.88,
             label = "Heart rate (10s avg)", hjust = 0, size = 3, colour = COL_HR_SMOOTH) +
    annotate("rect",
             xmin = x_max * 0.65, xmax = x_max * 0.68,
             ymin = y_max * 0.80, ymax = y_max * 0.84,
             fill = COL_BREAK, alpha = 0.6) +
    annotate("text", x = x_max * 0.69, y = y_max * 0.82,
             label = "Rating break", hjust = 0, size = 3, colour = COL_BLOCK_LBL) +

    labs(
      title    = paste0(sub_id, " — ", sess_id, "  exercise session (HR)"),
      subtitle = sprintf("GoldenCheetah offset: %+d s relative to MATLAB  |  %d blocks  |  numbers = block index",
                         offset_secs, nrow(bs))
    ) +

    theme_minimal(base_size = 12) +
    theme(
      plot.title         = element_text(face = "bold", size = 13),
      plot.subtitle      = element_text(size = 10, colour = "grey20"),
      panel.grid.minor   = element_blank(),
      panel.grid.major.x = element_line(colour = "grey90"),
      panel.grid.major.y = element_line(colour = "grey90"),
      axis.title         = element_text(size = 10),
      plot.margin        = margin(12, 16, 10, 10)
    )

  out_file <- file.path(EXERCISE_HR_PLOTS_DIR, paste0(sub_id, "_", sess_id, "_exercise_hr.png"))
  ggsave(out_file, plot = p, width = 12, height = 4, dpi = 150)
  out_file
}


# ── SUBJECT SELECTION ─────────────────────────────────────────────────────────

available_subs <- list.files(SOURCEDATA_DIR, pattern = "^sub-\\d+$")
selected_subs  <- select_subjects(available_subs)


# ── SESSION SELECTION ─────────────────────────────────────────────────────────
# One session applies to all selected subjects (this plot is per-session).

if (exists("SKIP_INDIV_PROMPT") && isTRUE(SKIP_INDIV_PROMPT)) {
  if (!exists("SELECTED_SESS")) stop("SKIP_INDIV_PROMPT is TRUE but SELECTED_SESS is not set.")
  sess_id <- SELECTED_SESS
} else if (interactive()) {
  sess_input <- trimws(readline("Session ID (e.g. 01 or sess-01) [Enter for sess-01]: "))
  sess_id <- if (!nzchar(sess_input)) {
    "sess-01"
  } else if (grepl("^sess-", sess_input)) {
    sess_input
  } else {
    paste0("sess-", formatC(as.integer(sess_input), width = 2, flag = "0"))
  }
} else {
  stop("Running non-interactively with no session selected.\n",
       "Set SKIP_INDIV_PROMPT <- TRUE and SELECTED_SESS before sourcing this script.")
}


# ── MAIN LOOP ─────────────────────────────────────────────────────────────────

processed <- c()
skipped   <- list()

for (sub_id in selected_subs) {
  result <- tryCatch(
    plot_exercise_hr(sub_id, sess_id),
    error = function(e) {
      skipped[[sub_id]] <<- conditionMessage(e)
      NULL
    }
  )

  if (!is.null(result)) {
    processed <- c(processed, sub_id)
    cat(sprintf("  ✓  %s — %s\n", sub_id, result))
  } else {
    cat(sprintf("  ✗  %s — %s\n", sub_id, skipped[[sub_id]]))
  }
}

cat(sprintf("\nDone. Plotted %d subjects, skipped %d.\n",
            length(processed), length(skipped)))
if (length(skipped) > 0) {
  cat("Skipped:\n")
  for (nm in names(skipped)) cat(sprintf("  %s: %s\n", nm, skipped[[nm]]))
}

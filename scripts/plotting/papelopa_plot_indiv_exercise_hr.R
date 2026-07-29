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
# Output: sub-XXX_sess-XX_exercise_hr.png saved in the FTP/ folder
#
# Usage: set sub_id and sess_id below, then source in RStudio.

library(ggplot2)
library(dplyr)
library(rprojroot)
library(this.path)

# ── Configuration ─────────────────────────────────────────────────────────────
PROJECT_ROOT <- find_root(is_rstudio_project, path = this.dir())
source(file.path(PROJECT_ROOT, "config.R"))

if (!exists("SKIP_INDIV_PROMPT") || !SKIP_INDIV_PROMPT) {
  # Interactive prompt (your existing code)
  SELECTED_SUB <- readline(prompt = "Enter subject ID (e.g., 001): ")
  SELECTED_SUB <- sprintf("%03d", as.numeric(SELECTED_SUB))
}

# If called from batch wrapper, filter to only the selected subject
if (exists("SKIP_INDIV_PROMPT") && SKIP_INDIV_PROMPT) {
  sub_id_prefix <- paste0("sub-", SELECTED_SUB)
}

# ── SUBJECT SELECTION ─────────────────────────────────────────────────────────
# If called from batch wrapper, use SELECTED_SUB; otherwise prompt interactively
if (exists("SKIP_INDIV_PROMPT") && SKIP_INDIV_PROMPT) {
  # Batch mode: SELECTED_SUB and SELECTED_SESS already set by wrapper
  sub_id <- paste0("sub-", SELECTED_SUB)
  sess_id <- SELECTED_SESS
} else if (interactive()) {
  # Interactive mode: prompt for both
  sub_input <- trimws(readline("Subject ID (e.g. 015 or sub-015): "))
  if (!nzchar(sub_input)) stop("Subject ID required.")
  sub_id <- if (grepl("^sub-", sub_input)) sub_input else paste0("sub-", sub_input)
  
  sess_input <- trimws(readline("Session ID (e.g. 01 or sess-01) [Enter for sess-01]: "))
  sess_id <- if (!nzchar(sess_input)) {
    "sess-01"
  } else if (grepl("^sess-", sess_input)) {
    sess_input
  } else {
    paste0("sess-", formatC(as.integer(sess_input), width = 2, flag = "0"))
  }
} else {
  stop("Subject ID required.")
}

if (!sub_id %in% list.files(SOURCEDATA_DIR)) {
  stop("Subject not found in ", SOURCEDATA_DIR, ": ", sub_id)
}
# ── Resolve directories ────────────────────────────────────────────────────────
sub_id_nohyphen  <- gsub("-", "", sub_id)           # sub015
sess_num         <- gsub("sess-0*", "", sess_id)    # 5  (strip leading zeros)

intervention_dir <- file.path(SOURCEDATA_DIR, sub_id, "intervention", sess_id)

intervention_contents <- tryCatch(list.files(intervention_dir), error = function(e) character(0))
beh_contents <- tryCatch(list.files(intervention_dir), error = function(e) character(0))

if (length(intervention_contents) == 0) stop("intervention folder not found or empty: ", intervention_dir)

# ── Find GoldenCheetah file ────────────────────────────────────────────────────
gc_files <- grep("Manual Erg Mode\\.csv$", intervention_contents, value = TRUE)
if (length(gc_files) == 0) stop("No 'Manual Erg Mode.csv' found in: ", intervention_dir)
if (length(gc_files) > 1) {
  message("Multiple Manual Erg Mode files — using most recent: ", gc_files[length(gc_files)])
}
gc_file <- gc_files[length(gc_files)]
gc_path <- file.path(intervention_dir, gc_file)

# ── Find MATLAB block_summary file ────────────────────────────────────────────
day_tag     <- sprintf("day-%s", sess_num)
bs_pattern  <- sprintf("%s_%s_block_summary_", sub_id_nohyphen, day_tag)
bs_files    <- grep(bs_pattern, beh_contents, value = TRUE, fixed = TRUE)
if (length(bs_files) > 1) {
  message("Multiple block_summary files — using most recent: ", bs_files[length(bs_files)])
}
bs_file <- if (length(bs_files) > 0) bs_files[length(bs_files)] else ""
bs_path <- file.path(intervention_dir, bs_file)

# ── Read GoldenCheetah CSV ─────────────────────────────────────────────────────
col_names <- c(
  "secs", "cad", "hr", "km", "kph", "nm", "watts",
  "alt", "lon", "lat", "headwind", "slope", "temp", "interval",
  "lrbalance", "lte", "rte", "lps", "rps", "smo2", "thb",
  "o2hb", "hhb", "target", "rppb", "rppe", "rpppb", "rpppe",
  "lppb", "lppe", "lpppb", "lpppe", "extra"
)

gc <- read.csv(gc_path, header = FALSE, skip = 1,
               col.names = col_names, fill = TRUE) |>
  mutate(
    secs  = as.numeric(secs),
    hr    = as.numeric(hr),
    watts = as.numeric(watts),
    cad   = as.numeric(cad),
    min   = secs / 60
  ) |>
  filter(hr > 0)   # drop rows with no HR signal

if (nrow(gc) == 0) {
  message(sprintf("⚠ No valid HR data found (all values = 0). Skipping plot for %s", sess_id))
} else if (!file.exists(bs_path)) {
  message(sprintf("⚠ No block_summary CSV found in: %s. Skipping plot for %s", intervention_dir, sess_id))
} else {
  
  # ── Parse timestamps from filenames ───────────────────────────────────────────
  # GoldenCheetah: "2026_04_29_12_38_07_Manual Erg Mode.csv"
  gc_ts_str <- regmatches(gc_file,
                 regexpr("^\\d{4}_\\d{2}_\\d{2}_\\d{2}_\\d{2}_\\d{2}", gc_file))
  if (length(gc_ts_str) == 0) stop("Cannot parse timestamp from GC filename: ", gc_file)
  gc_parts <- as.integer(strsplit(gc_ts_str, "_")[[1]])  # Y M D H M S
  gc_time  <- gc_parts[4] * 3600 + gc_parts[5] * 60 + gc_parts[6]
  
  # MATLAB block_summary: "sub015_day-5_block_summary_20260429_123546.csv"
  ml_ts_str <- regmatches(bs_file,
                 regexpr("\\d{8}_\\d{6}", bs_file))
  if (length(ml_ts_str) == 0) stop("Cannot parse timestamp from block_summary filename: ", bs_file)
  ml_parts <- strsplit(ml_ts_str, "_")[[1]]              # YYYYMMDD, HHMMSS
  ml_hms   <- ml_parts[2]
  ml_time  <- as.integer(substr(ml_hms, 1, 2)) * 3600 +
              as.integer(substr(ml_hms, 3, 4)) * 60 +
              as.integer(substr(ml_hms, 5, 6))
  
  # Offset: GC time - MATLAB time (seconds)
  # Block times in MATLAB + offset = time in GoldenCheetah seconds
  offset_secs <- gc_time - ml_time
  message(sprintf("GC start: %02d:%02d:%02d | MATLAB start: %02d:%02d:%02d | Offset: %+d s",
                  gc_parts[4], gc_parts[5], gc_parts[6],
                  as.integer(substr(ml_hms,1,2)), as.integer(substr(ml_hms,3,4)), as.integer(substr(ml_hms,5,6)),
                  offset_secs))

  # ── Read MATLAB block summary ──────────────────────────────────────────────────
  bs <- read.csv(bs_path) |>
    mutate(
      # Convert MATLAB times to GoldenCheetah seconds
      block_onset_gc   = block_onset   - offset_secs,
      last_stim_off_gc = last_stim_off - offset_secs
    )

  # Rating breaks: gap between last_stim_off of block N and block_onset of block N+1
  breaks <- data.frame(
    xmin = bs$last_stim_off_gc[-nrow(bs)],
    xmax = bs$block_onset_gc[-1]
  ) |> filter(xmax > xmin)

  # ── Smooth HR (10-second rolling mean) ────────────────────────────────────────
  roll_mean <- function(x, n = 10) {
    stats::filter(x, rep(1 / n, n), sides = 2) |> as.numeric()
  }
  gc <- gc |> mutate(hr_smooth = roll_mean(hr, 10))

  # ── Axis limits ────────────────────────────────────────────────────────────────
  x_min <- 0
  x_max <- max(gc$secs, na.rm = TRUE)
  y_max <- max(gc$hr, na.rm = TRUE) * 1.12

  # ── Colours ───────────────────────────────────────────────────────────────────
  col_hr_raw    <- "#C0392B"
  col_hr_smooth <- "#922B21"
  col_break     <- "#AED6F1"
  col_block_lbl <- "#1A5276"

  # ── Block labels (midpoint of each block in GC time) ──────────────────────────
  block_labels <- bs |>
    mutate(mid_gc = (block_onset_gc + last_stim_off_gc) / 2) |>
    select(block, mid_gc, block_onset_gc, last_stim_off_gc)

  # ── Plot ───────────────────────────────────────────────────────────────────────
  p <- ggplot(gc, aes(x = secs)) +

    # Rating break shading
    geom_rect(
      data = breaks,
      aes(xmin = xmin, xmax = xmax, ymin = 0, ymax = Inf),
      fill = col_break, alpha = 0.45, inherit.aes = FALSE
    ) +

    # Block number labels along top
    geom_text(
      data = block_labels,
      aes(x = mid_gc, y = y_max * 0.97, label = block),
      size = 3, colour = col_block_lbl, fontface = "bold", inherit.aes = FALSE
    ) +

    # Raw HR (faint)
    geom_line(aes(y = hr), colour = col_hr_raw, alpha = 0.25, linewidth = 0.4) +

    # Smoothed HR
    geom_line(aes(y = hr_smooth), colour = col_hr_smooth,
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
             colour = col_hr_smooth, linewidth = 1) +
    annotate("text", x = x_max * 0.69, y = y_max * 0.88,
             label = "Heart rate (10s avg)", hjust = 0, size = 3, colour = col_hr_smooth) +
    annotate("rect",
             xmin = x_max * 0.65, xmax = x_max * 0.68,
             ymin = y_max * 0.80, ymax = y_max * 0.84,
             fill = col_break, alpha = 0.6) +
    annotate("text", x = x_max * 0.69, y = y_max * 0.82,
             label = "Rating break", hjust = 0, size = 3, colour = col_block_lbl) +

    labs(
      title    = paste0(sub_id, " \u2014 ", sess_id, "  exercise session (HR)"),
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

  # ---- save file ---------------------------------------------------------------
  out_file <- file.path(EXERCISE_HR_PLOTS_DIR, paste0(sub_id, "_", sess_id, "_exercise_hr.png"))
  ggsave(out_file, plot = p, width = 12, height = 4, dpi = 150)
  message("Saved: ", out_file)

} # end of else block

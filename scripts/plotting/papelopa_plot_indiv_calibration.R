# scripts/papelopa_plot_indiv_calibration.R
#
# Generates calibration regression plots for all subjects.
# - Heat:     regression line + all raw data points (arm-specific files)
# - Pressure: regression line + predicted points;
#             raw scatter shown for the arm whose data was saved last,
#             other arm labelled "raw data not available"
#             NOTE: as of sub-029 raw data was preserved for both arms
#
# One PNG per subject saved to derivatives/indiv/calibration/.
#
# Usage: source in RStudio, or Rscript scripts/papelopa_plot_indiv_calibration.R

library(rprojroot)
library(this.path)
library(ggplot2)
library(patchwork)

# ── Configuration ─────────────────────────────────────────────────────────────
PROJECT_ROOT <- find_root(is_rstudio_project, path = this.dir())
source(file.path(PROJECT_ROOT, "config.R"))
source(file.path(PROJECT_ROOT, "R", "papelopa_calibration_helpers.R"))

if (!exists("SKIP_INDIV_PROMPT") || !SKIP_INDIV_PROMPT) {
  # Interactive prompt (your existing code)
  SELECTED_SUB <- readline(prompt = "Enter subject ID (e.g., 001): ")
  SELECTED_SUB <- sprintf("%03d", as.numeric(SELECTED_SUB))
}

# If called from batch wrapper, filter to only the selected subject
if (exists("SKIP_INDIV_PROMPT") && SKIP_INDIV_PROMPT) {
  sub_id_prefix <- paste0("sub-", SELECTED_SUB)
}

VAS_TARGETS_PRESSURE <- c(10, 20, 30, 40, 50, 60, 70, 80)
COLOR_RECAL          <- "firebrick"


# ── PLOT FUNCTIONS ────────────────────────────────────────────────────────────

empty_panel <- function(title_label, xlab) {
  ggplot() +
    coord_cartesian(xlim = c(0, 1), ylim = c(0, 1)) +
    annotate("text", x = 0.5, y = 0.5, label = "data not available",
             size = 4, color = "gray50") +
    labs(title = title_label, x = xlab, y = "VAS") +
    theme_bw(base_size = 10) +
    theme(plot.title    = element_text(size = 10, face = "bold"),
          axis.text     = element_blank(),
          axis.ticks    = element_blank(),
          panel.grid    = element_blank())
}


plot_heat <- function(params, arm_label, color, raw = NULL, recal = NULL) {
  
  x_min <- if (!is.null(raw) && nrow(raw) > 0) floor(min(raw$temp)) else 40
  x_max <- if (!is.null(raw) && nrow(raw) > 0) ceiling(max(raw$temp)) else 50
  x_max <- max(x_max, params$pred_temps[3])
  if (!is.null(recal))
    x_max <- max(x_max, recal$pred_temps[3])             # no ceiling, consistent with above
  x_seq <- seq(x_min, x_max, length.out = 200)
  line_df <- data.frame(temp = x_seq,
                        vas  = params$intercept + params$slope * x_seq)
  n_label   <- if (!is.null(raw) && nrow(raw) > 0)
    paste0("  [n=", nrow(raw), " pts]") else "  [no raw data]"
  recal_tag <- if (!is.null(recal)) "  [recalibrated]" else ""
  
  p <- ggplot() +
    geom_line(data = line_df, aes(x = temp, y = vas),
              color = color, linewidth = 1)
  
  if (!is.null(raw) && nrow(raw) > 0) {
    p <- p +
      geom_point(data = raw, aes(x = temp, y = vas),
                 color = color, size = 2, alpha = 0.7, shape = 16) +
      geom_text(data = raw, aes(x = temp, y = vas, label = round(vas)),
                hjust = -0.3, vjust = 0.4, size = 2.5, color = "gray30")
  }
  
  temp_vas70 <- params$pred_temps[3]
  
  # Recalibration overlay — diamond only, no line
  if (!is.null(recal)) {
    p <- p +
      annotate("point", x = recal$pred_temps[3], y = 70,
               color = "black", size = 3, shape = 23, fill = COLOR_RECAL)
  }
  
  recal_subtitle <- if (!is.null(recal))
    paste0("\nrecal: VAS = ", round(recal$slope, 2), "·T + (",
           round(recal$intercept, 1), ")")
  else ""
  
  p +
    geom_vline(xintercept = params$thresh, linetype = "dashed",
               color = "gray50", linewidth = 0.8) +
    annotate("text", x = params$thresh + 0.05, y = 0,
             label = paste0("Thresh: ", round(params$thresh, 2), "°C"),
             hjust = 0, size = 2.8, color = "gray40") +
    annotate("point", x = temp_vas70, y = 70,
             color = "black", size = 3, shape = 23, fill = color) +
    
    # VAS=70 legend — always lower right
    annotate("text", x = Inf, y = 12,
             label = paste0("VAS=70: ", round(temp_vas70, 1), "°C"),
             hjust = 1.1, size = 2.8, color = color) +
    annotate("text", x = Inf, y = 4,
             label = if (!is.null(recal))
               paste0("VAS=70 (recal): ", round(recal$pred_temps[3], 1), "°C")
             else "no recalibration",
             hjust = 1.1, size = 2.8, color = if (!is.null(recal)) COLOR_RECAL else "gray60") +
    
    
    geom_vline(xintercept = 48, linetype = "dotted",
               color = "gray70", linewidth = 0.5) +
    annotate("text", x = 48 - 0.05, y = 95,
             label = "max 48°C",
             hjust = 1, size = 2.8, color = "gray60") +
    labs(
      title    = paste0("Heat — ", arm_label, n_label, recal_tag),
      subtitle = paste0("VAS = ", round(params$slope, 2), "·T + (",
                        round(params$intercept, 1), ")", recal_subtitle),
      x = "Temperature (°C)", y = "VAS"
    ) +
    coord_cartesian(ylim = c(-5, 100)) +
    theme_bw(base_size = 10) +
    theme(plot.title    = element_text(size = 10, face = "bold"),
          plot.subtitle = element_text(size = 8, color = "gray40"))
}



plot_pressure <- function(params, arm_label, color,
                          raw = NULL, raw_available = TRUE) {
  # Original fit: VAS = intercept + slope * kPa
  # x = kPa, y = VAS — matches raw data orientation
  x_seq   <- seq(0, 80, length.out = 200)
  line_df <- data.frame(kpa = x_seq,
                        vas = params$intercept + params$slope * x_seq)

  # Linear predicted points only (ceil-rounded in MATLAB)
  pts_df <- data.frame(
    kpa = params$pred_kpa,
    vas = VAS_TARGETS_PRESSURE
  )

  # Title annotation
  # NOTE: derived from `raw` itself rather than the `raw_available` flag —
  # get_pressure_raw() was sometimes returning data while flagging it
  # unavailable, causing mislabeled panels. Keeping raw_available as an
  # explicit override for callers that know data is missing before fetching it.
  has_raw <- !is.null(raw) && nrow(raw) > 0
  n_label <- if (!raw_available && !has_raw) "  [raw data not available]" else
             if (has_raw) paste0("  [n=", nrow(raw), " pts]") else "  [no raw data]"

  p <- ggplot() +
    geom_line(data = line_df, aes(x = kpa, y = vas),
              color = color, linewidth = 1)

  if (!is.null(raw) && nrow(raw) > 0) {
    p <- p +
      geom_point(data = raw, aes(x = kpa, y = vas),
                 color = color, size = 2, alpha = 0.7, shape = 16) +
      geom_text(data = raw, aes(x = kpa, y = vas, label = round(vas)),
                hjust = -0.3, vjust = 0.4, size = 2.5, color = "gray30")
  }

  # VAS=70 predicted kPa — 7th value in pred_kpa (VAS targets 10:10:80)
  kpa_vas70 <- params$pred_kpa[7]

  p +
    geom_point(data = pts_df, aes(x = kpa, y = vas),
               color = color, size = 2.5, shape = 18) +
    geom_vline(xintercept = params$thresh, linetype = "dashed",
               color = "gray50", linewidth = 0.8) +
    annotate("text", x = params$thresh + 0.5, y = 0,
             label = paste0("Thresh: ", round(params$thresh), " kPa"),
             hjust = 0, size = 2.8, color = "gray40") +
    annotate("point", x = kpa_vas70, y = 70,
             color = "black", size = 3, shape = 23, fill = color) +
    annotate("text", x = kpa_vas70, y = 70,
             label = paste0("VAS=70\n", round(kpa_vas70), " kPa"),
             hjust = -0.15, size = 2.8, color = "black") +
    labs(
      title    = paste0("Pressure — ", arm_label, n_label),
      subtitle = paste0("VAS = ", round(params$slope, 2), "·kPa + (",
                        round(params$intercept, 1), ")"),
      x = "Pressure (kPa)", y = "VAS"
    ) +
    coord_cartesian(ylim = c(-5, 100), xlim = c(0, 80)) +
    theme_bw(base_size = 10) +
    theme(plot.title    = element_text(size = 10, face = "bold"),
          plot.subtitle = element_text(size = 8, color = "gray40"))
}


# ── MAIN LOOP ─────────────────────────────────────────────────────────────────

sub_dirs <- sort(list.dirs(SOURCEDATA_DIR, full.names = TRUE, recursive = FALSE))
sub_dirs <- sub_dirs[grepl("sub-\\d+$", sub_dirs)]

if (length(sub_dirs) == 0) stop("No subject directories found in ", SOURCEDATA_DIR)


# ── SUBJECT SELECTION ─────────────────────────────────────────────────────────
# Filter to selected subject (from batch wrapper) OR interactive prompt

if (exists("sub_id_prefix")) {
  # Called from batch wrapper
  sub_dirs <- sub_dirs[basename(sub_dirs) == sub_id_prefix]
  if (length(sub_dirs) == 0) stop("Subject not found: ", sub_id_prefix)
} else if (interactive()) {
  # Standalone interactive mode
  sub_input <- trimws(readline("Subject ID to plot (e.g. 013 or sub-013), or Enter for all: "))
  if (nzchar(sub_input)) {
    if (!grepl("^sub-", sub_input)) sub_input <- paste0("sub-", sub_input)
    sub_dirs <- sub_dirs[basename(sub_dirs) == sub_input]
    if (length(sub_dirs) == 0) stop("Subject not found in ", SOURCEDATA_DIR, ": ", sub_input)
  }
}


processed <- c()
skipped   <- list()

for (sub_dir in sub_dirs) {
  sub_id <- basename(sub_dir)

  mats <- load_calib(sub_id, SOURCEDATA_DIR)
  if (is.null(mats)) {
    skipped[[sub_id]] <- "missing calib_*.mat files"
    next
  }

  result <- tryCatch({
    hl <- if (!is.null(mats$h_l)) get_heat(mats$h_l) else NULL
    hr <- if (!is.null(mats$h_r)) get_heat(mats$h_r) else NULL
    pl <- get_pressure(mats$p_l)
    pr <- get_pressure(mats$p_r)

    # Raw heat — arm-specific files
    raw_hl <- get_heat_raw(sub_id, "l", SOURCEDATA_DIR)
    raw_hr <- get_heat_raw(sub_id, "r", SOURCEDATA_DIR)

    # Recalibration heat — only present for some subjects
    recal_hl <- get_heat_recal(sub_id, "l", SOURCEDATA_DIR)
    recal_hr <- get_heat_recal(sub_id, "r", SOURCEDATA_DIR)
    
    press_raw <- get_pressure_raw(sub_id, SOURCEDATA_DIR)
    raw_pl    <- press_raw$l;  avail_pl <- !is.null(press_raw$l)
    raw_pr    <- press_raw$r;  avail_pr <- !is.null(press_raw$r)
    

    heat_row <-
      (if (!is.null(hl)) plot_heat(hl, "Left arm",  COLOR_LEFT,  raw_hl, recal_hl)
       else empty_panel("Heat — Left arm  [data not available]", "Temperature (°C)")) |
      (if (!is.null(hr)) plot_heat(hr, "Right arm", COLOR_RIGHT, raw_hr, recal_hr)
       else empty_panel("Heat — Right arm  [data not available]", "Temperature (°C)"))
    
    press_row <-
      (if (!is.null(pl)) plot_pressure(pl, "Left arm",  COLOR_LEFT,  raw_pl, avail_pl)
       else empty_panel("Pressure — Left arm  [data not available]", "Pressure (kPa)")) |
      (if (!is.null(pr)) plot_pressure(pr, "Right arm", COLOR_RIGHT, raw_pr, avail_pr)
       else empty_panel("Pressure — Right arm  [data not available]", "Pressure (kPa)"))
    
    combined  <- (heat_row / press_row) +
      plot_annotation(
        title = paste0(sub_id, " — Calibration Linear Regressions"),
        theme = theme(plot.title = element_text(size = 13, face = "bold"))
      )

    outpath <- file.path(CALIB_PLOTS_DIR,
                         paste0(sub_id, "_calibration_regressions.png"))
    ggsave(outpath, combined, width = 14, height = 10, dpi = 150)
    outpath

  }, error = function(e) {
    skipped[[sub_id]] <<- conditionMessage(e)
    NULL
  })

  if (!is.null(result)) {
    processed <- c(processed, sub_id)
    cat(sprintf("  \u2713  %s\n", sub_id))
  } else {
    cat(sprintf("  \u2717  %s — %s\n", sub_id, skipped[[sub_id]]))
  }
}

cat(sprintf("\nDone. Plotted %d subjects, skipped %d.\n",
            length(processed), length(skipped)))
if (length(skipped) > 0) {
  cat("Skipped:\n")
  for (nm in names(skipped)) cat(sprintf("  %s: %s\n", nm, skipped[[nm]]))
}

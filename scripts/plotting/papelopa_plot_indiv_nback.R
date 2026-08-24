# scripts/plotting/papelopa_plot_indiv_nback.R
#
# Plots n-back hit-rate and false-alarm-rate for one or more subjects.
# Unit: one rate per active block per session (cognition group only).
# X-axis: block (2-15, the 14 active n-back blocks)
# Y-axis: rate (0-1) — hit-rate = hits / n_targets, false-rate = false / n_nontargets
# Facets: one panel per session
#
# Input:  data/master_table.csv
# Output: derivatives/indiv/nback/<sub_id>_nback.png
#
# Usage: source in RStudio (prompts for subject IDs), or run from a batch
# wrapper that sets SKIP_INDIV_PROMPT <- TRUE and SELECTED_SUBS before
# sourcing. See R/papelopa_subject_selection_helpers.R for details.

library(rprojroot)
library(this.path)
library(dplyr)
library(tidyr)
library(ggplot2)

# ── Configuration ─────────────────────────────────────────────────────────────
PROJECT_ROOT <- find_root(is_rstudio_project, path = this.dir())
source(file.path(PROJECT_ROOT, "config.R"))
source(file.path(PROJECT_ROOT, "R", "papelopa_subject_selection_helpers.R"))

MASTER_TABLE <- file.path(PROJECT_ROOT, "data", "master_table.csv")
OUT_DIR      <- NBACK_PLOTS_DIR
if (!dir.exists(OUT_DIR)) dir.create(OUT_DIR, recursive = TRUE)

RATE_COLS <- c(
  "Hit rate"   = "#2471A3",
  "False rate" = "#C0392B"
)


# ── LOAD DATA ─────────────────────────────────────────────────────────────────

master <- read.csv(MASTER_TABLE, stringsAsFactors = FALSE)


# ── PLOT ──────────────────────────────────────────────────────────────────────

#' Build and save the n-back rate plot for one subject.
#' Throws (via stop()) if there's no cognition-group n-back data for this
#' subject — caller wraps this in tryCatch().
plot_nback <- function(sub_id) {

  df <- master |>
    filter(sub_id == !!sub_id,
           group == "cognition",
           block_type == "active") |>
    select(session, block, nback_hits, nback_false) |>
    pivot_longer(cols = c(nback_hits, nback_false),
                 names_to  = "metric",
                 values_to = "rate") |>
    mutate(
      metric = recode(metric,
                      nback_hits  = "Hit rate",
                      nback_false = "False rate")
    )

  if (nrow(df) == 0 || all(is.na(df$rate))) {
    stop("No n-back data found — check group (must be 'cognition') and ",
         "that master_table.csv is up to date")
  }

  p <- ggplot(df, aes(x = block, y = rate, colour = metric)) +
    geom_line(na.rm = TRUE) +
    geom_point(na.rm = TRUE, size = 1.8) +
    facet_wrap(~ session, ncol = 5, labeller = labeller(session = function(x) paste0("Session ", x))) +
    scale_colour_manual(values = RATE_COLS, name = NULL) +
    scale_x_continuous(breaks = 2:15) +
    scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.25)) +
    labs(
      title = paste0(sub_id, " — n-back performance"),
      x = "Block",
      y = "Rate"
    ) +
    theme_minimal() +
    theme(
      legend.position = "top",
      panel.grid.minor = element_blank(),
      strip.text = element_text(face = "bold")
    )

  out_file <- file.path(OUT_DIR, paste0(sub_id, "_nback.png"))
  ggsave(out_file, p, width = 14, height = 4, dpi = 150)
  out_file
}


# ── SUBJECT SELECTION ─────────────────────────────────────────────────────────

available_subs <- sort(unique(master$sub_id))
selected_subs  <- select_subjects(available_subs)


# ── MAIN LOOP ─────────────────────────────────────────────────────────────────

processed <- c()
skipped   <- list()

for (sub_id in selected_subs) {
  result <- tryCatch(
    plot_nback(sub_id),
    error = function(e) {
      skipped[[sub_id]] <<- conditionMessage(e)
      NULL
    }
  )

  if (!is.null(result)) {
    processed <- c(processed, sub_id)
    cat(sprintf("  ✓  %s\n", sub_id))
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

# scripts/plotting/plot_indiv_mri_behav_accuracy.R
#
# Per-subject MRI behavioural VAS ACCURACY plot.
# Companion to plot_indiv_mri_behav.R (which shows raw rating traces).
# This script asks a different question: how close did ratings land to
# their target VAS, and did that change from sess-01 to sess-02?
#
# Metric: deviation = rating - intensity_VAS (signed; 0 = perfect hit)
#
# Three panels of increasing granularity, saved as separate PNGs per subject:
#   L1: deviation ~ target,                dodge = session
#   L2: deviation ~ target | modality,      dodge = session
#   L3: deviation ~ target | modality x side, dodge = session
#
# Block is deliberately NOT folded in here — that level of detail already
# lives in plot_indiv_mri_behav.R. Revisit if a block-level question
# (e.g. habituation/sensitization) comes up later.

source("C:/Users/bromberg/papelopa_analysis/config.R")

library(ggplot2)
library(dplyr)
library(readr)

# TODO: get_arm(), opposite(), and load_mri_behav() are currently duplicated
# from plot_indiv_mri_behav.R. Once both scripts are stable, pull these into
# a shared R/mri_behav_helpers.R (same pattern as calibration_helpers.R /
# cpar_helpers.R) and source() it from both places instead.

ACCURACY_PLOTS_DIR <- file.path(dirname(SOURCEDATA_DIR),
                                 "derivatives", "mri_behav_accuracy_plots")
dir.create(ACCURACY_PLOTS_DIR, recursive = TRUE, showWarnings = FALSE)

COLOR_SESS1 <- "#2166ac"   # blue  — sess-01
COLOR_SESS2 <- "#1a9641"   # green — sess-02


# ── RANDOMIZATION TABLE ──────────────────────────────────────────────────────

rand <- read_csv(RANDOMIZATION_TABLE, show_col_types = FALSE)


# ── HELPERS (duplicated — see TODO above) ────────────────────────────────────

opposite <- function(x) ifelse(x == "left", "right", "left")

get_arm <- function(stim, block, side, domain) {
  base_same <- block %in% c(1, 3)
  ifelse(
    base_same,
    ifelse(stim == domain, side, opposite(side)),
    ifelse(stim == domain, opposite(side), side)
  )
}

load_mri_behav <- function(sub_id, sourcedata) {
  chunks <- list()
  for (sess in 1:2) {
    for (blk in 1:4) {
      dir_path <- file.path(sourcedata, sub_id, "MRI",
                            sprintf("sess-%02d", sess),
                            sprintf("block-%02d", blk))
      files <- list.files(dir_path, pattern = "_behav\\.tsv$",
                          full.names = TRUE)
      if (length(files) == 0) next
      d       <- read_tsv(files[1], show_col_types = FALSE)
      d$sess  <- sess
      d$block <- blk
      chunks[[length(chunks) + 1]] <- d
    }
  }
  if (length(chunks) == 0) return(NULL)
  bind_rows(chunks)
}


# ── DATA PREP ─────────────────────────────────────────────────────────────────

prep_accuracy_data <- function(sub_id, sourcedata, rand) {

  sub_num  <- as.integer(sub("sub-", "", sub_id))
  sub_rand <- rand |> filter(subID == sub_num) |> slice(1)
  if (nrow(sub_rand) == 0) {
    message(sub_id, ": not found in randomization table"); return(NULL)
  }
  side   <- tolower(sub_rand$Side)
  domain <- tolower(sub_rand$Domain)

  dat <- load_mri_behav(sub_id, sourcedata)
  if (is.null(dat)) {
    message(sub_id, ": no MRI behav data found"); return(NULL)
  }

  dat |>
    mutate(
      arm         = get_arm(stim, block, side, domain),
      sess_label  = factor(sess, levels = 1:2,
                           labels = c("sess-01", "sess-02")),
      arm_label   = factor(arm,  levels = c("left", "right"),
                           labels = c("Left arm", "Right arm")),
      stim_label  = factor(stim, levels = c("heat", "pressure"),
                           labels = c("Heat", "Pressure")),
      target_f    = factor(intensity_VAS, levels = c(30, 50, 70)),
      deviation   = rating - intensity_VAS
    )
}


# ── PLOTS ─────────────────────────────────────────────────────────────────────

base_accuracy_plot <- function(dat) {
  ggplot(dat, aes(x = target_f, y = deviation, fill = sess_label)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "grey40") +
    geom_boxplot(outlier.shape = NA, alpha = 0.8,
                position = position_dodge(0.75), width = 0.6) +
    geom_jitter(position = position_jitterdodge(jitter.width = 0.15,
                                                 dodge.width = 0.75),
               size = 1, alpha = 0.4, shape = 16) +
    scale_fill_manual(values = c("sess-01" = COLOR_SESS1,
                                 "sess-02" = COLOR_SESS2),
                      name = "Session") +
    labs(x = "Target VAS", y = "Deviation (rating \u2212 target)") +
    theme_minimal(base_size = 11) +
    theme(panel.grid.minor = element_blank(),
          panel.spacing.x  = unit(1.5, "lines"))
}

plot_accuracy_l1 <- function(dat, sub_id) {
  base_accuracy_plot(dat) +
    ggtitle(paste(sub_id, "\u2014 VAS accuracy (all blocks, sides, modalities)"))
}

plot_accuracy_l2 <- function(dat, sub_id) {
  base_accuracy_plot(dat) +
    facet_wrap(~stim_label) +
    ggtitle(paste(sub_id, "\u2014 VAS accuracy by modality"))
}

plot_accuracy_l3 <- function(dat, sub_id) {
  base_accuracy_plot(dat) +
    facet_grid(arm_label ~ stim_label) +
    ggtitle(paste(sub_id, "\u2014 VAS accuracy by modality x side"))
}


# ── DRIVER ────────────────────────────────────────────────────────────────────

run_accuracy_plots <- function(sub_id, sourcedata = SOURCEDATA_DIR, rand = rand) {

  dat <- prep_accuracy_data(sub_id, sourcedata, rand)
  if (is.null(dat)) return(invisible(NULL))

  specs <- list(
    L1 = plot_accuracy_l1(dat, sub_id),
    L2 = plot_accuracy_l2(dat, sub_id),
    L3 = plot_accuracy_l3(dat, sub_id)
  )

  for (lvl in names(specs)) {
    out_file <- file.path(ACCURACY_PLOTS_DIR,
                          sprintf("%s_accuracy_%s.png", sub_id, lvl))
    ggsave(out_file, specs[[lvl]], width = 7, height = 5, dpi = 150)
  }

  invisible(specs)
}

#  ── RUN FOR ALL SUBJECTS ───────────────────────────────────────────────────────

sub_dirs <- sort(list.dirs(SOURCEDATA_DIR, full.names = TRUE, recursive = FALSE))
sub_dirs <- sub_dirs[grepl("sub-\\d+$", basename(sub_dirs))]

for (sub_dir in sub_dirs) {
  sub_id <- basename(sub_dir)
  message("Plotting accuracy: ", sub_id)
  run_accuracy_plots(sub_id, SOURCEDATA_DIR, rand)
}

# For a single subject during testing, comment out the loop above and use:
# run_accuracy_plots("sub-032", SOURCEDATA_DIR, rand)
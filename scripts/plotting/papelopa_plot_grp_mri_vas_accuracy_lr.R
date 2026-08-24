# scripts/plotting/papelopa_plot_grp_mri_vas_accuracy_lr.R
#
# Group-level MRI VAS ACCURACY plot — WITH LEFT/RIGHT DISTINCTION.
# Companion layout to papelopa_plot_grp_mri_vas_accuracy.R (without arm distinction).
# Same question as papelopa_plot_indiv_mri_vas_accuracy.R, at group level:
# how close did ratings land to target VAS, and did that change sess-01 -> sess-02?
#
# Metric: deviation = rating - intensity_VAS (signed; 0 = perfect hit)
#
# Layout: 2 rows (Left / Right arm) × 6 columns (Heat-30, Heat-50, Heat-70, Pressure-30, Pressure-50, Pressure-70)
# X-axis: session (sess-01, sess-02)
# Y-axis: mean deviation ± SEM, dashed line at 0 = perfect calibration
# Color:  group (cognition / controle / exercise)
# Faint individual subject lines shown behind group means.
#
# Input:  sourcedata/ TSVs + papelopa_randomization_table_analyses.csv
# Output: derivatives/grp/mri_vas_accuracy/papelopa_plot_grp_mri_vas_accuracy_lr.png
#
# NOTE — EXCEPTION: this script reads sourcedata/ directly instead of
# master_table.csv, for the same reason as papelopa_plot_grp_mri_vas_lr.R —
# the MRI-VAS domain (stim, intensity_VAS) has not yet been integrated
# into the master table schema. Because of this exception, EXCLUDED_SUBS
# (defined in config.R) must be applied manually below.
#
# TODO: opposite(), get_arm(), and load_mri_vas() are currently duplicated
# from papelopa_plot_indiv_mri_vas_accuracy.R. Once all MRI VAS scripts are
# stable, extract these into a shared R/papelopa_mri_vas_helpers.R and
# source() it from all places instead.

library(ggplot2)
library(dplyr)
library(readr)
library(rprojroot)
library(this.path)
library(ggh4x)

# Resolve project root relative to this script's own location, not the
# working directory or active RStudio project — avoids collisions with
# the separate papelopa/code git repo.
PROJECT_ROOT <- find_root(is_rstudio_project, path = this.dir())
source(file.path(PROJECT_ROOT, "config.R"))

OUT_DIR  <- file.path(PROJECT_ROOT, "derivatives", "grp", "mri_vas_accuracy")
OUT_FILE <- file.path(OUT_DIR, "papelopa_plot_grp_mri_vas_accuracy_lr.png")
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)

# ── CONFIG ────────────────────────────────────────────────────────────────────

GROUP_LABELS <- c(
  cognition = "Cognition",
  controle  = "Controle",
  exercise  = "Exercise"
)


# ── RANDOMIZATION TABLE ───────────────────────────────────────────────────────

rand <- read.csv2(RANDOMIZATION_TABLE, stringsAsFactors = FALSE)
rand$subID <- as.integer(gsub("\r", "", rand$subID))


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


# ── LOAD ──────────────────────────────────────────────────────────────────────

load_mri_vas <- function(sub_id, sourcedata) {
  mri_vas_col_names <- c("sub", "day", "block", "trial", "stim",
                         "intensity_VAS", "intensity_kPA_temp", "response",
                         "resp_onset", "rating", "rating_rt")

  chunks <- list()
  for (sess in 1:2) {
    for (blk in 1:4) {
      dir_path <- file.path(sourcedata, sub_id, "MRI",
                            sprintf("sess-%02d", sess),
                            sprintf("block-%02d", blk))
      files <- list.files(dir_path, pattern = "_behav\\.tsv$",
                          full.names = TRUE)
      if (length(files) == 0) next
      d       <- read_tsv(files[1], skip = 1, col_names = mri_vas_col_names,
                          show_col_types = FALSE)
      d$sess  <- sess
      d$block <- blk
      chunks[[length(chunks) + 1]] <- d
    }
  }
  if (length(chunks) == 0) return(NULL)
  bind_rows(chunks)
}

# ── COLLECT ALL SUBJECTS ──────────────────────────────────────────────────────

sub_dirs <- sort(list.dirs(SOURCEDATA_DIR, full.names = TRUE, recursive = FALSE))
sub_dirs <- sub_dirs[grepl("sub-\\d+$", sub_dirs)]

all_data <- list()

for (sub_dir in sub_dirs) {
  sub_id  <- basename(sub_dir)
  sub_num <- as.integer(gsub("sub-0*", "", sub_id))
  if (sub_num %in% EXCLUDED_SUBS) next

  sub_rand <- rand[rand$subID == sub_num, ]
  if (nrow(sub_rand) == 0) next
  group <- tolower(trimws(sub_rand$Group[1]))
  if (!(group %in% GROUPS_TO_PLOT)) next

  dat <- load_mri_vas(sub_id, SOURCEDATA_DIR)
  if (is.null(dat)) next

  dat$sub_id <- sub_id
  dat$group  <- group
  dat$side   <- tolower(sub_rand$Side[1])
  dat$domain <- tolower(sub_rand$Domain[1])
  all_data[[length(all_data) + 1]] <- dat
}

if (length(all_data) == 0) stop("No MRI VAS data found.")

df <- bind_rows(all_data)


# ── PREPARE ───────────────────────────────────────────────────────────────────

df <- df |>
  filter(!is.na(rating)) |>
  mutate(
    arm            = get_arm(stim, block, side, domain),
    sess_label     = factor(sess, levels = 1:2,
                            labels = c("sess-01", "sess-02")),
    stim_label     = factor(stim, levels = c("heat", "pressure"),
                            labels = c("Heat", "Pressure")),
    arm_label      = factor(arm, levels = c("left", "right"),
                            labels = c("Left arm", "Right arm")),
    intensity_f    = factor(intensity_VAS, levels = c(30, 50, 70),
                            labels = c("VAS 30", "VAS 50", "VAS 70")),
    group          = factor(group, levels = GROUPS_TO_PLOT),
    deviation      = rating - intensity_VAS
  )

# Subject means per sess × stim × arm × intensity × group
sub_means <- df |>
  group_by(sub_id, group, sess_label, stim_label, arm_label, intensity_f) |>
  summarise(mean_deviation = mean(deviation, na.rm = TRUE), .groups = "drop")

# Group means and SEM
group_stats <- sub_means |>
  group_by(group, sess_label, stim_label, arm_label, intensity_f) |>
  summarise(
    mean_dev = mean(mean_deviation, na.rm = TRUE),
    sem_dev  = sd(mean_deviation,   na.rm = TRUE) / sqrt(sum(!is.na(mean_deviation))),
    n        = sum(!is.na(mean_deviation)),
    .groups  = "drop"
  ) |>
  mutate(
    ymin = mean_dev - sem_dev,
    ymax = mean_dev + sem_dev
  )

# Subject counts per group for legend labels
n_per_group <- sub_means |>
  group_by(group) |>
  summarise(n = n_distinct(sub_id), .groups = "drop")

legend_labels <- setNames(
  paste0(GROUP_LABELS[levels(n_per_group$group)],
         ", N=", n_per_group$n),
  levels(n_per_group$group)
)


# ── PLOT ──────────────────────────────────────────────────────────────────────

p <- ggplot() +

  # Zero reference line — perfect calibration
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey40") +

  # Individual subject lines (faint)
  geom_line(data = sub_means,
            aes(x = sess_label, y = mean_deviation,
                group = sub_id, colour = group),
            alpha = 0.15, linewidth = 0.35) +

  # SEM ribbon
  geom_ribbon(data = group_stats,
              aes(x = sess_label, ymin = ymin, ymax = ymax,
                  fill = group, group = group),
              alpha = 0.25) +

  # Group mean line
  geom_line(data = group_stats,
            aes(x = sess_label, y = mean_dev,
                colour = group, group = group),
            linewidth = 0.9) +

  # Group mean points
  geom_point(data = group_stats,
             aes(x = sess_label, y = mean_dev, colour = group),
             shape = 21, fill = "white", size = 3, stroke = 0.8) +

  facet_nested(arm_label ~ stim_label + intensity_f) +

  scale_colour_manual(values = GROUP_COLS, labels = legend_labels,
                      name = "Group") +
  scale_fill_manual(values = GROUP_COLS, labels = legend_labels,
                    name = "Group") +
  labs(
    title    = "MRI VAS Accuracy — Group Overview (by arm)",
    subtitle = "Mean deviation (rating − target) ± SEM; faint lines = individual subjects",
    x        = "Session",
    y        = "Mean Deviation in VAS ± SEM"
  ) +
  theme_bw(base_size = 11) +
  theme(
    plot.title         = element_text(face = "bold", size = 13),
    plot.subtitle      = element_text(size = 9, colour = "grey40"),
    strip.text         = element_text(size = 9, face = "bold"),
    strip.background.y = element_rect(colour = "black", linewidth = 0.4, fill = NA),
    strip.background.x = element_rect(colour = "black", linewidth = 0.4, fill = NA),
    panel.grid.minor   = element_blank(),
    panel.grid.major.x = element_blank(),
    legend.position    = "top",
    legend.title       = element_text(size = 10),
    legend.text        = element_text(size = 9)
  )


# ── SAVE ──────────────────────────────────────────────────────────────────────

ggsave(OUT_FILE, plot = p, width = 14, height = 6, dpi = 150)
message("Saved: ", OUT_FILE)

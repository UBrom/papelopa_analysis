# papelopa_plot_grp_vas_summary_trajectories_faceted.R
#
# Individual VAS trajectories across pre / active / post, faceted by group.
# One subplot per intervention group (controle, cognition, exercise).
#
# Each subplot shows:
#   - Violins: distribution of subject means per phase
#   - Points: individual subject means (jittered within group)
#   - Lines: trajectories connecting each subject across phases
#   - Diamond: group mean ± SEM
#
# Input:  papelopa_analysis/data/master_table.csv
# Output: derivatives/grp/vas_summary/papelopa_grp_vas_summary_trajectories_faceted.png

library(rprojroot)
library(this.path)
library(dplyr)
library(tidyr)
library(ggplot2)

PROJECT_ROOT <- find_root(is_rstudio_project, path = this.dir())
source(file.path(PROJECT_ROOT, "config.R"))

# ── Configuration ─────────────────────────────────────────────────────────────
MASTER_TABLE <- file.path(PROJECT_ROOT, "data", "master_table.csv")
OUT_DIR      <- GRP_VAS_SUMMARY_DIR
OUT_FILE     <- file.path(OUT_DIR, "papelopa_grp_vas_summary_trajectories_faceted.png")

# Magnitude threshold for trajectory classification (VAS points)
MAGNITUDE_THRESHOLD <- 3

# ── Load and prepare data ─────────────────────────────────────────────────────
master <- read.csv(MASTER_TABLE, stringsAsFactors = FALSE)

if (!dir.exists(OUT_DIR)) dir.create(OUT_DIR, recursive = TRUE)

df <- master |>
  filter(!is.na(vas_rating),
         block_type %in% c("pre", "active", "post"),
         group %in% GROUPS_TO_PLOT) |>
  mutate(
    group      = factor(group, levels = GROUPS_TO_PLOT),
    block_type = factor(block_type, levels = c("pre", "active", "post"))
  )

# ── Subject counts per group ──────────────────────────────────────────────────
n_per_group <- df |>
  group_by(group) |>
  summarise(n = n_distinct(sub_id), .groups = "drop")

# ── Hierarchical aggregation: block -> session -> subject -> group ────────────
session_means <- df |>
  group_by(sub_id, group, session, block_type) |>
  summarise(session_mean = mean(vas_rating, na.rm = TRUE), .groups = "drop")

sub_means <- session_means |>
  group_by(sub_id, group, block_type) |>
  summarise(vas_mean = mean(session_mean, na.rm = TRUE), .groups = "drop")

group_stats <- sub_means |>
  group_by(group, block_type) |>
  summarise(
    mean_vas = mean(vas_mean, na.rm = TRUE),
    sem_vas  = sd(vas_mean, na.rm = TRUE) / sqrt(sum(!is.na(vas_mean))),
    .groups  = "drop"
  ) |>
  mutate(ymin = mean_vas - sem_vas, ymax = mean_vas + sem_vas)


# ── Identify subjects deviating from group pattern ───────────────────────────
# MAGNITUDE_THRESHOLD defined at top of script

subject_patterns <- sub_means |>
  pivot_wider(names_from = block_type, values_from = vas_mean) |>
  mutate(
    change_pre_to_active  = active - pre,
    change_active_to_post = post - active
  )

# Classify the group-level pattern for each transition
classify_dir <- function(x, thr) {
  ifelse(x >=  thr, "increase",
         ifelse(x <= -thr, "decrease", "stable"))
}

# Does a subject's change match the expected group direction?
matches_dir <- function(change, dir, thr) {
  ifelse(dir == "increase", change >=  thr,
         ifelse(dir == "decrease", change <= -thr,
                abs(change) <= thr))
}

group_changes <- subject_patterns |>
  group_by(group) |>
  summarise(
    mean_pre_active  = mean(change_pre_to_active,  na.rm = TRUE),
    mean_active_post = mean(change_active_to_post, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    dir_pre_active  = classify_dir(mean_pre_active,  MAGNITUDE_THRESHOLD),
    dir_active_post = classify_dir(mean_active_post, MAGNITUDE_THRESHOLD)
  )

expected_patterns <- subject_patterns |>
  left_join(group_changes, by = "group") |>
  mutate(
    match_pre_active  = matches_dir(change_pre_to_active,  dir_pre_active,  MAGNITUDE_THRESHOLD),
    match_active_post = matches_dir(change_active_to_post, dir_active_post, MAGNITUDE_THRESHOLD),
    trajectory_type   = ifelse(match_pre_active & match_active_post, "Expected", "Outlier")
  ) |>
  select(sub_id, group, trajectory_type)

sub_means <- sub_means |>
  left_join(expected_patterns, by = c("sub_id", "group"))

# ── Create faceted plot ───────────────────────────────────────────────────────

p <- ggplot() +

  # Individual subject trajectories (thin connecting lines)
  geom_line(data = sub_means,
            aes(x = block_type, y = vas_mean, group = sub_id, 
                linetype = trajectory_type, colour = trajectory_type),
            alpha = 0.5, linewidth = 0.4) +
  
  scale_linetype_manual(
    values = c("Expected" = "solid", "Outlier" = "dashed"),
    name = "Trajectory"
  ) +
  
  scale_colour_manual(
    values = c("Expected" = "grey50", "Outlier" = "#d73027"),
    name = "Trajectory"
  ) +
  

  # Violin per block type
  geom_violin(data = sub_means,
              aes(x = block_type, y = vas_mean, fill = group),
              alpha = 0.2, colour = NA, trim = FALSE) +

  # Individual subject means (jittered points)
  geom_point(data = sub_means,
             aes(x = block_type, y = vas_mean, colour = group),
             position = position_jitter(width = 0.08, height = 0),
             alpha = 0.4, size = 1.5) +

  # Group mean ± SEM (emphasized)
  geom_pointrange(data = group_stats,
                  aes(x = block_type, y = mean_vas, ymin = ymin, ymax = ymax),
                  colour = "black",
                  linewidth = 0.8, size = 0.6) +

  scale_colour_manual(values = GROUP_COLS) +
  scale_fill_manual(values = GROUP_COLS) +

  scale_y_continuous(
    limits = c(0, 105),
    breaks = seq(0, 100, 25),
    expand = expansion(mult = c(0, 0))
  ) +

  labs(
    title    = "Individual VAS Trajectories: Pre / Active / Post, by Group",
    subtitle = "Black diamonds = group mean ± SEM; thin grey lines = individual trajectories",
    x        = "Block type",
    y        = "Mean VAS score ± SEM"
  ) +

  facet_wrap(~group, nrow = 1, ncol = 3, labeller = labeller(
    group = c(
      controle = paste0("Controle (N=", n_per_group$n[n_per_group$group == "controle"], ")"),
      cognition = paste0("Cognition (N=", n_per_group$n[n_per_group$group == "cognition"], ")"),
      exercise = paste0("Exercise (N=", n_per_group$n[n_per_group$group == "exercise"], ")")
    )
  )) +

  theme_minimal(base_size = 11) +
  theme(
    plot.title         = element_text(face = "bold", size = 13),
    plot.subtitle      = element_text(size = 9, colour = "grey40"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor   = element_blank(),
    panel.grid.major.y = element_line(colour = "grey90"),
    
    strip.text         = element_text(face = "bold", size = 10),
    
    axis.text.x        = element_text(size = 9),
    axis.title         = element_text(size = 10),

    legend.position    = "bottom",

    plot.margin        = margin(12, 12, 10, 10)
  )

# ── Save ──────────────────────────────────────────────────────────────────────
ggsave(OUT_FILE, plot = p, width = 13, height = 5, dpi = 150)
message("Saved: ", OUT_FILE)

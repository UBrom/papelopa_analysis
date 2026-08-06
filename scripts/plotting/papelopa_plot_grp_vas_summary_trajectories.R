# papelopa_plot_grp_vas_summary_trajectories.R
#
# Group-level violin plot comparing mean VAS scores across pre / active / post
# block types, by intervention group. Sessions are collapsed but weighted
# equally: block -> session mean -> subject mean -> group summary.
# 
# NEW: Individual subject trajectories are connected with thin lines,
# allowing visualization of within-subject change across phases.
#
# Y-axis: Mean VAS score ± SEM (0-100)
# Groups: cognition, controle, exercise
# Individual subject trajectories shown as connecting lines.
#
# Input:  papelopa_analysis/data/master_table.csv
# Output: derivatives/grp/vas_summary/papelopa_grp_vas_summary_trajectories.png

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
OUT_FILE     <- file.path(OUT_DIR, "papelopa_grp_vas_summary_trajectories.png")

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

group_labels <- setNames(
  paste0(c("Cognition", "Controle", "Exercise"), ", N=",
         n_per_group$n[match(c("cognition", "controle", "exercise"),
                             n_per_group$group)]),
  c("cognition", "controle", "exercise")
)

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

# ── Create plot with trajectories ─────────────────────────────────────────────

# # For lines to work with dodged positions, we need numeric x positions
# # This mimics what ggplot does internally
# sub_means <- sub_means |>
#   mutate(
#     x_base = as.numeric(block_type),
#     # Dodge based on group: spread 3 groups within each block_type position
#     x_dodged = case_when(
#       group == "cognition" ~ x_base - 0.25,
#       group == "controle"  ~ x_base,
#       group == "exercise"  ~ x_base + 0.25,
#       TRUE ~ x_base
#     )
#   )

p <- ggplot() +
  
  # Individual subject trajectories (thin connecting lines, lightly colored)
  geom_line(data = sub_means,
            aes(x = block_type, y = vas_mean, group = interaction(sub_id, group),
                colour = group),
            position = position_dodge(width = 0.8),
            alpha = 0.15, linewidth = 0.4) +
  
  # Individual subject means (points, dodged to align with lines)
  geom_point(data = sub_means,
             aes(x = block_type, y = vas_mean, colour = group),
             position = position_dodge(width = 0.8),
             alpha = 0.25, size = 1.2) +

  # # Individual subject trajectories (thin connecting lines, lightly colored)
  # geom_line(data = sub_means,
  #           aes(x = block_type, y = vas_mean, group = interaction(sub_id, group),
  #               colour = group),
  #           alpha = 0.15, linewidth = 0.4) +
  # 
  # # Individual subject means
  # geom_point(data = sub_means,
  #            aes(x = block_type, y = vas_mean, colour = group),
  #            position = position_jitterdodge(jitter.width = 0.1, dodge.width = 0.8),
  #            alpha = 0.25, size = 1.2) +
  
  
  # # Individual subject trajectories (thin connecting lines, lightly colored)
  # geom_line(data = sub_means,
  #           aes(x = x_dodged, y = vas_mean, group = interaction(sub_id, group),
  #               colour = group),
  #           alpha = 0.15, linewidth = 0.4) +
  # 
  # # Individual subject means (faint jittered points)
  # geom_point(data = sub_means,
  #            aes(x = x_dodged, y = vas_mean, colour = group),
  #            alpha = 0.25, size = 1.2) +

  # Violin per group per block type (narrower for clarity)
  geom_violin(data = sub_means,
              aes(x = block_type, y = vas_mean, fill = group),
              position = position_dodge(width = 0.8),
              alpha = 0.15, colour = NA, trim = FALSE) +

  # Group mean ± SEM (larger to emphasize)
  geom_pointrange(data = group_stats,
                  aes(x = block_type, y = mean_vas, ymin = ymin, ymax = ymax,
                      colour = group),
                  position = position_dodge(width = 0.8),
                  linewidth = 0.7, size = 0.5) +

  scale_colour_manual(values = GROUP_COLS, labels = group_labels, name = "Group:") +
  scale_fill_manual(values = GROUP_COLS, labels = group_labels, name = "Group:") +

  scale_x_discrete(
    expand = expansion(mult = c(0.05, 0.05))
  ) +

  scale_y_continuous(
    limits = c(0, 105),
    breaks = seq(0, 100, 25),
    expand = expansion(mult = c(0, 0))
  ) +

  labs(
    title    = "Individual VAS Trajectories: Pre / Active / Post, by Group",
    subtitle = "Mean ± SEM (black diamonds); thin lines = individual subject trajectories",
    x        = "Block type",
    y        = "Mean VAS score ± SEM"
  ) +

  theme_minimal(base_size = 11) +
  theme(
    plot.title         = element_text(face = "bold", size = 13),
    plot.subtitle      = element_text(size = 9, colour = "grey40"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor   = element_blank(),
    panel.grid.major.y = element_line(colour = "grey90"),
    axis.text.x        = element_text(size = 10),
    axis.title         = element_text(size = 10),

    legend.position      = "top",
    legend.justification = "right",
    legend.title         = element_text(size = 10),
    legend.text          = element_text(size = 9),
    legend.box.spacing   = unit(1, "cm"),
    legend.margin        = margin(0, 0, 0, 0),

    plot.margin          = margin(12, 16, 10, 10)
  )

# ── Save ──────────────────────────────────────────────────────────────────────
ggsave(OUT_FILE, plot = p, width = 9, height = 6, dpi = 150)
message("Saved: ", OUT_FILE)

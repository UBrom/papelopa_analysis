# papelopa_plot_grp_vas_summary_across_sessions.R
#
# Group-level line plot showing mean VAS scores across pre / active / post
# block types, per session (faceted 1-5).
# X-axis: block type (pre, active, post)
# Y-axis: Mean VAS score ± SEM (0-100)
# Facets: sessions 1–5 (columns)
# Groups: cognition, controle, exercise — coloured lines with error bars
# Individual subject means shown as faint jittered points behind group mean.
#
# Aggregation: block -> session mean -> subject mean (per session)
#              -> group stats (mean ± SEM, per session and block type)
#
# Input:  papelopa_analysis/data/master_table.csv
# Output: derivatives/grp/vas_summary/papelopa_grp_pre_active_post_ratings.png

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
OUT_FILE     <- file.path(OUT_DIR, "papelopa_grp_vas_summary_across_sessions.png")

# ── Load and prepare data ─────────────────────────────────────────────────────
master <- read.csv(MASTER_TABLE, stringsAsFactors = FALSE)

if (!dir.exists(OUT_DIR)) dir.create(OUT_DIR, recursive = TRUE)

df <- master |>
  filter(!is.na(vas_rating),
         block_type %in% c("pre", "active", "post"),
         session %in% 1:5,
         group %in% GROUPS_TO_PLOT) |>
  mutate(
    group      = factor(group, levels = GROUPS_TO_PLOT),
    block_type = factor(block_type, levels = c("pre", "active", "post")),
    session    = as.integer(session)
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

# ── Hierarchical aggregation: block -> session mean -> subject mean (per session)
session_means <- df |>
  group_by(sub_id, group, session, block_type) |>
  summarise(session_mean = mean(vas_rating, na.rm = TRUE), .groups = "drop")

sub_means <- session_means |>
  group_by(sub_id, group, session, block_type) |>
  summarise(vas_mean = mean(session_mean, na.rm = TRUE), .groups = "drop")

# ── Group stats per session and block type (mean ± SEM)
group_stats <- sub_means |>
  group_by(group, session, block_type) |>
  summarise(
    mean_vas = mean(vas_mean, na.rm = TRUE),
    sem_vas  = sd(vas_mean, na.rm = TRUE) / sqrt(sum(!is.na(vas_mean))),
    .groups  = "drop"
  ) |>
  mutate(
    ymin = mean_vas - sem_vas,
    ymax = mean_vas + sem_vas
  )

# ── Plot ──────────────────────────────────────────────────────────────────────
p <- ggplot() +

  # Individual subject means (faint jittered points)
  geom_point(data = sub_means,
             aes(x = block_type, y = vas_mean, colour = group),
             position = position_jitterdodge(jitter.width = 0.08, dodge.width = 0.6),
             alpha = 0.2, size = 1.2) +

  # Group mean lines
  geom_line(data = group_stats,
            aes(x = block_type, y = mean_vas, colour = group, group = group),
            linewidth = 0.8) +

  # Group mean points with error bars (SEM)
  geom_pointrange(data = group_stats,
                  aes(x = block_type, y = mean_vas, ymin = ymin, ymax = ymax,
                      colour = group),
                  linewidth = 0.6, size = 1, stroke = 0.5) +
  
  # Fill color for mean points by block type (pre/active/post)
  geom_point(data = group_stats,
             aes(x = block_type, y = mean_vas, fill = block_type),
             shape = 21, size = 3, stroke = 0, inherit.aes = FALSE,
             show.legend = FALSE) +
  
  
  scale_colour_manual(values = GROUP_COLS, labels = group_labels, name = "Group:") +
  
  scale_fill_manual(
    values = c("pre" = COL_PRE, "active" = "white", "post" = COL_POST),
    name   = "Block type:",
    limits = c("pre", "active", "post")
  ) +
  

  scale_y_continuous(
    limits = c(0, 105),
    breaks = seq(0, 100, 25),
    expand = expansion(mult = c(0, 0))
  ) +

  facet_wrap(~session, nrow = 1, labeller = labeller(session = c(
    "1" = "Session 1", "2" = "Session 2", "3" = "Session 3",
    "4" = "Session 4", "5" = "Session 5"
  ))) +

  labs(
    title    = "Mean VAS Ratings: Pre / Active / Post, by Session and Group",
    subtitle = "Mean ± SEM; faint points = individual subject means (N per group varies by session)",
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
    axis.text.x        = element_text(size = 9),
    axis.title         = element_text(size = 10),

    strip.text         = element_text(size = 10, face = "bold"),

    legend.position      = "top",
    legend.justification = "right",
    legend.title         = element_text(size = 10),
    legend.text          = element_text(size = 9),
    legend.box.spacing   = unit(1, "cm"),
    legend.margin        = margin(0, 0, 0, 0),

    plot.margin          = margin(12, 16, 10, 10)
  )

# ── Save ──────────────────────────────────────────────────────────────────────
ggsave(OUT_FILE, plot = p, width = 16, height = 5, dpi = 150)
message("Saved: ", OUT_FILE)

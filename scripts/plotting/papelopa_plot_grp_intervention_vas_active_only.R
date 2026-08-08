# papelopa_plot_grp_intervention_vas_active_only.R
#
# Plots group-level VAS ratings across intervention sessions (active blocks only).
# Unit: one rating per active block per session per subject.
# X-axis: active blocks (2-15, labelled "1"-"14") per session,
#         dashed vertical lines between sessions.
# Y-axis: Mean VAS score ± SEM (0-100)
# Groups: cognition, controle, exercise — coloured lines with SEM ribbon
# Individual subject lines shown behind group mean.
#
# Input:  papelopa_analysis/data/master_table.csv
# Output: derivatives/grp/intervention_vas/papelopa_grp_intervention_vas_active_only.png

library(rprojroot)
library(this.path)
library(dplyr)
library(tidyr)
library(ggplot2)

PROJECT_ROOT <- find_root(is_rstudio_project, path = this.dir())
source(file.path(PROJECT_ROOT, "config.R"))

# ── Configuration ─────────────────────────────────────────────────────────────
MASTER_TABLE <- file.path(PROJECT_ROOT, "data", "master_table.csv")
OUT_DIR      <- GRP_INTERVENTION_VAS_DIR
OUT_FILE     <- file.path(OUT_DIR, "papelopa_grp_intervention_vas_active_only.png")

N_ACTIVE_BLOCKS <- 14L  # blocks 2-15
N_SESSIONS      <- 5L
SPACING         <- N_ACTIVE_BLOCKS + 1L

# ── Load and prepare data ─────────────────────────────────────────────────────
master <- read.csv(MASTER_TABLE, stringsAsFactors = FALSE)

if (!dir.exists(OUT_DIR)) dir.create(OUT_DIR, recursive = TRUE)

df <- master |>
  filter(session %in% 1:N_SESSIONS, !is.na(vas_rating),
         block_type == "active",
         group %in% GROUPS_TO_PLOT) |>
  mutate(
    group = factor(group, levels = GROUPS_TO_PLOT),
    # Position active blocks 2-15 as 1-14 within each session
    x_pos = (session - 1) * (SPACING + 1L) + (block - 1),
    block_label = as.character(block - 1)
  )

# ── Session boundaries ────────────────────────────────────────────────────────
session_breaks <- (SPACING + 1L) * 1:(N_SESSIONS - 1) + 0.5

# ── X-axis breaks and labels ──────────────────────────────────────────────────
x_breaks <- unlist(lapply(0:(N_SESSIONS - 1), function(s) {
  1L:N_ACTIVE_BLOCKS + s * (SPACING + 1L)
}))
x_labels <- rep(as.character(1:N_ACTIVE_BLOCKS), N_SESSIONS)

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

# ── Subject means ─────────────────────────────────────────────────────────────
sub_means <- df |>
  group_by(sub_id, group, session, block, x_pos) |>
  summarise(vas_mean = mean(vas_rating, na.rm = TRUE), .groups = "drop")

# ── Group means and SEM ───────────────────────────────────────────────────────
group_stats <- sub_means |>
  group_by(group, session, block, x_pos) |>
  summarise(
    mean_vas = mean(vas_mean, na.rm = TRUE),
    sem_vas  = sd(vas_mean, na.rm = TRUE) / sqrt(sum(!is.na(vas_mean))),
    .groups  = "drop"
  ) |>
  mutate(
    ymin = mean_vas - sem_vas,
    ymax = mean_vas + sem_vas
  )

# ── Session label x positions ─────────────────────────────────────────────────
sess_label_x <- (0:(N_SESSIONS-1)) * (SPACING + 1L) + SPACING / 2

# ── Plot ──────────────────────────────────────────────────────────────────────
p <- ggplot() +

  # Session boundary lines
  geom_vline(xintercept = session_breaks - 0.5,
             linetype = "dashed", colour = "grey60", linewidth = 0.5) +

  # Individual subject lines (faint)
  geom_line(data = sub_means,
            aes(x = x_pos, y = vas_mean, group = sub_id, colour = group),
            alpha = 0.15, linewidth = 0.3) +

  # SEM ribbon — uses group colour via fill mapped to group
  geom_ribbon(data = group_stats,
              aes(x = x_pos, ymin = ymin, ymax = ymax, fill = group),
              alpha = 0.25) +

  # Group mean line
  geom_line(data = group_stats,
            aes(x = x_pos, y = mean_vas, colour = group),
            linewidth = 0.9) +

  # Group mean points
  geom_point(data = group_stats,
             aes(x = x_pos, y = mean_vas, colour = group),
             shape = 21, fill = "white", size = 2, stroke = 0.5) +

  # Scales
  scale_colour_manual(values = GROUP_COLS, labels = group_labels, name = "Group:") +
  scale_fill_manual(values = GROUP_COLS, name = "Group:") +

  guides(
    colour = guide_legend(order = 1, title = "Group"),
    fill   = "none"
  ) +

  # Session labels
  annotate("text",
           x     = sess_label_x,
           y     = 103,
           label = paste("Session", 1:N_SESSIONS),
           size  = 3, colour = "grey30", hjust = 0.5) +

  scale_x_continuous(
    breaks = x_breaks,
    labels = x_labels,
    expand = expansion(mult = c(0.01, 0.01))
  ) +
  scale_y_continuous(
    limits = c(0, 105),
    breaks = seq(0, 100, 25),
    expand = expansion(mult = c(0, 0))
  ) +

  labs(
    title    = "VAS Ratings across Intervention Sessions: Active Blocks Only",
    subtitle = "Mean ± SEM; faint lines = individual subjects",
    x        = "Active block",
    y        = "Mean VAS score ± SEM"
  ) +

  theme_minimal(base_size = 11) +
  theme(
    plot.title         = element_text(face = "bold", size = 13),
    plot.subtitle      = element_text(size = 9, colour = "grey40"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor   = element_blank(),
    panel.grid.major.y = element_line(colour = "grey90"),
    axis.text.x        = element_text(size = 7),
    axis.title         = element_text(size = 10),

    legend.position      = "top",
    legend.justification = "right",
    legend.spacing       = unit(0.05, "cm"),
    legend.box           = "vertical",
    legend.title         = element_text(size = 10),
    legend.text          = element_text(size = 9),
    legend.box.spacing   = unit(1, "cm"),
    legend.margin        = margin(0, 0, 0, 0),
    legend.box.just      = "left",

    plot.margin          = margin(12, 16, 10, 10)
  )

# ── Save ──────────────────────────────────────────────────────────────────────
ggsave(OUT_FILE, plot = p, width = 14, height = 5, dpi = 150)
message("Saved: ", OUT_FILE)

# papelopa_plot_grp_intervention_vas_active_only_bc.R
#
# Baseline-centered, session-level summary of the active blocks (2-15),
# built to be visually comparable to the "Pre-Ratings Only" / "Post-Ratings
# Only" panels in papelopa_plot_grp_intervention_vas_prepost_bc.R: one point
# per session per group (not a block-by-block profile), mean ± SEM, dotted
# zero line, simple per-group least-squares regression across sessions 1-5.
# No individual-subject trajectories.
#
# Per-subject, per-session summary: the mean of that subject's vas_bc across
# all active blocks (2-15) in that session — the active-block analog of "the
# one pre-rating" or "the one post-rating" used in the prepost_bc panels.
# Group mean/SEM is then taken across subjects' session-level summaries.
#
# vas_bc is the within-subject baseline-centered VAS, computed once in
# papelopa_build_master_table.R as vas_rating minus that subject's own
# earliest available pre-block rating (see vas_baseline_session for which
# session supplied it). y = 0 means "same as this subject's own baseline
# pre-rating"; negative means lower, positive means higher. Units stay in
# raw VAS points.
#
# Input:  papelopa_analysis/data/master_table.csv
# Output: derivatives/grp/intervention_vas/papelopa_grp_intervention_vas_active_only_bc.png

library(rprojroot)
library(this.path)
library(dplyr)
library(ggplot2)

PROJECT_ROOT <- find_root(is_rstudio_project, path = this.dir())
source(file.path(PROJECT_ROOT, "config.R"))

# ── Configuration ─────────────────────────────────────────────────────────────
MASTER_TABLE <- file.path(PROJECT_ROOT, "data", "master_table.csv")
OUT_DIR      <- GRP_INTERVENTION_VAS_DIR
OUT_FILE     <- file.path(OUT_DIR, "papelopa_grp_intervention_vas_active_only_bc.png")

N_SESSIONS <- 5L


# ── Load data ─────────────────────────────────────────────────────────────────

master <- read.csv(MASTER_TABLE, stringsAsFactors = FALSE)
if (!dir.exists(OUT_DIR)) dir.create(OUT_DIR, recursive = TRUE)

active <- master |>
  filter(session %in% 1:N_SESSIONS, !is.na(vas_bc),
         group %in% GROUPS_TO_PLOT,
         block_type == "active") |>
  mutate(group = factor(group, levels = GROUPS_TO_PLOT))

# Subject counts per group
n_per_group <- active |>
  group_by(group) |>
  summarise(n = n_distinct(sub_id), .groups = "drop")

group_labels <- setNames(
  paste0(c("Cognition", "Controle", "Exercise"), ", N=",
         n_per_group$n[match(c("cognition", "controle", "exercise"),
                             n_per_group$group)]),
  c("cognition", "controle", "exercise")
)


# ── Per-subject, per-session summary (mean of active blocks 2-15) ───────────

sub_means <- active |>
  group_by(sub_id, group, session) |>
  summarise(bc_mean = mean(vas_bc, na.rm = TRUE), .groups = "drop")

# ── Group mean and SEM per session ───────────────────────────────────────────

group_stats <- sub_means |>
  group_by(group, session) |>
  summarise(
    mean_bc = mean(bc_mean, na.rm = TRUE),
    sem_bc  = sd(bc_mean, na.rm = TRUE) / sqrt(n()),
    .groups = "drop"
  ) |>
  mutate(ymin = mean_bc - sem_bc, ymax = mean_bc + sem_bc)

# ── Data-driven y-axis range (bc isn't bounded 0-100 like raw VAS) ───────────

y_lo  <- min(group_stats$ymin, na.rm = TRUE)
y_hi  <- max(group_stats$ymax, na.rm = TRUE)
y_pad <- 0.12 * (y_hi - y_lo)
Y_LIMITS <- c(y_lo - y_pad, y_hi + y_pad)


# ── Plot ──────────────────────────────────────────────────────────────────────
dodge <- position_dodge(width = 0.5)   # define once, near the top of plot_panel()
p <- ggplot(group_stats, aes(x = session, y = mean_bc, colour = group)) +

  geom_hline(yintercept = 0, linetype = "dotted", colour = "grey40", linewidth = 0.5) +

  # Simple per-group least-squares regression, session 1 to 5
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, linewidth = 0.8) +

  # SEM whiskers and mean points — one point per group per session
  geom_errorbar(aes(ymin = ymin, ymax = ymax), width = 0.15, linewidth = 0.5,
                position = dodge) +
  geom_point(shape = 21, fill = "white", size = 2.5, stroke = 0.6, position = dodge) +
  
  scale_colour_manual(values = GROUP_COLS, labels = group_labels, name = "Group") +

  scale_x_continuous(breaks = 1:N_SESSIONS, labels = paste("Session", 1:N_SESSIONS),
                     expand = expansion(mult = c(0.04, 0.04))) +
  scale_y_continuous(limits = Y_LIMITS, expand = expansion(mult = c(0, 0))) +

  labs(
    title    = "Active-Block VAS (Baseline-Centered) Across Sessions",
    subtitle = "Mean of active blocks (2-15) per subject, offset from own baseline pre-rating, mean ± SEM; 0 = own baseline; line = per-group linear regression, session 1 to 5",
    x        = NULL,
    y        = "Mean VAS, baseline-centered ± SEM"
  ) +

  theme_minimal(base_size = 11) +
  theme(
    plot.title          = element_text(face = "bold", size = 12),
    plot.subtitle       = element_text(size = 8.5, colour = "grey40"),
    panel.grid.major.x  = element_blank(),
    panel.grid.minor    = element_blank(),
    axis.text.x         = element_text(size = 8),
    legend.position     = "top"
  )


# ── Save ──────────────────────────────────────────────────────────────────────

ggsave(OUT_FILE, plot = p, width = 8, height = 5, dpi = 150)
message("Saved: ", OUT_FILE)

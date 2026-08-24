# papelopa_plot_grp_intervention_vas_z.R
#
# Z-scored companion to papelopa_plot_grp_intervention_vas.R. Identical
# design (same x-axis layout, session boundaries, pre/post shading,
# individual subject lines, group SEM ribbon, colour scheme) — the only
# difference is the plotted quantity: vas_z instead of vas_rating.
#
# vas_z is the within-subject z-score of VAS rating (mean 0, SD 1 per
# subject), computed once in papelopa_build_master_table.R across all of
# that subject's ratings. y = 0 means "this subject's own average rating";
# y = 1 means "one of this subject's own SDs above their average". This
# view is about the *shape* of each group's trajectory relative to each
# subject's own typical range — it does not preserve absolute VAS levels,
# so don't read group differences here as "who reported more pain/effect
# in absolute terms" (use the raw-VAS version of this plot for that).
#
# Unit: one rating per block per session per subject.
# X-axis: blocks 1-16 per session (labelled "pre", 1-14, "post"),
#         dashed vertical lines between sessions, gap around pre/post.
# Y-axis: Mean within-subject VAS z-score ± SEM
# Groups: cognition, controle, exercise — coloured lines with SEM ribbon
# Individual subject lines shown behind group mean.
# Points: shape 21 (filled circle); fill = white (active), yellow (pre), orange (post)
#
# Input:  papelopa_analysis/data/master_table.csv
# Output: derivatives/grp/intervention_vas/papelopa_grp_intervention_vas_z.png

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
OUT_FILE     <- file.path(OUT_DIR, "papelopa_grp_intervention_vas_z.png")


N_BLOCKS   <- 16L
N_SESSIONS <- 5L
SPACING    <- N_BLOCKS + 2L  # extra 2 units for gap around pre/post


# ── Load and prepare data ─────────────────────────────────────────────────────
master <- read.csv(MASTER_TABLE, stringsAsFactors = FALSE)

if (!dir.exists(OUT_DIR)) dir.create(OUT_DIR, recursive = TRUE)

df <- master |>
  filter(session %in% 1:N_SESSIONS, !is.na(vas_z),
         group %in% GROUPS_TO_PLOT) |>
  mutate(
    group = factor(group, levels = GROUPS_TO_PLOT),
    x_pos = (session - 1) * (SPACING + 1L) + case_when(
      block == 1  ~ 1L,
      block == 16 ~ SPACING,
      TRUE        ~ block + 1L   # active blocks 2-15 → positions 3-16
    ),
    block_label = case_when(
      block == 1  ~ "pre",
      block == 16 ~ "post",
      TRUE        ~ as.character(block - 1)
    ),
    pt_type = case_when(
      block == 1  ~ "pre",
      block == 16 ~ "post",
      TRUE        ~ "active"
    )
  )

# ── Session boundaries ────────────────────────────────────────────────────────
session_breaks <- (SPACING + 1L) * 1:(N_SESSIONS - 1) + 0.5

# ── X-axis breaks and labels ──────────────────────────────────────────────────
x_breaks <- unlist(lapply(0:(N_SESSIONS - 1), function(s) {
  c(1L, 3L:N_BLOCKS, SPACING) + s * (SPACING + 1L)
}))
x_labels <- rep(c("pre", as.character(1:14), "post"), N_SESSIONS)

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
  summarise(z_mean = mean(vas_z, na.rm = TRUE), .groups = "drop")

# ── Group means and SEM ───────────────────────────────────────────────────────
group_stats <- sub_means |>
  group_by(group, session, block, x_pos) |>
  summarise(
    mean_z = mean(z_mean, na.rm = TRUE),
    sem_z  = sd(z_mean, na.rm = TRUE) / sqrt(sum(!is.na(z_mean))),
    .groups  = "drop"
  ) |>
  mutate(
    ymin    = mean_z - sem_z,
    ymax    = mean_z + sem_z,
    pt_type = case_when(
      block == 1  ~ "pre",
      block == 16 ~ "post",
      TRUE        ~ "active"
    )
  )

# ── Y-axis range (data-driven, since z isn't bounded like raw VAS) ───────────
y_lo <- min(group_stats$ymin, sub_means$z_mean, na.rm = TRUE)
y_hi <- max(group_stats$ymax, sub_means$z_mean, na.rm = TRUE)
y_pad <- 0.1 * (y_hi - y_lo)
y_limits    <- c(y_lo - y_pad, y_hi + y_pad * 2.2)   # extra headroom for session labels
y_label_pos <- y_hi + y_pad * 1.4

# ── Pre/post shading rects ────────────────────────────────────────────────────
pre_rects <- data.frame(
  xmin = (0:(N_SESSIONS-1)) * (SPACING + 1L) + 0.5,
  xmax = (0:(N_SESSIONS-1)) * (SPACING + 1L) + 1.5
)
post_rects <- data.frame(
  xmin = (0:(N_SESSIONS-1)) * (SPACING + 1L) + SPACING - 0.5,
  xmax = (0:(N_SESSIONS-1)) * (SPACING + 1L) + SPACING + 0.5
)

# ── Session label x positions ─────────────────────────────────────────────────
sess_label_x <- (0:(N_SESSIONS-1)) * (SPACING + 1L) + SPACING / 2

# ── Plot ──────────────────────────────────────────────────────────────────────
p <- ggplot() +

  # Session boundary lines
  geom_vline(xintercept = session_breaks - 0.5,
             linetype = "dashed", colour = "grey60", linewidth = 0.5) +

  # Pre/post shading
  geom_rect(data = pre_rects,
            aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf),
            fill = "grey90", alpha = 0.5, inherit.aes = FALSE) +
  geom_rect(data = post_rects,
            aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf),
            fill = "grey90", alpha = 0.5, inherit.aes = FALSE) +

  # Zero line — each subject's own average rating
  geom_hline(yintercept = 0, linetype = "dotted", colour = "grey40", linewidth = 0.5) +

  # Individual subject lines (faint)
  geom_line(data = sub_means,
            aes(x = x_pos, y = z_mean, group = sub_id, colour = group),
            alpha = 0.15, linewidth = 0.3) +

  # SEM ribbon — fill derived from the same group colour (after_scale), so
  # it shares the "Group:" legend below instead of needing its own fill scale
  geom_ribbon(data = group_stats,
              aes(x = x_pos, ymin = ymin, ymax = ymax,
                  colour = group, fill = after_scale(colour)),
              alpha = 0.25, linewidth = 0) +

  # Group mean line
  geom_line(data = group_stats,
            aes(x = x_pos, y = mean_z, colour = group),
            linewidth = 0.9) +

  # Group mean points — colour = group (border), fill = block type
  geom_point(data = group_stats,
             aes(x = x_pos, y = mean_z, colour = group, fill = pt_type),
             shape = 21, size = 2, stroke = 0.5) +

  # Scales — "Group:" (colour, shared by lines/ribbon/point border) and
  # "Block type:" (fill, point interior only) are independent legends
  scale_colour_manual(values = GROUP_COLS, labels = group_labels, name = "Group:") +
  scale_fill_manual(
    values = c(active = "white", pre = COL_PRE, post = COL_POST),
    name   = "Block type:"
  ) +
  guides(
    colour = guide_legend(order = 1, title = "Group"),
    fill   = guide_legend(order = 2, title = "Block type",
                          override.aes = list(colour = "grey30"))
  ) +

  # Session labels
  annotate("text",
           x     = sess_label_x,
           y     = y_label_pos,
           label = paste("Session", 1:N_SESSIONS),
           size  = 3, colour = "grey30", hjust = 0.5) +

  scale_x_continuous(
    breaks = x_breaks,
    labels = x_labels,
    expand = expansion(mult = c(0.01, 0.01))
  ) +
  scale_y_continuous(
    limits = y_limits,
    expand = expansion(mult = c(0, 0))
  ) +

  labs(
    title    = "Z-Scored VAS Ratings across Intervention Sessions",
    subtitle = "Within-subject z-score, mean ± SEM; 0 = subject's own average rating; grey shading = pre/post blocks; faint lines = individual subjects",
    x        = "Block",
    y        = "Mean VAS z-score ± SEM"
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
    legend.box.spacing   = unit(1, "cm"),
    legend.margin        = margin(0, 0, 0, 0),
    legend.box.just      = "left",
    legend.title         = element_text(size = 10),
    legend.text          = element_text(size = 9),

    plot.margin          = margin(12, 16, 10, 10)
  )

# ── Save ──────────────────────────────────────────────────────────────────────
ggsave(OUT_FILE, plot = p, width = 14, height = 5, dpi = 150)
message("Saved: ", OUT_FILE)

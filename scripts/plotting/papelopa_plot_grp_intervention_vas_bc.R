# papelopa_plot_grp_intervention_vas_bc.R
#
# Baseline-centered companion to papelopa_plot_grp_intervention_vas.R.
# Same full within-session profile (all 16 blocks per session, 5 sessions,
# pre/post shading, individual subject lines behind group mean ± SEM ribbon)
# — the only difference is the plotted quantity: vas_bc instead of vas_rating.
#
# vas_bc is the within-subject baseline-centered VAS, computed once in
# papelopa_build_master_table.R as vas_rating minus that subject's own first
# pre-block rating (session 1, block 1 — collected before any active-block/
# intervention exposure). y = 0 means "same as this subject's first
# pre-rating"; negative means lower, positive means higher. Units stay in
# raw VAS points, so a "10-point drop" here still means what it sounds like.
#
# Unlike a vas_z version of this plot would (pooled mean/SD across ALL of a
# subject's ratings, including the very active/post blocks under comparison),
# vas_bc anchors to a single, fixed, pre-treatment reference, so an
# intervention effect can't be partly absorbed into the normalization
# itself. Use this version when that circularity is the concern; use the
# raw-VAS version (papelopa_plot_grp_intervention_vas.R) for absolute-level
# comparisons between groups. Y-axis range is data-driven here (bc isn't
# bounded 0-100 the way raw VAS is).
#
# Input:  papelopa_analysis/data/master_table.csv
# Output: derivatives/grp/intervention_vas/papelopa_grp_intervention_vas_bc.png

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
OUT_FILE     <- file.path(OUT_DIR, "papelopa_grp_intervention_vas_bc.png")


N_BLOCKS   <- 16L
N_SESSIONS <- 5L
SPACING    <- N_BLOCKS + 2L  # extra 2 units for gap around pre/post



# ── Load and prepare data ─────────────────────────────────────────────────────
master <- read.csv(MASTER_TABLE, stringsAsFactors = FALSE)

if (!dir.exists(OUT_DIR)) dir.create(OUT_DIR, recursive = TRUE)

df <- master |>
  filter(session %in% 1:N_SESSIONS, !is.na(vas_bc),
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
  summarise(bc_mean = mean(vas_bc, na.rm = TRUE), .groups = "drop")

# ── Group means and SEM ───────────────────────────────────────────────────────
group_stats <- sub_means |>
  group_by(group, session, block, x_pos) |>
  summarise(
    mean_bc = mean(bc_mean, na.rm = TRUE),
    sem_bc  = sd(bc_mean, na.rm = TRUE) / sqrt(sum(!is.na(bc_mean))),
    .groups  = "drop"
  ) |>
  mutate(
    ymin    = mean_bc - sem_bc,
    ymax    = mean_bc + sem_bc,
    pt_type = case_when(
      block == 1  ~ "pre",
      block == 16 ~ "post",
      TRUE        ~ "active"
    )
  )

# ── Data-driven y-axis range (bc isn't bounded 0-100 like raw VAS) ───────────
y_lo  <- min(group_stats$ymin, na.rm = TRUE)
y_hi  <- max(group_stats$ymax, na.rm = TRUE)
y_pad <- 0.12 * (y_hi - y_lo)
Y_LIMITS    <- c(y_lo - y_pad, y_hi + y_pad * 2.2)
Y_LABEL_POS <- y_hi + y_pad * 1.4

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

  # Reference line: 0 = subject's own first pre-rating
  geom_hline(yintercept = 0, linetype = "dotted", colour = "grey40", linewidth = 0.5) +

  # Individual subject lines (faint)
  geom_line(data = sub_means,
            aes(x = x_pos, y = bc_mean, group = sub_id, colour = group),
            alpha = 0.15, linewidth = 0.3) +

  # SEM ribbon — uses group colour via fill mapped to group
  geom_ribbon(data = group_stats,
              aes(x = x_pos, ymin = ymin, ymax = ymax, fill = group),
              alpha = 0.25) +

  # Group mean line
  geom_line(data = group_stats,
            aes(x = x_pos, y = mean_bc, colour = group),
            linewidth = 0.9) +

  # Group mean points — colour = group, fill = block type
  geom_point(data = group_stats,
             aes(x = x_pos, y = mean_bc, colour = group, fill = pt_type),
             shape = 21, size = 2, stroke = 0.5) +

  # Scales
  scale_colour_manual(values = GROUP_COLS, labels = group_labels, name = "Group:") +
  scale_fill_manual(
    values = c("active" = "white", "pre" = COL_PRE, "post" = COL_POST,
               "cognition" = "#2471A3", "controle" = "#717D7E", "exercise" = "#1E8449"),
    name   = "Block type:",
    # Also need ribbon fill — handled via group colour above for geom_ribbon

    # # Limit fill legend to block type values only
    # limits = c("active", "pre", "post")
  ) +

  # control the order and placement
  guides(
    colour = guide_legend(order = 1, title = "Group"),
    fill   = guide_legend(order = 2, title = "Block type")
  ) +


  # Session labels
  annotate("text",
           x     = sess_label_x,
           y     = Y_LABEL_POS,
           label = paste("Session", 1:N_SESSIONS),
           size  = 3, colour = "grey30", hjust = 0.5) +

  scale_x_continuous(
    breaks = x_breaks,
    labels = x_labels,
    expand = expansion(mult = c(0.01, 0.01))
  ) +
  scale_y_continuous(
    limits = Y_LIMITS,
    expand = expansion(mult = c(0, 0))
  ) +

  labs(
    title    = "VAS Ratings across Intervention Sessions (Baseline-Centered)",
    subtitle = "Offset from first pre-rating, mean ± SEM; 0 = session-1 pre-rating; grey shading = pre/post blocks; faint lines = individual subjects",
    x        = "Block",
    y        = "Mean VAS, baseline-centered ± SEM"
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
    legend.box.spacing = unit(1, "cm"),
    legend.margin      = margin(0, 0, 0, 0),
    legend.box.just    = "left",

    plot.margin          = margin(12, 16, 10, 10)
  )

# ── Save ──────────────────────────────────────────────────────────────────────
ggsave(OUT_FILE, plot = p, width = 14, height = 5, dpi = 150)
message("Saved: ", OUT_FILE)

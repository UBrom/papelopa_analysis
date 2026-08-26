# papelopa_plot_grp_intervention_vas_prepost_bc.R
#
# Baseline-centered companion to papelopa_plot_grp_intervention_vas_prepost.R.
# Same three-panel design (pre+post / pre only / post only, across sessions,
# between groups, per-group linear regression, mean ± SEM) — the only
# difference is the plotted quantity: vas_bc instead of vas_rating.
#
# vas_bc is the within-subject baseline-centered VAS, computed once in
# papelopa_build_master_table.R as vas_rating minus that subject's own first
# pre-block rating (session 1, block 1 — collected before any active-block/
# intervention exposure). y = 0 means "same as this subject's first
# pre-rating"; negative means lower, positive means higher. Units stay in
# raw VAS points.
#
# Unlike the vas_z companion (papelopa_plot_grp_intervention_vas_prepost_z.R),
# which scales by a pooled mean/SD across ALL of a subject's ratings —
# including the very active/post blocks under comparison — vas_bc anchors to
# a single, fixed, pre-treatment reference, so an intervention effect can't
# be partly absorbed into the normalization itself. Use this version when
# the concern is exactly that circularity; use the raw-VAS version for
# absolute-level comparisons between groups.
#
# Input:  papelopa_analysis/data/master_table.csv
# Output: derivatives/grp/intervention_vas/papelopa_grp_intervention_vas_prepost_bc.png

library(rprojroot)
library(this.path)
library(dplyr)
library(ggplot2)
library(patchwork)

PROJECT_ROOT <- find_root(is_rstudio_project, path = this.dir())
source(file.path(PROJECT_ROOT, "config.R"))

# ── Configuration ─────────────────────────────────────────────────────────────
MASTER_TABLE <- file.path(PROJECT_ROOT, "data", "master_table.csv")
OUT_DIR      <- GRP_INTERVENTION_VAS_DIR
OUT_FILE     <- file.path(OUT_DIR, "papelopa_grp_intervention_vas_prepost_bc.png")

N_SESSIONS  <- 5L
PRE_BLOCK   <- 1L
POST_BLOCK  <- 16L


# ── Load data ─────────────────────────────────────────────────────────────────

master <- read.csv(MASTER_TABLE, stringsAsFactors = FALSE)
if (!dir.exists(OUT_DIR)) dir.create(OUT_DIR, recursive = TRUE)

prepost <- master |>
  filter(session %in% 1:N_SESSIONS, !is.na(vas_bc),
         group %in% GROUPS_TO_PLOT,
         block %in% c(PRE_BLOCK, POST_BLOCK)) |>
  mutate(
    group   = factor(group, levels = GROUPS_TO_PLOT),
    pt_type = if_else(block == PRE_BLOCK, "pre", "post")
  )

# Subject counts per group (based on all pre/post data, shared across panels)
n_per_group <- prepost |>
  group_by(group) |>
  summarise(n = n_distinct(sub_id), .groups = "drop")

group_labels <- setNames(
  paste0(c("Cognition", "Controle", "Exercise"), ", N=",
         n_per_group$n[match(c("cognition", "controle", "exercise"),
                             n_per_group$group)]),
  c("cognition", "controle", "exercise")
)


# ── Per-panel data prep ─────────────────────────────────────────────────────

#' Build group mean ± SEM points (with x positions) for one panel.
#' mode: "both" (pre+post per session), "pre", or "post"
build_panel_data <- function(mode) {
  blocks <- switch(mode, both = c(PRE_BLOCK, POST_BLOCK),
                          pre  = PRE_BLOCK,
                          post = POST_BLOCK)

  sub_means <- prepost |>
    filter(block %in% blocks) |>
    group_by(sub_id, group, session, block, pt_type) |>
    summarise(bc_mean = mean(vas_bc, na.rm = TRUE), .groups = "drop")

  group_stats <- sub_means |>
    group_by(group, session, block, pt_type) |>
    summarise(
      mean_bc = mean(bc_mean, na.rm = TRUE),
      sem_bc  = sd(bc_mean, na.rm = TRUE) / sqrt(n()),
      .groups  = "drop"
    ) |>
    mutate(ymin = mean_bc - sem_bc, ymax = mean_bc + sem_bc)

  if (mode == "both") {
    # 3 x-units per session: pre @ +1, post @ +2, gap @ +3
    group_stats <- group_stats |>
      mutate(x_pos = (session - 1) * 3 + if_else(pt_type == "pre", 1, 2))
    x_breaks       <- unlist(lapply(0:(N_SESSIONS - 1), function(s) c(1, 2) + s * 3))
    x_labels       <- rep(c("pre", "post"), N_SESSIONS)
    session_breaks <- (1:(N_SESSIONS - 1)) * 3
    sess_label_x   <- (0:(N_SESSIONS - 1)) * 3 + 1.5
  } else {
    group_stats    <- group_stats |> mutate(x_pos = session)
    x_breaks       <- 1:N_SESSIONS
    x_labels       <- paste("Session", 1:N_SESSIONS)
    session_breaks <- NULL
    sess_label_x   <- NULL
  }

  list(group_stats = group_stats, x_breaks = x_breaks, x_labels = x_labels,
       session_breaks = session_breaks, sess_label_x = sess_label_x)
}


# ── Shared y-axis range across all 3 panels (data-driven; bc isn't 0-100) ───

pdata_both <- build_panel_data("both")
pdata_pre  <- build_panel_data("pre")
pdata_post <- build_panel_data("post")

all_gs <- bind_rows(pdata_both$group_stats, pdata_pre$group_stats, pdata_post$group_stats)
y_lo   <- min(all_gs$ymin, na.rm = TRUE)
y_hi   <- max(all_gs$ymax, na.rm = TRUE)
y_pad  <- 0.12 * (y_hi - y_lo)
Y_LIMITS    <- c(y_lo - y_pad, y_hi + y_pad * 2.2)
Y_LABEL_POS <- y_hi + y_pad * 1.4


# ── Panel plot ────────────────────────────────────────────────────────────────

plot_panel <- function(pdata, title, subtitle) {
  gs <- pdata$group_stats
  dodge <- position_dodge(width = 0.5)   # define once, near the top of plot_panel()

  p <- ggplot(gs, aes(x = x_pos, y = mean_bc, colour = group))

  if (!is.null(pdata$session_breaks)) {
    p <- p + geom_vline(xintercept = pdata$session_breaks,
                         linetype = "dashed", colour = "grey70", linewidth = 0.4)
  }

  p <- p +
    geom_hline(yintercept = 0, linetype = "dotted", colour = "grey40", linewidth = 0.5) +
    # Linear regression per group, spanning that group's first-to-last point
    geom_smooth(method = "lm", formula = y ~ x, se = FALSE, linewidth = 0.8) +
    # SEM whiskers on every mean point
    
    geom_errorbar(aes(ymin = ymin, ymax = ymax), width = 0.15, linewidth = 0.5,
                  position = dodge) +
    
    # Mean points — border = group colour, fill = pre/post
    geom_point(aes(fill = pt_type), shape = 21, size = 2.5, stroke = 0.6,
               position = dodge) +

    scale_colour_manual(values = GROUP_COLS, labels = group_labels, name = "Group") +
    # pre/post fill is redundant with the x-axis labels below — no separate legend
    scale_fill_manual(values = c(pre = COL_PRE, post = COL_POST), guide = "none") +

    scale_x_continuous(breaks = pdata$x_breaks, labels = pdata$x_labels,
                       expand = expansion(mult = c(0.04, 0.04))) +
    scale_y_continuous(limits = Y_LIMITS, expand = expansion(mult = c(0, 0))) +

    labs(title = title, subtitle = subtitle, x = NULL,
         y = "Mean VAS, baseline-centered ± SEM") +

    theme_minimal(base_size = 11) +
    theme(
      plot.title          = element_text(face = "bold", size = 12),
      plot.subtitle       = element_text(size = 8.5, colour = "grey40"),
      panel.grid.major.x  = element_blank(),
      panel.grid.minor    = element_blank(),
      axis.text.x         = element_text(size = 8),
      legend.position     = "top"
    )

  if (!is.null(pdata$sess_label_x)) {
    p <- p + annotate("text", x = pdata$sess_label_x, y = Y_LABEL_POS,
                      label = paste("Session", 1:N_SESSIONS),
                      size = 3, colour = "grey30", hjust = 0.5)
  }

  p
}


# ── Build the 3 panels ──────────────────────────────────────────────────────

p_both <- plot_panel(
  pdata_both,
  title    = "Pre & Post VAS (Baseline-Centered) Across Sessions",
  subtitle = "Offset from first pre-rating, mean ± SEM; 0 = session-1 pre-rating; line = per-group linear regression"
)

p_pre <- plot_panel(
  pdata_pre,
  title    = "Pre-Ratings Only (Baseline-Centered), Across Sessions",
  subtitle = "Offset from first pre-rating, mean ± SEM; line = per-group linear regression, session 1 to 5"
)

p_post <- plot_panel(
  pdata_post,
  title    = "Post-Ratings Only (Baseline-Centered), Across Sessions",
  subtitle = "Offset from first pre-rating, mean ± SEM; line = per-group linear regression, session 1 to 5"
)


# ── Combine and save ──────────────────────────────────────────────────────────

combined <- (p_both / p_pre / p_post) +
  plot_layout(guides = "collect") &
  theme(legend.position = "top")

ggsave(OUT_FILE, combined, width = 12, height = 13, dpi = 150)
message("Saved: ", OUT_FILE)

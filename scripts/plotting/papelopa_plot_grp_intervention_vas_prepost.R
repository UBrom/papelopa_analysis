# papelopa_plot_grp_intervention_vas_prepost.R
#
# Group-level pre/post VAS trends across intervention sessions.
# Companion to papelopa_plot_grp_intervention_vas.R (which shows the full
# session profile including active blocks 2-15). This script asks a
# narrower question: how do just the pre- and post-block ratings move
# across the 5 sessions, per group?
#
# Three stacked panels (same colour scheme as the full-profile plot):
#   1. Pre AND post ratings, across sessions, between groups
#   2. Pre ratings only, across sessions, between groups
#   3. Post ratings only, across sessions, between groups
#
# Each panel shows group mean ± SEM at every timepoint, plus one linear
# regression line per group fit on those group-mean points (so the line
# runs from the group's first plotted point to its last).
#
# Input:  papelopa_analysis/data/master_table.csv
# Output: derivatives/grp/intervention_vas/papelopa_grp_intervention_vas_prepost.png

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
OUT_FILE     <- file.path(OUT_DIR, "papelopa_grp_intervention_vas_prepost.png")

N_SESSIONS  <- 5L
PRE_BLOCK   <- 1L
POST_BLOCK  <- 16L


# ── Load data ─────────────────────────────────────────────────────────────────

master <- read.csv(MASTER_TABLE, stringsAsFactors = FALSE)
if (!dir.exists(OUT_DIR)) dir.create(OUT_DIR, recursive = TRUE)

prepost <- master |>
  filter(session %in% 1:N_SESSIONS, !is.na(vas_rating),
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
    summarise(vas_mean = mean(vas_rating, na.rm = TRUE), .groups = "drop")

  group_stats <- sub_means |>
    group_by(group, session, block, pt_type) |>
    summarise(
      mean_vas = mean(vas_mean, na.rm = TRUE),
      sem_vas  = sd(vas_mean, na.rm = TRUE) / sqrt(n()),
      .groups  = "drop"
    ) |>
    mutate(ymin = mean_vas - sem_vas, ymax = mean_vas + sem_vas)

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


# ── Panel plot ────────────────────────────────────────────────────────────────

plot_panel <- function(pdata, title, subtitle) {
  gs <- pdata$group_stats
  dodge <- position_dodge(width = 0.5)   # define once, near the top of plot_panel()
  
  p <- ggplot(gs, aes(x = x_pos, y = mean_vas, colour = group))

  if (!is.null(pdata$session_breaks)) {
    p <- p + geom_vline(xintercept = pdata$session_breaks,
                         linetype = "dashed", colour = "grey70", linewidth = 0.4)
  }

  p <- p +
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
    scale_y_continuous(limits = c(0, 105), breaks = seq(0, 100, 25),
                       expand = expansion(mult = c(0, 0))) +

    labs(title = title, subtitle = subtitle, x = NULL, y = "Mean VAS ± SEM") +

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
    p <- p + annotate("text", x = pdata$sess_label_x, y = 103,
                      label = paste("Session", 1:N_SESSIONS),
                      size = 3, colour = "grey30", hjust = 0.5)
  }

  p
}


# ── Build the 3 panels ──────────────────────────────────────────────────────

p_both <- plot_panel(
  build_panel_data("both"),
  title    = "Pre & Post VAS Ratings Across Sessions",
  subtitle = "Mean ± SEM per group; line = per-group linear regression, first to last rating"
)

p_pre <- plot_panel(
  build_panel_data("pre"),
  title    = "Pre-Ratings Only, Across Sessions",
  subtitle = "Mean ± SEM per group; line = per-group linear regression, session 1 to 5"
)

p_post <- plot_panel(
  build_panel_data("post"),
  title    = "Post-Ratings Only, Across Sessions",
  subtitle = "Mean ± SEM per group; line = per-group linear regression, session 1 to 5"
)


# ── Combine and save ──────────────────────────────────────────────────────────

combined <- (p_both / p_pre / p_post) +
  plot_layout(guides = "collect") &
  theme(legend.position = "top")

ggsave(OUT_FILE, combined, width = 12, height = 13, dpi = 150)
message("Saved: ", OUT_FILE)

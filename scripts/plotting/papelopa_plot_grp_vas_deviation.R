# papelopa_plot_grp_vas_deviation.R
#
# Group-level violin plot of pre/post VAS deviation from each subject's own
# active-block mean, by intervention group.
# Baseline: per-session active mean (block -> session mean -> per-session
# deviation = pre/post session mean - active session mean -> subject mean
# deviation across sessions -> group summary).
# Y-axis: Mean deviation from active ± SEM (VAS units, signed)
# Groups: cognition, controle, exercise (violin fill)
# Block type: pre / post (point + pointrange colour)
# Individual subject mean deviations shown as jittered points behind summary.
#
# Input:  papelopa_analysis/data/master_table.csv
# Output: derivatives/grp/deviation_vas/papelopa_grp_vas_deviation.png

library(rprojroot)
library(this.path)
library(dplyr)
library(tidyr)
library(ggplot2)

PROJECT_ROOT <- find_root(is_rstudio_project, path = this.dir())
source(file.path(PROJECT_ROOT, "config.R"))

# ── Configuration ─────────────────────────────────────────────────────────────
MASTER_TABLE <- file.path(PROJECT_ROOT, "data", "master_table.csv")
OUT_DIR      <- GRP_VAS_DEVIATION_DIR
OUT_FILE     <- file.path(OUT_DIR, "papelopa_grp_vas_deviation.png")

# ── Colours ───────────────────────────────────────────────────────────────────
GROUP_COLS_ALL <- c(
  cognition = "#2471A3",
  controle  = "#717D7E",
  exercise  = "#1E8449"
)
COL_PRE  <- "#F4D03F"
COL_POST <- "#E67E22"
BLOCK_COLS <- c(pre = COL_PRE, post = COL_POST)

# ── Groups to include ─────────────────────────────────────────────
# Uncomment the line you want:
# GROUPS_TO_PLOT <- c("controle")
GROUPS_TO_PLOT <- c("controle", "cognition")
# GROUPS_TO_PLOT <- c("controle", "cognition", "exercise")

GROUP_COLS <- GROUP_COLS_ALL[GROUPS_TO_PLOT]

# ── Load and prepare data ─────────────────────────────────────────────────────
master <- read.csv(MASTER_TABLE, stringsAsFactors = FALSE)

if (!dir.exists(OUT_DIR)) dir.create(OUT_DIR, recursive = TRUE)

df <- master |>
  filter(!is.na(vas_rating),
         block_type %in% c("pre", "active", "post"),
         group %in% GROUPS_TO_PLOT) |>
  mutate(group = factor(group, levels = GROUPS_TO_PLOT))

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

# ── block -> session mean (per block_type) ─────────────────────────────────────
session_means <- df |>
  group_by(sub_id, group, session, block_type) |>
  summarise(session_mean = mean(vas_rating, na.rm = TRUE), .groups = "drop")

# ── per-session deviation from that session's own active mean ─────────────────
session_wide <- session_means |>
  pivot_wider(names_from = block_type, values_from = session_mean) |>
  filter(!is.na(active)) |>
  mutate(pre_dev = pre - active, post_dev = post - active)

session_dev <- session_wide |>
  select(sub_id, group, session, pre_dev, post_dev) |>
  pivot_longer(cols = c(pre_dev, post_dev),
               names_to = "block_type", values_to = "deviation") |>
  mutate(block_type = recode(block_type, pre_dev = "pre", post_dev = "post")) |>
  filter(!is.na(deviation))

# ── session -> subject mean deviation ──────────────────────────────────────────
sub_dev <- session_dev |>
  group_by(sub_id, group, block_type) |>
  summarise(dev_mean = mean(deviation, na.rm = TRUE), .groups = "drop") |>
  mutate(block_type = factor(block_type, levels = c("pre", "post")))

# ── subject -> group summary ────────────────────────────────────────────────────
group_stats <- sub_dev |>
  group_by(group, block_type) |>
  summarise(
    mean_dev = mean(dev_mean, na.rm = TRUE),
    sem_dev  = sd(dev_mean, na.rm = TRUE) / sqrt(sum(!is.na(dev_mean))),
    .groups  = "drop"
  ) |>
  mutate(ymin = mean_dev - sem_dev, ymax = mean_dev + sem_dev)

# ── Plot ──────────────────────────────────────────────────────────────────────
p <- ggplot() +

  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50", linewidth = 0.5) +

  # Violin per group per block type — fill = group
  geom_violin(data = sub_dev,
              aes(x = block_type, y = dev_mean, fill = group),
              position = position_dodge(width = 0.8),
              alpha = 0.25, colour = NA, trim = FALSE) +

  # Individual subject mean deviations (faint jittered points) — colour = block type
  geom_point(data = sub_dev,
             aes(x = block_type, y = dev_mean, colour = block_type, group = group),
             position = position_jitterdodge(jitter.width = 0.1, dodge.width = 0.8),
             alpha = 0.4, size = 1.3) +

  # Group mean ± SEM — colour = block type
  geom_pointrange(data = group_stats,
                   aes(x = block_type, y = mean_dev, ymin = ymin, ymax = ymax,
                       colour = block_type, group = group),
                   position = position_dodge(width = 0.8),
                   linewidth = 0.6, size = 0.4) +

  scale_fill_manual(values = GROUP_COLS, labels = group_labels, name = "Group:") +
  scale_colour_manual(values = BLOCK_COLS, name = "Block type:") +

  labs(
    title    = "VAS Deviation from Active-Block Mean: Pre / Post, by Group",
    subtitle = "Mean \u00b1 SEM; violins = group, points = block type; dashed line = no deviation from active",
    x        = "Block type",
    y        = "Deviation from active mean (VAS units)"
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
ggsave(OUT_FILE, plot = p, width = 8, height = 5.5, dpi = 150)
message("Saved: ", OUT_FILE)

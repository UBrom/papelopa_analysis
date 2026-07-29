# scripts/plotting/papelopa_plot_indiv_nback.R
#
# Plots n-back hit-rate and false-alarm-rate for a single subject.
# Unit: one rate per active block per session (cognition group only).
# X-axis: block (2-15, the 14 active n-back blocks)
# Y-axis: rate (0-1) — hit-rate = hits / n_targets, false-rate = false / n_nontargets
# Facets: one panel per session
#
# Input:  data/master_table.csv
# Output: derivatives/indiv/nback/<sub_id>_nback.png
#
# Run from RStudio with SUB_ID set at the top.
library(rprojroot)
library(this.path)
library(dplyr)
library(tidyr)
library(ggplot2)

# ── Configuration ─────────────────────────────────────────────────────────────
PROJECT_ROOT <- find_root(is_rstudio_project, path = this.dir())
source(file.path(PROJECT_ROOT, "config.R"))
MASTER_TABLE <- file.path(PROJECT_ROOT, "data", "master_table.csv")
OUT_DIR      <- NBACK_PLOTS_DIR

if (!exists("SKIP_INDIV_PROMPT") || !SKIP_INDIV_PROMPT) {
  # Interactive prompt (your existing code)
  SELECTED_SUB <- readline(prompt = "Enter subject ID (e.g., 001): ")
  SELECTED_SUB <- sprintf("%03d", as.numeric(SELECTED_SUB))
}

# ── Colours ───────────────────────────────────────────────────────────────────
RATE_COLS <- c(
  "Hit rate"   = "#2471A3",
  "False rate" = "#C0392B"
)

# ── Load and prepare data ─────────────────────────────────────────────────────
master <- read.csv(MASTER_TABLE, stringsAsFactors = FALSE)

if (!dir.exists(OUT_DIR)) dir.create(OUT_DIR, recursive = TRUE)

df <- master |>
  filter(sub_id == paste0("sub-", SELECTED_SUB),
         group == "cognition",
         block_type == "active") |>
  select(session, block, nback_hits, nback_false) |>
  pivot_longer(cols = c(nback_hits, nback_false),
               names_to  = "metric",
               values_to = "rate") |>
  mutate(
    metric = recode(metric,
                    nback_hits  = "Hit rate",
                    nback_false = "False rate")
  )

if (nrow(df) == 0 || all(is.na(df$rate))) {
  stop("No n-back data found for ", SELECTED_SUB,
       " — check sub_id, group (must be 'cognition'), and that master_table.csv is up to date.")
}

# ── Plot ────────────────────────────────────────────────────────────────────
p <- ggplot(df, aes(x = block, y = rate, colour = metric)) +
  geom_line(na.rm = TRUE) +
  geom_point(na.rm = TRUE, size = 1.8) +
  facet_wrap(~ session, ncol = 5, labeller = labeller(session = function(x) paste0("Session ", x))) +
  scale_colour_manual(values = RATE_COLS, name = NULL) +
  scale_x_continuous(breaks = 2:15) +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.25)) +
  labs(
    title = paste0("sub-", SELECTED_SUB, " — n-back performance"),
    x = "Block",
    y = "Rate"
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    panel.grid.minor = element_blank(),
    strip.text = element_text(face = "bold")
  )

out_file <- file.path(OUT_DIR, paste0("sub-", SELECTED_SUB, "_nback.png"))
ggsave(out_file, p, width = 14, height = 4, dpi = 150)
message("Saved: ", out_file)

p

# =============================================================================
# poc/scripts/papelopa_cpar_condition_comparison.R
# Compare CPAR pressure waveforms across the three intervention conditions
# on a continuous session timeline, showing all peaks, ISI, and ITI.
#
# Proof-of-concept: sub-100 (exercise), sub-101 (cognition), sub-102 (control)
# all at ~60 kPa, 1 block, 6 peaks.
# =============================================================================
library(rprojroot)
library(this.path)
PROJECT_ROOT <- find_root(is_rstudio_project, path = this.dir())
source(file.path(PROJECT_ROOT, "config.R"))
source(file.path(PROJECT_ROOT, "R", "papelopa_cpar_helpers.R"))


library(ggplot2)
library(dplyr)

# --- Configuration -----------------------------------------------------------

subjects_df <- data.frame(
  id        = c("sub100", "sub101", "sub102"),
  condition = c("Exercise", "Cognition", "Control"),
  stringsAsFactors = FALSE
)

CONDITION_COLOURS <- c(
  "Exercise"  = "#E41A1C",
  "Cognition" = "#377EB8",
  "Control"   = "#4DAF4A"
)

# --- Load data ---------------------------------------------------------------

cat("Loading CPAR data...\n")

df <- load_cpar_subjects(subjects_df, CPAR_TESTDATA_DIR)

if (nrow(df) == 0) stop("No data loaded. Check CPAR_TESTDATA_DIR in config.R.")

# Left arm only (always used for intervention)
df <- filter(df, arm == "left")

df$condition <- factor(df$condition, levels = c("Exercise", "Cognition", "Control"))

cat(sprintf("\nLoaded %d rows | %d subjects | %d peaks\n",
            nrow(df), n_distinct(df$subject), n_distinct(df$peak)))

# --- Plot: all peaks on continuous timeline ----------------------------------
# One panel per subject/condition; x-axis is absolute session time so ISI
# and ITI gaps appear as natural breaks between peaks.

p <- ggplot(df, aes(x = time_abs_s, y = pressure_kpa, colour = condition)) +
  geom_line(linewidth = 0.6) +
  facet_wrap(~ condition, ncol = 1) +
  scale_colour_manual(values = CONDITION_COLOURS, guide = "none") +
  scale_x_continuous(
    name   = "Time (s)",
    breaks = seq(0, ceiling(max(df$time_abs_s) / 30) * 30, by = 30)
  ) +
  scale_y_continuous(limits = c(0, NA), name = "Pressure (kPa)") +
  labs(
    title    = "CPAR stimulus waveforms — all peaks on session timeline",
    subtitle = "~60 kPa · 6 peaks · gaps show ISI between peaks · proof of concept"
  ) +
  theme_bw(base_size = 11) +
  theme(
    strip.background = element_rect(fill = "grey92"),
    strip.text       = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

print(p)

out_path <- file.path(POC_DIR, "cpar_condition_comparison.png")
ggsave(out_path, plot = p, width = 10, height = 7, dpi = 150)
cat("Figure saved to:", out_path, "\n")

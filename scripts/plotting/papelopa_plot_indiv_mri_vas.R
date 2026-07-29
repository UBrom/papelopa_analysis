# scripts/plotting/papelopa_plot_indiv_mri_vas.R
#
# Per-subject MRI VAS plot.
# Layout: 2 rows (Heat / Pressure) × 4 columns (Block 1–4)
# Color:    sess-01 (blue) vs sess-02 (green)
# Linetype: left arm (solid) vs right arm (dashed)
# Points:   filled by VAS target (30 / 50 / 70)
#
# One PNG per subject saved to derivatives/indiv/mri_vas/.
library(rprojroot)
library(this.path)
library(ggplot2)
library(dplyr)
library(readr)

# ── CONFIG ────────────────────────────────────────────────────────────────────
PROJECT_ROOT <- find_root(is_rstudio_project, path = this.dir())
source(file.path(PROJECT_ROOT, "config.R"))

if (!exists("SKIP_INDIV_PROMPT") || !SKIP_INDIV_PROMPT) {
  # Interactive prompt (your existing code)
  SELECTED_SUB <- readline(prompt = "Enter subject ID (e.g., 001): ")
  SELECTED_SUB <- sprintf("%03d", as.numeric(SELECTED_SUB))
}


COLOR_SESS1 <- "#2166ac"   # blue  — sess-01
COLOR_SESS2 <- "#1a9641"   # green — sess-02
COLOR_30    <- "#fee090"   # light yellow-orange
COLOR_50    <- "#fc8d59"   # orange
COLOR_70    <- "#d73027"   # red


# ── RANDOMIZATION TABLE ───────────────────────────────────────────────────────

rand <- read_csv(RANDOMIZATION_TABLE, show_col_types = FALSE)


# ── HELPERS ───────────────────────────────────────────────────────────────────

opposite <- function(x) ifelse(x == "left", "right", "left")

# Derive arm for each trial given subject's Side/Domain and block number
get_arm <- function(stim, block, side, domain) {
  # blocks 1&3: domain → side; other modality → opposite side
  # blocks 2&4: flipped
  base_same <- block %in% c(1, 3)
  ifelse(
    base_same,
    ifelse(stim == domain, side, opposite(side)),
    ifelse(stim == domain, opposite(side), side)
  )
}


# ── LOAD ──────────────────────────────────────────────────────────────────────

load_mri_vas <- function(sub_id, sourcedata) {
  chunks <- list()
  for (sess in 1:2) {
    for (blk in 1:4) {
      dir_path <- file.path(sourcedata, sub_id, "MRI",
                            sprintf("sess-%02d", sess),
                            sprintf("block-%02d", blk))
      files <- list.files(dir_path, pattern = "_behav\\.tsv$",
                          full.names = TRUE)
      if (length(files) == 0) next
      d        <- read_tsv(files[1], show_col_types = FALSE)
      d$sess   <- sess
      d$block  <- blk
      chunks[[length(chunks) + 1]] <- d
    }
  }
  if (length(chunks) == 0) return(NULL)
  bind_rows(chunks)
}


# ── PLOT ──────────────────────────────────────────────────────────────────────

plot_mri_vas <- function(sub_id, sourcedata, rand) {

  # Subject info from randomization table
  sub_num  <- as.integer(sub(("sub-"), "", sub_id))
  sub_rand <- rand |> filter(subID == sub_num) |> slice(1)
  if (nrow(sub_rand) == 0) {
    message(sub_id, ": not found in randomization table"); return(NULL)
  }
  group  <- sub_rand$Group
  side   <- tolower(sub_rand$Side)
  domain <- tolower(sub_rand$Domain)

  dat <- load_mri_vas(sub_id, sourcedata)
  if (is.null(dat)) {
    message(sub_id, ": no MRI VAS data found"); return(NULL)
  }

  dat <- dat |>
    group_by(sess, block, stim) |>
    mutate(trial_stim = row_number()) |>
    ungroup() |>
    mutate(
      arm         = get_arm(stim, block, side, domain),
      sess_label  = factor(sess,  levels = 1:2,
                           labels = c("sess-01", "sess-02")),
      arm_label   = factor(arm,   levels = c("left", "right"),
                           labels = c("Left arm", "Right arm")),
      intensity_f = factor(intensity_VAS, levels = c(30, 50, 70)),
      stim_label  = factor(stim,  levels = c("heat", "pressure"),
                           labels = c("Heat", "Pressure")),
      block_label = factor(block, levels = 1:4,
                           labels = paste("Block", 1:4))
    )

  ggplot(dat, aes(x = trial_stim, y = rating,
                  color = sess_label, linetype = arm_label,
                  group = interaction(sess_label, arm_label))) +
    geom_line(linewidth = 0.7) +
    geom_point(aes(fill = intensity_f),
               color = "white", shape = 21, size = 2.5) +
    facet_grid(stim_label ~ block_label, drop = FALSE) +
    scale_color_manual(
      values = c("sess-01" = COLOR_SESS1, "sess-02" = COLOR_SESS2),
      name = "Session") +
    scale_linetype_manual(
      values = c("Left arm" = "solid", "Right arm" = "dashed"),
      name = "Side") +
    scale_fill_manual(
      values = c("30" = COLOR_30, "50" = COLOR_50, "70" = COLOR_70),
      name = "VAS target",
      drop = FALSE) +
    scale_x_continuous(breaks = 1:9) +
    coord_cartesian(ylim = c(0, 100)) +
    labs(
      title = paste0(sub_id, " (", group, ") — MRI Behavioural Data"),
      x = "Trial (within modality)", y = "VAS Rating"
    ) +
    theme_bw(base_size = 10) +
    theme(
      plot.title      = element_text(size = 13, face = "bold"),
      strip.text      = element_text(size = 9,  face = "bold"),
      legend.position = "right"
    )
}


# ── MAIN LOOP ─────────────────────────────────────────────────────────────────

sub_dirs <- sort(list.dirs(SOURCEDATA_DIR, full.names = TRUE, recursive = FALSE))
sub_dirs <- sub_dirs[grepl("sub-\\d+$", sub_dirs)]

# ← ADD THIS SECTION:
# If called from batch wrapper, filter to only the selected subject
if (exists("SKIP_INDIV_PROMPT") && SKIP_INDIV_PROMPT) {
  sub_id_prefix <- paste0("sub-", SELECTED_SUB)
  sub_dirs <- sub_dirs[basename(sub_dirs) == sub_id_prefix]
  if (length(sub_dirs) == 0) {
    message("⚠ Subject not found: ", sub_id_prefix)
    return(invisible(NULL))
  }
}

if (length(sub_dirs) == 0) stop("No subject directories found in ", SOURCEDATA_DIR)
processed <- c()
skipped   <- list()

for (sub_dir in sub_dirs) {
  sub_id <- basename(sub_dir)

  result <- tryCatch({
    p <- plot_mri_vas(sub_id, SOURCEDATA_DIR, rand)
    if (is.null(p)) {
      skipped[[sub_id]] <- "no data or not in randomization table"
      NULL
    } else {
      outpath <- file.path(MRI_VAS_PLOTS_DIR,
                           paste0(sub_id, "_mri_vas.png"))
      ggsave(outpath, p, width = 14, height = 7, dpi = 150)
      outpath
    }
  }, error = function(e) {
    skipped[[sub_id]] <<- conditionMessage(e)
    NULL
  })

  if (!is.null(result)) {
    processed <- c(processed, sub_id)
    cat(sprintf("  \u2713  %s\n", sub_id))
  } else {
    cat(sprintf("  \u2717  %s — %s\n", sub_id, skipped[[sub_id]]))
  }
}

cat(sprintf("\nDone. Plotted %d subjects, skipped %d.\n",
            length(processed), length(skipped)))
if (length(skipped) > 0) {
  cat("Skipped:\n")
  for (nm in names(skipped)) cat(sprintf("  %s: %s\n", nm, skipped[[nm]]))
}

# scripts/plotting/papelopa_plot_indiv_intervention_vas.R
#
# Plots VAS ratings across intervention days per subject.
# - Blocks 1 (pre) and 16 (post) shown in distinct colors
# - Blocks 2-15 (intervention) shown in main color
# - Linear regression fitted on blocks 2:15 across all available days
# - Missing days estimated from regression, shown as open circles
# - One PNG per subject saved to derivatives/indiv/intervention_vas/
#
# Usage: source in RStudio, or Rscript scripts/plotting/papelopa_plot_indiv_intervention_vas.R

library(rprojroot)
library(this.path)
library(ggplot2)
library(patchwork)

# ── CONFIG ────────────────────────────────────────────────────────────────────
PROJECT_ROOT <- find_root(is_rstudio_project, path = this.dir())
source(file.path(PROJECT_ROOT, "config.R"))

if (!exists("SKIP_INDIV_PROMPT") || !SKIP_INDIV_PROMPT) {
  # Interactive prompt (your existing code)
  SELECTED_SUB <- readline(prompt = "Enter subject ID (e.g., 001): ")
  SELECTED_SUB <- sprintf("%03d", as.numeric(SELECTED_SUB))
}

OUTPUT_DIR <- INTERVENTION_VAS_PLOTS_DIR
N_BLOCKS    <- 16
N_DAYS      <- 5
MAIN_BLOCKS <- 2:15   # blocks used for regression

# Colors
COLOR_PRE   <- "#2E8B57"   # green  — block 1
COLOR_MAIN  <- "#E07B54"   # orange — blocks 2:15
COLOR_POST  <- "#7B5EA7"   # purple — block 16
COLOR_LINE  <- "gray40"    # regression line
COLOR_VAS70 <- "#CC0000"   # VAS=70 reference line

# Group assignments (from randomization table)
rand_table <- read.csv(RANDOMIZATION_TABLE,
                       stringsAsFactors = FALSE)
rand_table$subID <- gsub("\r", "", rand_table$subID)  # strip Windows line endings
GROUP_MAP <- setNames(tolower(rand_table$Group), rand_table$subID)


# ── HELPERS ───────────────────────────────────────────────────────────────────

#' Load all available VAS CSVs for one subject
#' Returns data.frame(day, block, vas, x) where x is global trial index
load_vas <- function(sub_id, sourcedata) {
  all_data <- list()

  for (day in 1:N_DAYS) {
    sess    <- sprintf("sess-%02d", day)
    csv_file <- file.path(sourcedata, sub_id, "intervention", sess,
                           sprintf("%s_%s_vas.csv", sub_id, sess))
    if (!file.exists(csv_file)) next

    d <- tryCatch(read.csv(csv_file), error = function(e) NULL)
    if (is.null(d) || nrow(d) == 0) next

    d$day <- day
    d$x   <- (day - 1) * N_BLOCKS + d$block   # global x position
    all_data[[length(all_data) + 1]] <- d
  }

  if (length(all_data) == 0) return(NULL)
  do.call(rbind, all_data)
}


#' Fit linear regression on blocks 2:15 across available days
#' Returns lm object or NULL
fit_regression <- function(df) {
  main <- df[df$block %in% MAIN_BLOCKS, ]
  if (nrow(main) < 3) return(NULL)
  lm(vas ~ x, data = main)
}


#' Generate estimated data for missing days
#' Returns data.frame(day, block, vas, x, estimated=TRUE)
estimate_missing <- function(df, fit) {
  if (is.null(fit)) return(NULL)

  present_days <- unique(df$day)
  missing_days <- setdiff(1:N_DAYS, present_days)
  if (length(missing_days) == 0) return(NULL)

  est_rows <- list()
  for (day in missing_days) {
    for (block in 1:N_BLOCKS) {
      x_val <- (day - 1) * N_BLOCKS + block
      vas_est <- predict(fit, newdata = data.frame(x = x_val))
      est_rows[[length(est_rows) + 1]] <- data.frame(
        day = day, block = block, vas = vas_est, x = x_val
      )
    }
  }
  do.call(rbind, est_rows)
}


# ── PLOT FUNCTION ─────────────────────────────────────────────────────────────

plot_vas <- function(sub_id, df, df_est, fit, group) {

  # Add block type column
  block_type <- function(d) {
    d$type <- ifelse(d$block == 1,  "pre",
              ifelse(d$block == 16, "post", "main"))
    d
  }
  df     <- block_type(df)
  if (!is.null(df_est)) df_est <- block_type(df_est)

  # Regression line — extend across all 5 days
  x_range <- 1:(N_DAYS * N_BLOCKS)
  if (!is.null(fit)) {
    line_df <- data.frame(x   = x_range,
                          vas = predict(fit, newdata = data.frame(x = x_range)))
    # Clamp to 0-100
    line_df$vas <- pmax(0, pmin(100, line_df$vas))
  }

  # Day boundary positions
  day_breaks <- (1:(N_DAYS - 1)) * N_BLOCKS + 0.5
  day_labels <- data.frame(
    x   = ((1:N_DAYS) - 0.5) * N_BLOCKS + 0.5,
    lab = paste("Day", 1:N_DAYS)
  )

  # Color + shape scales
  type_colors <- c("pre"  = COLOR_PRE,
                   "main" = COLOR_MAIN,
                   "post" = COLOR_POST)
  type_labels <- c("pre"  = "Block 1 (pre)",
                   "main" = "Blocks 2-15",
                   "post" = "Block 16 (post)")

  p <- ggplot() +
    # VAS=70 reference line
    geom_hline(yintercept = 70, linetype = "dashed",
               color = COLOR_VAS70, linewidth = 0.6) +
    # Day boundary lines
    geom_vline(xintercept = day_breaks, linetype = "dotted",
               color = "gray60", linewidth = 0.5)

  # Regression line
  if (!is.null(fit)) {
    p <- p + geom_line(data = line_df, aes(x = x, y = vas),
                       color = COLOR_LINE, linewidth = 0.8, linetype = "solid")
  }

  # Estimated points (open circles)
  if (!is.null(df_est) && nrow(df_est) > 0) {
    p <- p + geom_point(data = df_est,
                        aes(x = x, y = vas, color = type),
                        shape = 1, size = 2, stroke = 0.8)
  }

  # Actual data points (filled circles) + connecting line
  p <- p +
    geom_line(data = df, aes(x = x, y = vas),
              color = "gray70", linewidth = 0.4) +
    geom_point(data = df, aes(x = x, y = vas, color = type),
               shape = 16, size = 2)

  # Day labels at top
  p <- p +
    annotate("text", x = day_labels$x, y = 103,
             label = day_labels$lab, size = 3, color = "gray40") +
    scale_color_manual(values = type_colors, labels = type_labels,
                       name = NULL) +
    scale_x_continuous(breaks = seq(N_BLOCKS, N_DAYS * N_BLOCKS, N_BLOCKS),
                       labels = seq(N_BLOCKS, N_DAYS * N_BLOCKS, N_BLOCKS),
                       limits = c(0.5, N_DAYS * N_BLOCKS + 0.5)) +
    scale_y_continuous(limits = c(-2, 106)) +
    labs(
      title    = paste0(sub_id, " — Intervention VAS Ratings"),
      subtitle = paste0("Group: ", group,
                        if (!is.null(fit))
                          paste0("   |   Regression (blocks 2-15): slope = ",
                                 round(coef(fit)[2], 3), " VAS/block")
                        else "   |   Insufficient data for regression"),
      x = "Trial (block × day)",
      y = "VAS"
    ) +
    theme_bw(base_size = 11) +
    theme(
      plot.title    = element_text(size = 12, face = "bold"),
      plot.subtitle = element_text(size = 9, color = "gray40"),
      legend.position   = "bottom",
      legend.text       = element_text(size = 9),
      panel.grid.minor  = element_blank()
    )

  p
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

processed <- c()
skipped   <- list()



processed <- c()
skipped   <- list()

for (sub_dir in sub_dirs) {
  sub_id  <- basename(sub_dir)
  sub_num <- as.integer(gsub("sub-0*", "", sub_id))
  group <- ifelse(as.character(sub_num) %in% names(GROUP_MAP),
                  GROUP_MAP[as.character(sub_num)], "unknown")

  df <- load_vas(sub_id, SOURCEDATA_DIR)
  if (is.null(df)) {
    skipped[[sub_id]] <- "no VAS data found"
    next
  }

  result <- tryCatch({
    fit    <- fit_regression(df)
    df_est <- estimate_missing(df, fit)

    p <- plot_vas(sub_id, df, df_est, fit, group)

    outpath <- file.path(OUTPUT_DIR,
                         paste0(sub_id, "_intervention_vas.png"))
    ggsave(outpath, p, width = 12, height = 6, dpi = 150)
    outpath

  }, error = function(e) {
    skipped[[sub_id]] <<- conditionMessage(e)
    NULL
  })

  if (!is.null(result)) {
    processed <- c(processed, sub_id)
    cat(sprintf("  \u2713  %s (%s)\n", sub_id, group))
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

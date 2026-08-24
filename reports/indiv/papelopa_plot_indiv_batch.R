#!/usr/bin/env Rscript
# papelopa_plot_indiv_batch.R
# Wrapper: runs all individual plotting scripts for a single subject
# immediately upon data collection completion.
# 
# Usage:
#   Rscript papelopa_plot_indiv_batch.R 001
#   source("papelopa_plot_indiv_batch.R"); papelopa_plot_indiv_batch("001")

library(rprojroot)
library(this.path)

PROJECT_ROOT <- find_root(is_rstudio_project, path = this.dir())
source(file.path(PROJECT_ROOT, "config.R"))


papelopa_plot_indiv_batch <- function(subID = NULL) {
  # ==========================================================================
  # Get subject ID from argument or prompt
  # ==========================================================================
  if (is.null(subID)) {
    cat("\n--- Individual Subject Plotting Batch ---\n")
    subID <- readline(prompt = "Enter subject ID (e.g., 001): ")
    subID <- trimws(subID)
  }
  
  # Normalize to 3-digit format
  subID <- sprintf("%03d", as.numeric(subID))
  
  
  
  # ==========================================================================
  # Load randomization table to determine group
  # ==========================================================================
  # NOTE: Randomization table is in sibling papelopa/ repo
  rand_table <- read.csv(
    file.path("C:/Users/bromberg/", "papelopa", "papelopa_randomization_table_analyses.csv"),
    stringsAsFactors = FALSE
  )
  
  subject_row <- rand_table[rand_table$subID == as.numeric(subID), ]
  
  if (nrow(subject_row) == 0) {
    cat(sprintf("\n❌ Subject %s not found in randomization table.\n", subID))
    return(invisible(NULL))
  }
  
  subject_group <- tolower(subject_row$Group[1])
  
  if (is.na(subject_group) || !nzchar(subject_group)) {
    cat(sprintf("\n❌ Subject %s has no valid group assignment.\n", subID))
    return(invisible(NULL))
  }
  
  cat(sprintf("\n✓ Subject %s | Group: %s\n", subID, subject_group))
  
  # ==========================================================================
  # Set global for individual scripts (to skip interactive prompts)
  # ==========================================================================
  SELECTED_SUB <<- subID
  SKIP_INDIV_PROMPT <<- TRUE
  
  # ==========================================================================
  # Always run these scripts
  # ==========================================================================
  scripts_always <- c(
    "papelopa_plot_indiv_calibration.R",
    "papelopa_plot_indiv_intervention_vas.R",
    "papelopa_plot_indiv_mri_vas.R",
    "papelopa_plot_indiv_mri_vas_accuracy.R"
  )
  
  cat("\n--- Running core plotting scripts ---\n")
  for (script in scripts_always) {
    script_path <- file.path(PROJECT_ROOT, "scripts/plotting", script)
    if (file.exists(script_path)) {
      cat(sprintf("  → %s\n", script))
      source(script_path, local = FALSE)
    } else {
      warning(sprintf("Script not found: %s", script_path))
    }
  }
  
  # ==========================================================================
  # Conditionally run group-specific scripts
  # ==========================================================================
  if (subject_group == "exercise") {
    script <- "papelopa_plot_indiv_exercise_hr.R"
    script_path <- file.path(PROJECT_ROOT, "scripts/plotting", script)
    if (file.exists(script_path)) {
      cat(sprintf("\n--- Exercise group: checking for ERG files across sessions ---\n"))
      
      # Loop through sessions 1-5
      for (sess_num in 1:5) {
        sess_id <- sprintf("sess-%02d", sess_num)
        sub_path <- file.path(SOURCEDATA_DIR, paste0("sub-", SELECTED_SUB), "intervention", sess_id)
        
        # Check if ERG* files exist in this session
        if (dir.exists(sub_path)) {
          erg_files <- list.files(sub_path, pattern = "Manual Erg Mode\\.csv$", full.names = FALSE)
          if (length(erg_files) > 0) {
            cat(sprintf("  → %s: found ERG files\n", sess_id))
            # Set session globally for exercise script
            SELECTED_SESS <<- sess_id
            source(script_path, local = FALSE)
            Sys.sleep(1)
          } else {
            cat(sprintf("  → %s: no ERG files (skipped)\n", sess_id))
          }
        } else {
          cat(sprintf("  → %s: directory not found (skipped)\n", sess_id))
        }
      }
    } else {
      warning(sprintf("Script not found: %s", script_path))
    }
  }
  
  
  
  if (subject_group == "cognition") {
    script <- "papelopa_plot_indiv_nback.R"
    script_path <- file.path(PROJECT_ROOT, "scripts/plotting", script)
    if (file.exists(script_path)) {
      cat(sprintf("\n--- Cognition group: running %s ---\n", script))
      source(script_path, local = FALSE)
    } else {
      warning(sprintf("Script not found: %s", script_path))
    }
  }
  
  # ==========================================================================
  # Clean up globals
  # ==========================================================================
  rm(SELECTED_SUB, SKIP_INDIV_PROMPT, envir = .GlobalEnv)
  
  cat(sprintf("\n✓ Completed all plots for subject %s.\n\n", subID))
  
  return(invisible(subID))
}

# =============================================================================
# If called as Rscript with command-line argument
# =============================================================================
if (!interactive()) {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) > 0) {
    papelopa_plot_indiv_batch(args[1])
  } else {
    papelopa_plot_indiv_batch()
  }
}

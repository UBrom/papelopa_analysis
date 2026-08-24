# R/papelopa_subject_selection_helpers.R
#
# Shared subject-selection prompt for the individual-level plotting scripts
# (papelopa_plot_indiv_*.R). Source this after config.R, then call
# select_subjects() with the subject IDs available in that script's data
# source (sourcedata/ subfolders, or unique(master_table$sub_id)).
#
# Three call modes:
#   - Batch wrapper: set SKIP_INDIV_PROMPT <- TRUE and SELECTED_SUBS <-
#     c("013", "014", ...) before sourcing the plotting script. The legacy
#     single-subject SELECTED_SUB <- "013" (as set by older wrappers) is
#     also honoured.
#   - Interactive (source() in RStudio): prompts once for one or more
#     subject IDs, comma- and/or space-separated, e.g. "013" or
#     "013, 014, 018". Leave blank to select every available subject.
#   - Non-interactive with no batch flags (e.g. bare `Rscript script.R`):
#     stops with instructions, rather than silently running every subject.

#' Normalize a subject ID to "sub-XXX" (3-digit, zero-padded).
#' Accepts "013", "13", or "sub-013".
normalize_sub_id <- function(x) {
  bare <- trimws(sub("^sub-", "", x))
  num  <- suppressWarnings(as.integer(bare))
  if (is.na(num)) stop("Invalid subject ID: '", x, "'")
  sprintf("sub-%03d", num)
}

#' Resolve which subjects an individual-level plotting script should run for.
#'
#' @param available_subs character vector of subject IDs present in the
#'   script's data source (any mix of "sub-013" / "013" is fine).
#' @return character vector of "sub-XXX" IDs to process — always a subset of
#'   (normalized) available_subs, never empty.
select_subjects <- function(available_subs) {
  available_norm <- vapply(available_subs, normalize_sub_id, character(1))

  if (exists("SKIP_INDIV_PROMPT") && isTRUE(SKIP_INDIV_PROMPT)) {
    # Batch wrapper mode
    if (exists("SELECTED_SUBS")) {
      requested <- SELECTED_SUBS
    } else if (exists("SELECTED_SUB")) {
      requested <- SELECTED_SUB   # legacy single-subject wrapper convention
    } else {
      stop("SKIP_INDIV_PROMPT is TRUE but neither SELECTED_SUBS nor ",
           "SELECTED_SUB is set.")
    }
  } else if (interactive()) {
    raw <- trimws(readline(
      "Subject ID(s) to plot (e.g. 013 or 013,014,018), or Enter for all: "))
    if (!nzchar(raw)) return(available_norm)
    requested <- strsplit(raw, "[,\\s]+")[[1]]
    requested <- requested[nzchar(requested)]
  } else {
    stop(
      "Running non-interactively with no subject selection set.\n",
      "Set SKIP_INDIV_PROMPT <- TRUE and SELECTED_SUBS <- c(\"013\", ...) ",
      "before sourcing this script."
    )
  }

  requested_norm <- vapply(requested, normalize_sub_id, character(1))
  found   <- requested_norm[requested_norm %in% available_norm]
  missing <- setdiff(requested_norm, available_norm)

  if (length(missing) > 0) {
    message("Not found, skipping: ", paste(missing, collapse = ", "))
  }
  if (length(found) == 0) {
    stop("None of the requested subjects were found: ",
         paste(requested_norm, collapse = ", "))
  }

  unname(found)
}

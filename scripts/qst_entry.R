# =============================================================================
# PAPELOPA – QST Data Entry & Scoring
# Tests: MPT, MPS, DMA (SR-Function), WUR
# Output: one row per subject × session, saved/updated after each test
#         missing tests remain NA
# Run from RStudio within the papelopa_analysis/ project
# =============================================================================

library(tidyverse)

# output_file <- "../../papelopa/derivatives/qst_scores.csv"

output_file <- file.path(Sys.getenv("USERPROFILE"), "Desktop", "qst_scores.csv")

# -----------------------------------------------------------------------------
# Helper: prompt a numeric vector from the console
# -----------------------------------------------------------------------------
prompt_vec <- function(label, n = NULL, allow_na = FALSE) {
  repeat {
    cat(sprintf("\n  %s", label))
    if (!is.null(n)) cat(sprintf(" [%d values, space-separated]", n))
    cat(": ")
    raw <- trimws(readline())

    if (raw == "" && allow_na) return(rep(NA_real_, max(n, 1)))
    if (raw == "") { cat("  ✗ No input received. Try again.\n"); next }

    vals <- suppressWarnings(as.numeric(strsplit(raw, "\\s+")[[1]]))

    if (any(is.na(vals))) {
      cat("  ✗ Non-numeric value detected. Try again.\n"); next
    }
    if (!is.null(n) && length(vals) != n) {
      cat(sprintf("  ✗ Expected %d values, got %d. Try again.\n", n, length(vals))); next
    }
    return(vals)
  }
}

prompt_single <- function(label, choices = NULL) {
  repeat {
    cat(sprintf("\n  %s", label))
    if (!is.null(choices)) cat(sprintf(" [%s]", paste(choices, collapse = "/")))
    cat(": ")
    raw <- trimws(readline())
    if (!is.null(choices) && !(tolower(raw) %in% tolower(choices))) {
      cat(sprintf("  ✗ Please enter one of: %s\n", paste(choices, collapse = ", "))); next
    }
    return(raw)
  }
}

# -----------------------------------------------------------------------------
# Geometric mean
# -----------------------------------------------------------------------------
geom_mean <- function(x) {
  x <- x[!is.na(x)]
  if (any(x <= 0)) warning("Non-positive value(s) in geometric mean – check data.")
  exp(mean(log(x[x > 0])))
}

# -----------------------------------------------------------------------------
# Upsert row: insert or replace matching sub_id + tag in the CSV
# -----------------------------------------------------------------------------
upsert_row <- function(row, path) {
  if (file.exists(path)) {
    existing <- read_csv(path, show_col_types = FALSE,
                         col_types = cols(date = col_character(),
                                          .default = col_guess())) |>
      mutate(across(ends_with("_raw"), as.character))
    
    # Remove any existing row for this subject + session
    existing <- existing |>
      filter(!(sub_id == row$sub_id & tag == row$tag))
    updated <- bind_rows(existing, row)
  } else {
    updated <- row
  }
  write_csv(updated, path)
  cat(sprintf("\n  ✓ Saved to %s\n", path))
}

# -----------------------------------------------------------------------------
# Helper: flatten matrix to semicolon string (row-major)
# -----------------------------------------------------------------------------
mat_to_str <- function(m) paste(as.vector(t(m)), collapse = ";")

# -----------------------------------------------------------------------------
# Helper: ask before overwriting existing test data
# -----------------------------------------------------------------------------
ask_overwrite <- function(test_name, row, cols_to_check) {
  has_data <- any(!is.na(row[cols_to_check]))
  if (!has_data) return(TRUE)   # nothing there, proceed freely
  ans <- prompt_single(sprintf("\n  Data for %s already exists. Overwrite?", test_name),
                       choices = c("y", "n"))
  tolower(ans) == "y"
}


# =============================================================================
# MAIN ENTRY LOOP
# =============================================================================
cat("\n╔══════════════════════════════════════════╗")
cat("\n║   PAPELOPA – QST Data Entry & Scoring    ║")
cat("\n╚══════════════════════════════════════════╝\n")

repeat {

  cat("\n────────────────────────────────────────────")
  cat("\n  SUBJECT INFO")
  cat("\n────────────────────────────────────────────\n")

  sub_id  <- prompt_single("Sub-ID (e.g. sub-012)")
  date    <- prompt_single("Date (YYYY-MM-DD)")
  tag     <- prompt_single("Tag", choices = c("Day00", "Day08"))
  group   <- prompt_single("Group", choices = c("Kontrolle", "nBack", "Exercise"))
  kontrol <- prompt_single("Kontrollareal", choices = c("Links", "Rechts"))
  test_ar <- prompt_single("Testareal",     choices = c("Links", "Rechts"))

  # Initialise row with NAs for all test columns
  row <- tibble(
    sub_id        = sub_id,
    date          = date,
    tag           = tag,
    group         = group,
    kontrollareal = kontrol,
    testareal     = test_ar,
    # MPT
    mpt_kon_asc_raw   = NA_character_,
    mpt_kon_desc_raw  = NA_character_,
    mpt_test_asc_raw  = NA_character_,
    mpt_test_desc_raw = NA_character_,
    mpt_kon_gm        = NA_real_,
    mpt_test_gm       = NA_real_,
    # MPS
    mps_kon_raw  = NA_character_,
    mps_test_raw = NA_character_,
    mps_kon      = NA_real_,
    mps_test     = NA_real_,
    # DMA
    dma_kon_raw  = NA_character_,
    dma_test_raw = NA_character_,
    dma_kon      = NA_real_,
    dma_test     = NA_real_,
    # WUR
    wur_kon_single_raw  = NA_character_,
    wur_kon_train_raw   = NA_character_,
    wur_test_single_raw = NA_character_,
    wur_test_train_raw  = NA_character_,
    wur_kon             = NA_real_,
    wur_test            = NA_real_
  )

  # # Save subject info row immediately (all tests NA)
  # upsert_row(row, output_file)
  
  # Load existing row for this subject+session if available
  if (file.exists(output_file)) {
    existing_all <- read_csv(output_file, show_col_types = FALSE,
                             col_types = cols(date = col_character(),
                                              .default = col_guess())) |>
      mutate(across(ends_with("_raw"), as.character))
    existing_row <- existing_all |>
      filter(sub_id == !!sub_id & tag == !!tag)
  } else {
    existing_row <- tibble()
  }
  
  # Carry over any already-entered test columns into the new row
  if (nrow(existing_row) == 1) {
    cat(sprintf("\n  ℹ Existing data found for %s | %s — will preserve completed tests.\n", sub_id, tag))
    for (col in names(row)) {
      if (col %in% names(existing_row) && !is.na(existing_row[[col]])) {
        row[[col]] <- existing_row[[col]]
      }
    }
  }

  # ---------------------------------------------------------------------------
  # MPT – Mechanical Pain Threshold
  # ---------------------------------------------------------------------------
  do_mpt <- prompt_single("\nEnter MPT data?", choices = c("y", "n"))
  if (tolower(do_mpt) == "y" &&
      ask_overwrite("MPT", row, c("mpt_kon_asc_raw","mpt_kon_desc_raw","mpt_test_asc_raw","mpt_test_desc_raw"))) {
    
    
    cat("\n────────────────────────────────────────────")
    cat("\n  MPT – Mechanical Pain Threshold (mN)")
    cat("\n  5 reversal thresholds per series (stumpf → piekend)")
    cat("\n────────────────────────────────────────────\n")

    cat("\n  — KONTROLLAREAL —\n")
    mpt_kon_asc  <- prompt_vec("Ascending  (5 reversals)", n = 5)
    mpt_kon_desc <- prompt_vec("Descending (5 reversals)", n = 5)

    cat("\n  — TESTAREAL —\n")
    mpt_test_asc  <- prompt_vec("Ascending  (5 reversals)", n = 5)
    mpt_test_desc <- prompt_vec("Descending (5 reversals)", n = 5)

    row$mpt_kon_asc_raw   <- paste(mpt_kon_asc,   collapse = ";")
    row$mpt_kon_desc_raw  <- paste(mpt_kon_desc,  collapse = ";")
    row$mpt_test_asc_raw  <- paste(mpt_test_asc,  collapse = ";")
    row$mpt_test_desc_raw <- paste(mpt_test_desc, collapse = ";")
    row$mpt_kon_gm        <- geom_mean(c(mpt_kon_asc,  mpt_kon_desc))
    row$mpt_test_gm       <- geom_mean(c(mpt_test_asc, mpt_test_desc))

    cat(sprintf("\n  MPT Kontrollareal GM: %.2f mN", row$mpt_kon_gm))
    cat(sprintf("\n  MPT Testareal    GM: %.2f mN\n", row$mpt_test_gm))

    upsert_row(row, output_file)
  }

  # ---------------------------------------------------------------------------
  # SR-Function – MPS & DMA
  # ---------------------------------------------------------------------------
  do_sr <- prompt_single("\nEnter SR-Function (MPS + DMA) data?", choices = c("y", "n"))
  if (tolower(do_sr) == "y" &&
      ask_overwrite("SR-Function (MPS + DMA)", row, c("mps_kon_raw","mps_test_raw","dma_kon_raw","dma_test_raw"))) {  
    

    cat("\n────────────────────────────────────────────")
    cat("\n  SR-FUNCTION – MPS & DMA")
    cat("\n  Enter ratings in CANONICAL ORDER (not sheet order)")
    cat("\n────────────────────────────────────────────\n")

    for (area in c("KONTROLLAREAL", "TESTAREAL")) {

      cat(sprintf("\n  — %s —\n", area))
      cat("\n  Pinprick (MPS) – order: 8 16 32 64 128 256 512 mN\n")

      mps_reps <- matrix(NA_real_, nrow = 5, ncol = 7)
      for (r in 1:5) {
        mps_reps[r, ] <- prompt_vec(sprintf("  Rep %d (7 values)", r), n = 7)
      }

      cat("\n  Tactile (DMA) – order: CW  QT  BR\n")

      dma_reps <- matrix(NA_real_, nrow = 5, ncol = 3)
      for (r in 1:5) {
        dma_reps[r, ] <- prompt_vec(sprintf("  Rep %d (3 values)", r), n = 3)
      }

      if (area == "KONTROLLAREAL") {
        row$mps_kon_raw <- mat_to_str(mps_reps)
        row$dma_kon_raw <- mat_to_str(dma_reps)
        row$mps_kon     <- mean(mps_reps)
        row$dma_kon     <- mean(dma_reps)
        cat(sprintf("\n  MPS Kontrollareal: %.2f", row$mps_kon))
        cat(sprintf("\n  DMA Kontrollareal: %.2f\n", row$dma_kon))
        upsert_row(row, output_file)   # save after Kontrollareal
      } else {
        row$mps_test_raw <- mat_to_str(mps_reps)
        row$dma_test_raw <- mat_to_str(dma_reps)
        row$mps_test     <- mean(mps_reps)
        row$dma_test     <- mean(dma_reps)
        cat(sprintf("\n  MPS Testareal: %.2f", row$mps_test))
        cat(sprintf("\n  DMA Testareal: %.2f\n", row$dma_test))
        upsert_row(row, output_file)   # save after Testareal
      }
    }
  }

  # ---------------------------------------------------------------------------
  # WUR – Wind-Up Ratio
  # ---------------------------------------------------------------------------
  do_wur <- prompt_single("\nEnter WUR data?", choices = c("y", "n"))
  if (tolower(do_wur) == "y" &&
      ask_overwrite("WUR", row, c("wur_kon_single_raw","wur_kon_train_raw","wur_test_single_raw","wur_test_train_raw"))) {
    
    
    cat("\n────────────────────────────────────────────")
    cat("\n  WUR – Wind-Up Ratio (5 reps each)")
    cat("\n────────────────────────────────────────────\n")

    cat("\n  — KONTROLLAREAL —\n")
    wur_kon_single <- prompt_vec("Einzelreiz ratings (5 single stimuli)", n = 5)
    wur_kon_train  <- prompt_vec("Reizserie  ratings (5 trains of 10)",   n = 5)

    cat("\n  — TESTAREAL —\n")
    wur_test_single <- prompt_vec("Einzelreiz ratings (5 single stimuli)", n = 5)
    wur_test_train  <- prompt_vec("Reizserie  ratings (5 trains of 10)",   n = 5)

    row$wur_kon_single_raw  <- paste(wur_kon_single,  collapse = ";")
    row$wur_kon_train_raw   <- paste(wur_kon_train,   collapse = ";")
    row$wur_test_single_raw <- paste(wur_test_single, collapse = ";")
    row$wur_test_train_raw  <- paste(wur_test_train,  collapse = ";")
    row$wur_kon             <- mean(wur_kon_train)  / mean(wur_kon_single)
    row$wur_test            <- mean(wur_test_train) / mean(wur_test_single)

    cat(sprintf("\n  WUR Kontrollareal: %.3f", row$wur_kon))
    cat(sprintf("\n  WUR Testareal:     %.3f\n", row$wur_test))

    upsert_row(row, output_file)
  }

  # ---------------------------------------------------------------------------
  # Final summary
  # ---------------------------------------------------------------------------
  cat("\n────────────────────────────────────────────")
  cat(sprintf("\n  DONE  –  %s  |  %s  |  %s", sub_id, tag, group))
  cat("\n────────────────────────────────────────────\n")
  cat(sprintf("  MPT  Kontrollareal GM : %s\n", ifelse(is.na(row$mpt_kon_gm),  "NA", sprintf("%.2f mN", row$mpt_kon_gm))))
  cat(sprintf("  MPT  Testareal    GM  : %s\n", ifelse(is.na(row$mpt_test_gm), "NA", sprintf("%.2f mN", row$mpt_test_gm))))
  cat(sprintf("  MPS  Kontrollareal    : %s\n", ifelse(is.na(row$mps_kon),  "NA", sprintf("%.2f", row$mps_kon))))
  cat(sprintf("  MPS  Testareal        : %s\n", ifelse(is.na(row$mps_test), "NA", sprintf("%.2f", row$mps_test))))
  cat(sprintf("  DMA  Kontrollareal    : %s\n", ifelse(is.na(row$dma_kon),  "NA", sprintf("%.2f", row$dma_kon))))
  cat(sprintf("  DMA  Testareal        : %s\n", ifelse(is.na(row$dma_test), "NA", sprintf("%.2f", row$dma_test))))
  cat(sprintf("  WUR  Kontrollareal    : %s\n", ifelse(is.na(row$wur_kon),  "NA", sprintf("%.3f", row$wur_kon))))
  cat(sprintf("  WUR  Testareal        : %s\n", ifelse(is.na(row$wur_test), "NA", sprintf("%.3f", row$wur_test))))

  again <- prompt_single("\nEnter another subject?", choices = c("y", "n"))
  if (tolower(again) == "n") break
}

cat("\n✓ Done. QST scores saved to:", output_file, "\n")

# poc/scripts/papelopa_find_matched_subjects_cpar.R
#
# Extracts VAS=70 predicted kPa for all subjects (both arms),
# then finds the best-matched triplet (one per group) with
# similar predicted kPa at VAS=70.
#
# Output: prints candidate triplets to console

library(rprojroot)
library(this.path)
PROJECT_ROOT <- find_root(is_rstudio_project, path = this.dir())
source(file.path(PROJECT_ROOT, "config.R"))
source(file.path(PROJECT_ROOT, "R", "papelopa_calibration_helpers.R"))

library(R.matlab)

# Group assignments
GROUPS <- c(
  `1`="cognition", `2`="controle", `3`="cognition", `4`="exercise",
  `5`="controle",  `6`="cognition", `7`="cognition", `8`="cognition",
  `9`="controle",  `10`="exercise", `11`="controle", `12`="cognition",
  `13`="exercise", `14`="controle", `15`="exercise", `16`="exercise",
  `17`="controle", `18`="controle", `19`="cognition", `20`="controle",
  `21`="exercise", `22`="cognition", `23`="controle", `24`="controle",
  `25`="cognition", `26`="exercise", `27`="exercise"
)

# ── EXTRACT VAS=70 kPa FOR ALL SUBJECTS ──────────────────────────────────────

results <- list()

sub_dirs <- sort(list.dirs(SOURCEDATA_DIR, full.names = TRUE, recursive = FALSE))
sub_dirs <- sub_dirs[grepl("sub-\\d+$", sub_dirs)]

for (sub_dir in sub_dirs) {
  sub_id  <- basename(sub_dir)
  sub_num <- as.character(as.integer(gsub("sub-0*", "", sub_id)))
  group   <- if (sub_num %in% names(GROUPS)) GROUPS[sub_num] else NA_character_
  if (is.na(group)) next

  calib_dir <- file.path(sub_dir, "calibration")

  for (arm in c("l", "r")) {
    mat_file <- file.path(calib_dir, sprintf("calib_pressures_%s.mat", arm))
    if (!file.exists(mat_file)) next

    tryCatch({
      mat      <- readMat(mat_file)
      d        <- mat$calibrated.pressures[[1]]
      slope    <- as.numeric(d[[2]])
      thresh   <- as.numeric(d[[5]])
      pred_kpa <- as.numeric(d[[8]])   # 8 values for VAS 10:10:80
      kpa_70   <- pred_kpa[7]          # VAS=70 is 7th value

      results[[length(results) + 1]] <- data.frame(
        sub_id   = sub_id,
        group    = group,
        arm      = arm,
        kpa_70   = kpa_70,
        thresh   = thresh,
        slope    = slope,
        slope_ok = slope > 0 & kpa_70 >= 5 & kpa_70 <= 100,
        stringsAsFactors = FALSE
      )
    }, error = function(e) NULL)
  }
}

df <- do.call(rbind, results)
df <- df[df$slope_ok, ]   # keep only valid calibrations

cat("=== VAS=70 predicted kPa by subject and arm ===\n")
print(df[order(df$kpa_70), c("sub_id","group","arm","kpa_70","thresh")],
      row.names = FALSE)

# ── FIND BEST-MATCHED TRIPLETS ────────────────────────────────────────────────
# For each combination of one subject per group, find the triplet
# with the smallest range in kpa_70

# Use the better arm per subject (prefer arm with kpa_70 closer to mean)
best_arm <- do.call(rbind, lapply(split(df, df$sub_id), function(x) {
  x[which.min(abs(x$kpa_70 - mean(df$kpa_70))), ]
}))

cognition <- best_arm[best_arm$group == "cognition", ]
controle  <- best_arm[best_arm$group == "controle",  ]
exercise  <- best_arm[best_arm$group == "exercise",  ]

cat("\n=== Best-matched triplets (smallest kPa range) ===\n")

triplets <- list()
for (i in seq_len(nrow(cognition))) {
  for (j in seq_len(nrow(controle))) {
    for (k in seq_len(nrow(exercise))) {
      vals  <- c(cognition$kpa_70[i], controle$kpa_70[j], exercise$kpa_70[k])
      range <- max(vals) - min(vals)
      triplets[[length(triplets) + 1]] <- data.frame(
        cognition = cognition$sub_id[i],
        cog_arm   = cognition$arm[i],
        cog_kpa70 = cognition$kpa_70[i],
        controle  = controle$sub_id[j],
        con_arm   = controle$arm[j],
        con_kpa70 = controle$kpa_70[j],
        exercise  = exercise$sub_id[k],
        exe_arm   = exercise$arm[k],
        exe_kpa70 = exercise$kpa_70[k],
        kpa_range = range,
        stringsAsFactors = FALSE
      )
    }
  }
}

triplet_df <- do.call(rbind, triplets)
triplet_df <- triplet_df[order(triplet_df$kpa_range), ]

cat("\nTop 10 best-matched triplets:\n")
print(head(triplet_df, 10), row.names = FALSE)

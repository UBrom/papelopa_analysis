# scripts/papelopa_summarize_individuals_mri_vas.R
#
# MRI VAS individual summaries, stratified by session.
# Per subject: mean ± SD for each (modality × intensity) combination.
# Adapted from intervention_vas script structure.
#
# Outputs:
#   - CSV: derivatives/summary_tables/mri_vas_summaries.csv
#   - HTML: derivatives/summary_tables/mri_vas_summaries.html (session tabs)

library(rprojroot)
library(this.path)
library(dplyr)
library(readr)
library(tidyr)
library(jsonlite)

PROJECT_ROOT <- find_root(is_rstudio_project, path = this.dir())
source(file.path(PROJECT_ROOT, "config.R"))

# ── CONFIG ────────────────────────────────────────────────────────────────────

OUT_DIR  <- file.path(PROJECT_ROOT, "derivatives", "summary_tables")
OUT_CSV  <- file.path(OUT_DIR, "mri_vas_summaries.csv")
OUT_HTML <- file.path(OUT_DIR, "mri_vas_summaries.html")

if (!dir.exists(OUT_DIR)) dir.create(OUT_DIR, recursive = TRUE)

# ── HELPERS ───────────────────────────────────────────────────────────────────

opposite <- function(x) ifelse(x == "left", "right", "left")

load_mri_vas <- function(sub_id, sourcedata) {
  mri_vas_col_names <- c("sub", "day", "block", "trial", "stim",
                         "intensity_VAS", "intensity_kPA_temp", "response",
                         "resp_onset", "rating", "rating_rt")

  chunks <- list()
  for (sess in 1:2) {
    for (blk in 1:4) {
      dir_path <- file.path(sourcedata, sub_id, "MRI",
                            sprintf("sess-%02d", sess),
                            sprintf("block-%02d", blk))
      files <- list.files(dir_path, pattern = "_behav\\.tsv$",
                          full.names = TRUE)
      if (length(files) == 0) next
      d       <- read_tsv(files[1], skip = 1, col_names = mri_vas_col_names,
                          show_col_types = FALSE)
      d$sess  <- sess
      d$block <- blk
      chunks[[length(chunks) + 1]] <- d
    }
  }
  if (length(chunks) == 0) return(NULL)
  bind_rows(chunks)
}

# ── LOAD MRI VAS DATA ─────────────────────────────────────────────────────────

rand <- read.csv(RANDOMIZATION_TABLE, stringsAsFactors = FALSE)
rand$subID <- as.integer(gsub("\r", "", rand$subID))

sub_dirs <- sort(list.dirs(SOURCEDATA_DIR, full.names = TRUE, recursive = FALSE))
sub_dirs <- sub_dirs[grepl("sub-\\d+$", sub_dirs)]

mri_data_list <- list()

for (sub_dir in sub_dirs) {
  sub_id  <- basename(sub_dir)
  sub_num <- as.integer(gsub("sub-0*", "", sub_id))

  if (sub_num %in% EXCLUDED_SUBS) next

  sub_rand <- rand[rand$subID == sub_num, ]
  if (nrow(sub_rand) == 0) next

  group <- tolower(trimws(sub_rand$Group[1]))
  if (!(group %in% GROUPS_TO_PLOT)) next

  dat <- load_mri_vas(sub_id, SOURCEDATA_DIR)
  if (is.null(dat)) next

  dat$sub_id <- sub_id
  dat$group  <- group

  mri_data_list[[length(mri_data_list) + 1]] <- dat
}

if (length(mri_data_list) == 0) {
  stop("No MRI VAS data found.")
}

mri_df <- bind_rows(mri_data_list)

# Clean: remove NA ratings, ensure numeric columns
mri_df <- mri_df |>
  filter(!is.na(rating)) |>
  mutate(
    rating = as.numeric(rating),
    intensity_VAS = as.numeric(intensity_VAS),
    sess = sprintf("sess-%02d", sess)
  )

# ── CALCULATE SUMMARIES BY SESSION ────────────────────────────────────────────

sessions <- c("sess-01", "sess-02")
summary_list <- list()

for (s in sessions) {
  summary <- mri_df |>
    filter(sess == s) |>
    group_by(sub_id, group, stim, intensity_VAS) |>
    summarise(
      vas_mean = mean(rating, na.rm = TRUE),
      vas_sd   = sd(rating, na.rm = TRUE),
      vas_n    = sum(!is.na(rating)),
      .groups = "drop"
    ) |>
    group_by(group, stim, intensity_VAS) |>
    mutate(
      vas_z = scale(vas_mean)[, 1]
    ) |>
    ungroup() |>
    arrange(group, sub_id, stim, intensity_VAS) |>
    mutate(across(where(is.numeric) & !ends_with("_n"),
                  ~round(., 2)))
  
  summary_list[[s]] <- summary
}

# Combine into one table for CSV export
all_summaries <- bind_rows(summary_list, .id = "sess") |>
  select(sess, sub_id, group, stim, intensity_VAS, vas_mean, vas_sd, vas_n, vas_z)

# ── SAVE CSV ──────────────────────────────────────────────────────────────────

write.csv(all_summaries, OUT_CSV, row.names = FALSE)
message("Saved CSV: ", OUT_CSV)

# ── GENERATE INTERACTIVE HTML (session tabs) ──────────────────────────────────

html_head <- '
<!DOCTYPE html>
<html>
<head>
  <meta charset="UTF-8">
  <style>
    body {
      font-family: "Segoe UI", Tahoma, Geneva, Verdana, sans-serif;
      margin: 20px;
      background-color: #f5f5f5;
    }
    .container {
      max-width: 1200px;
      margin: 0 auto;
      background-color: white;
      padding: 20px;
      border-radius: 8px;
      box-shadow: 0 2px 4px rgba(0,0,0,0.1);
    }
    h1 {
      color: #333;
      border-bottom: 2px solid #0066cc;
      padding-bottom: 10px;
    }
    .info-box {
      background-color: #f0f7ff;
      border-left: 4px solid #0066cc;
      padding: 10px 15px;
      margin-bottom: 15px;
      font-size: 13px;
      color: #333;
    }
    .tabs {
      display: flex;
      gap: 5px;
      margin-bottom: 20px;
      border-bottom: 2px solid #ddd;
    }
    .tab-button {
      padding: 10px 20px;
      background-color: #f0f0f0;
      border: none;
      cursor: pointer;
      font-size: 14px;
      font-weight: 600;
      color: #333;
      border-radius: 4px 4px 0 0;
    }
    .tab-button.active {
      background-color: #0066cc;
      color: white;
    }
    .tab-button:hover {
      background-color: #0052a3;
      color: white;
    }
    .tab-content {
      display: none;
    }
    .tab-content.active {
      display: block;
    }
    table {
      width: 100%;
      border-collapse: collapse;
      font-size: 13px;
    }
    th {
      background-color: #0066cc;
      color: white;
      padding: 12px;
      text-align: left;
      font-weight: 600;
      cursor: pointer;
      user-select: none;
      border: 1px solid #0052a3;
    }
    th:hover {
      background-color: #0052a3;
    }
    td {
      padding: 10px 12px;
      border-bottom: 1px solid #ddd;
    }
    tr:hover {
      background-color: #f9f9f9;
    }
    tr:nth-child(even) {
      background-color: #fafafa;
    }
    .group-cognition { background-color: #e3f2fd; font-weight: 500; }
    .group-controle  { background-color: #fce4ec; font-weight: 500; }
    .group-exercise  { background-color: #e8f5e9; font-weight: 500; }
    .z-score-positive { color: #1565c0; }
    .z-score-negative { color: #d32f2f; }
    .metric-label {
      font-size: 11px;
      color: #666;
      font-weight: normal;
      display: block;
    }
    .legend {
      margin-top: 20px;
      padding: 15px;
      background-color: #f5f5f5;
      border-radius: 4px;
      font-size: 12px;
      line-height: 1.6;
    }
    .legend-box {
      display: inline-block;
      width: 20px;
      height: 20px;
      margin-right: 8px;
      vertical-align: middle;
      border-radius: 2px;
    }
  </style>
</head>
<body>
  <div class="container">
    <h1>PAPELOPA MRI VAS Summaries — Outlier Detection</h1>
    <div class="info-box">
      <strong>How to use:</strong> Click column headers to sort. Z-scores (green/red text) show how many SDs 
      each subject is from their group mean <u>within that modality & intensity</u>. 
      <span style="color:#c62828;font-weight:600;">⚠ OUTLIER</span> 
      flags |z| &gt; 2; <span style="color:#e65100;font-weight:600;">⚠ borderline</span> flags 1.5 &lt; |z| ≤ 2.
    </div>

    <div class="tabs">
      <button class="tab-button active" onclick="switchTab(\'sess-01\')"><strong>sess-01</strong></button>
      <button class="tab-button" onclick="switchTab(\'sess-02\')"><strong>sess-02</strong></button>
    </div>
'

# Build table HTML for each session
table_html <- ""
for (s in sessions) {
  is_active <- ifelse(s == sessions[1], "active", "")
  tab_content <- paste0('
    <div id="tab-', s, '" class="tab-content ', is_active, '">
      <table id="table-', s, '">
        <thead>
          <tr>
            <th onclick="sortTable(\'', s, '\', 0, \'text\')">Subject</th>
            <th onclick="sortTable(\'', s, '\', 1, \'text\')">Group</th>
            <th onclick="sortTable(\'', s, '\', 2, \'text\')">Modality</th>
            <th onclick="sortTable(\'', s, '\', 3, \'numeric\')">Intensity</th>
            <th onclick="sortTable(\'', s, '\', 4, \'numeric\')">VAS Mean ± SD</th>
            <th onclick="sortTable(\'', s, '\', 5, \'numeric\')">Z-score</th>
            <th>N</th>
          </tr>
        </thead>
        <tbody id="tbody-', s, '">
        </tbody>
      </table>
    </div>
  ')
  
  table_html <- paste0(table_html, tab_content)
}

html_script <- paste0('
    <div class="legend">
      <div><span class="legend-box" style="background-color:#e3f2fd;"></span><strong>Cognition</strong> group</div>
      <div><span class="legend-box" style="background-color:#fce4ec;"></span><strong>Controle</strong> group</div>
      <div><span class="legend-box" style="background-color:#e8f5e9;"></span><strong>Exercise</strong> group</div>
      <div style="margin-top:10px;"><strong>Z-scores:</strong> Computed within group for each (modality × intensity).
        Positive = above group mean; Negative = below group mean.</div>
    </div>
  </div>

  <script>
    // Data embeddings (populated by R)
    const data_sess_01 = ', toJSON(summary_list[[1]]), ';
    const data_sess_02 = ', toJSON(summary_list[[2]]), ';

    function switchTab(tabName) {
      const tabs = document.querySelectorAll(".tab-content");
      const buttons = document.querySelectorAll(".tab-button");
      
      tabs.forEach(tab => tab.classList.remove("active"));
      buttons.forEach(btn => btn.classList.remove("active"));
      
      document.getElementById("tab-" + tabName).classList.add("active");
      event.target.classList.add("active");
    }

    function formatMetric(mean, sd) {
      if (isNaN(mean) || mean === null) return "—";
      return mean.toFixed(1) + " ± " + sd.toFixed(1);
    }

    function formatZScore(z) {
      if (isNaN(z) || z === null) return "—";
      const className = z > 0 ? "z-score-positive" : (z < 0 ? "z-score-negative" : "");
      return `<span class="${className}">${z.toFixed(2)}</span>`;
    }

    function flagOutlier(z) {
      if (isNaN(z) || z === null) return "";
      if (Math.abs(z) > 2) return ` <span style="color:#c62828;font-weight:600;">⚠ OUTLIER</span>`;
      if (Math.abs(z) > 1.5) return ` <span style="color:#e65100;font-weight:600;">⚠ borderline</span>`;
      return "";
    }

    function populateTable(sess, data) {
      const tbody = document.getElementById("tbody-" + sess);
      data.forEach(row => {
        const tr = document.createElement("tr");
        const groupClass = "group-" + row.group;
        tr.className = groupClass;

        tr.innerHTML = `
          <td><strong>${row.sub_id}</strong></td>
          <td>${row.group}</td>
          <td>${row.stim}</td>
          <td>${row.intensity_VAS}</td>
          <td>${formatMetric(row.vas_mean, row.vas_sd)}</td>
          <td>${formatZScore(row.vas_z)}${flagOutlier(row.vas_z)}</td>
          <td>${row.vas_n}</td>
        `;
        tbody.appendChild(tr);
      });
    }

    function sortTable(sess, colIndex, type) {
      const tbody = document.getElementById("tbody-" + sess);
      const rows = Array.from(tbody.querySelectorAll("tr"));

      rows.sort((a, b) => {
        let aVal = a.cells[colIndex].innerText.trim();
        let bVal = b.cells[colIndex].innerText.trim();

        if (type === "numeric") {
          aVal = parseFloat(aVal) || 0;
          bVal = parseFloat(bVal) || 0;
          return aVal - bVal;
        } else {
          return aVal.localeCompare(bVal);
        }
      });

      tbody.innerHTML = "";
      rows.forEach(row => tbody.appendChild(row));
    }

    populateTable("sess-01", data_sess_01);
    populateTable("sess-02", data_sess_02);
  </script>
</body>
</html>
')

html_content <- paste0(html_head, table_html, html_script)
writeLines(html_content, OUT_HTML)
message("Saved HTML: ", OUT_HTML)

# ── SUMMARY ───────────────────────────────────────────────────────────────────

cat("\n=== MRI VAS Summaries Complete ===\n")

for (s in sessions) {
  data <- summary_list[[s]]
  cat("\n--- ", toupper(s), " ---\n", sep = "")
  cat("Subjects:", n_distinct(data$sub_id), "\n")
  print(
    data |>
      group_by(group) |>
      summarise(n = n_distinct(sub_id), .groups = "drop")
  )
  cat("Outliers (|z| > 2):", sum(abs(data$vas_z) > 2, na.rm = TRUE), "\n")
}

cat("\n✓ Open mri_vas_summaries.html in your browser to view the interactive tables.\n")

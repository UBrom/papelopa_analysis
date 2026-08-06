# scripts/papelopa_summarize_individuals_intervention.R
#
# Intervention VAS individual summaries, stratified by block type (pre/active/post).
# Each block type gets a separate table with per-subject means and z-scores
# computed within group.
#
# Outputs:
#   - CSV: derivatives/summary_tables/intervention_vas_summaries.csv
#   - HTML: derivatives/summary_tables/intervention_vas_summaries.html (three tabs)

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
OUT_CSV  <- file.path(OUT_DIR, "intervention_vas_summaries.csv")
OUT_HTML <- file.path(OUT_DIR, "intervention_vas_summaries.html")

MASTER_TABLE <- file.path(PROJECT_ROOT, "data", "master_table.csv")

if (!dir.exists(OUT_DIR)) dir.create(OUT_DIR, recursive = TRUE)

# ── LOAD DATA ─────────────────────────────────────────────────────────────────

master <- read.csv(MASTER_TABLE, stringsAsFactors = FALSE)

# Filter to intervention data only
intervention_data <- master |>
  filter(!is.na(vas_rating),
         block_type %in% c("pre", "active", "post"),
         group %in% GROUPS_TO_PLOT)

# ── CALCULATE SUMMARIES BY BLOCK TYPE ─────────────────────────────────────────

block_types <- c("pre", "active", "post")
summary_list <- list()

for (bt in block_types) {
  summary <- intervention_data |>
    filter(block_type == bt) |>
    group_by(sub_id, group) |>
    summarise(
      block_type = bt,
      vas_mean = mean(vas_rating, na.rm = TRUE),
      vas_sd   = sd(vas_rating, na.rm = TRUE),
      vas_n    = sum(!is.na(vas_rating)),
      .groups = "drop"
    ) |>
    group_by(group) |>
    mutate(
      vas_z = scale(vas_mean)[, 1]
    ) |>
    ungroup() |>
    arrange(group, sub_id) |>
    mutate(across(where(is.numeric) & !ends_with("_n"),
                  ~round(., 2)))
  
  summary_list[[bt]] <- summary
}

# Combine into one table for CSV export
all_summaries <- bind_rows(summary_list) |>
  select(block_type, sub_id, group, vas_mean, vas_sd, vas_n, vas_z)

# ── SAVE CSV ──────────────────────────────────────────────────────────────────

write.csv(all_summaries, OUT_CSV, row.names = FALSE)
message("Saved CSV: ", OUT_CSV)

# ── GENERATE INTERACTIVE HTML (three tabs) ────────────────────────────────────

# Helper: format metric with mean ± SD
format_metric <- function(mean, sd) {
  if (is.na(mean) || mean == "NA") return("—")
  paste0(round(mean, 1), " ± ", round(sd, 1))
}

# Helper: flag outliers
flag_outlier <- function(z) {
  if (is.na(z)) return("")
  if (abs(z) > 2) return(' <span style="color:#c62828;font-weight:600;">⚠ OUTLIER</span>')
  if (abs(z) > 1.5) return(' <span style="color:#e65100;font-weight:600;">⚠ borderline</span>')
  return("")
}

# Build HTML
html_head <- '
<!DOCTYPE html>
<html>
<head>
  <meta charset="UTF-8">
  <title>PAPELOPA Intervention VAS Summaries</title>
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
    <h1>PAPELOPA Intervention VAS Summaries — Outlier Detection</h1>
    <div class="info-box">
      <strong>How to use:</strong> Click column headers to sort. Z-scores (green/red text) show how many SDs 
      each subject is from their group mean <u>within that phase</u>. 
      <span style="color:#c62828;font-weight:600;">⚠ OUTLIER</span> flags |z| > 2; 
      <span style="color:#e65100;font-weight:600;">⚠ borderline</span> flags 1.5 < |z| ≤ 2.
    </div>

    <div class="tabs">
      <button class="tab-button active" onclick="switchTab(\'pre\')"><strong>Pre</strong></button>
      <button class="tab-button" onclick="switchTab(\'active\')"><strong>Active</strong></button>
      <button class="tab-button" onclick="switchTab(\'post\')"><strong>Post</strong></button>
    </div>
'

# Build table HTML structure (without data embedding yet)
table_html <- ""
for (bt in block_types) {
  tab_content <- paste0('
    <div id="tab-', bt, '" class="tab-content ', ifelse(bt == "pre", "active", ""), '">
      <table id="table-', bt, '">
        <thead>
          <tr>
            <th onclick="sortTable(\'', bt, '\', 0, \'text\')">Subject</th>
            <th onclick="sortTable(\'', bt, '\', 1, \'text\')">Group</th>
            <th onclick="sortTable(\'', bt, '\', 2, \'numeric\')">VAS Mean ± SD</th>
            <th onclick="sortTable(\'', bt, '\', 3, \'numeric\')">Z-score</th>
            <th>N Ratings</th>
          </tr>
        </thead>
        <tbody id="tbody-', bt, '">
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
      <div style="margin-top:10px;"><strong>Z-scores:</strong> Computed within group for each phase (mean = 0, SD = 1).
        Positive = above group mean; Negative = below group mean.</div>
    </div>
  </div>

  <script>
    // Data embeddings (populated by R)
    const data_pre = ', toJSON(summary_list[[1]]), ';
    const data_active = ', toJSON(summary_list[[2]]), ';
    const data_post = ', toJSON(summary_list[[3]]), ';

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

    function populateTable(blockType, data) {
      const tbody = document.getElementById("tbody-" + blockType);
      data.forEach(row => {
        const tr = document.createElement("tr");
        const groupClass = "group-" + row.group;
        tr.className = groupClass;

        tr.innerHTML = `
          <td><strong>${row.sub_id}</strong></td>
          <td>${row.group}</td>
          <td>${formatMetric(row.vas_mean, row.vas_sd)}</td>
          <td>${formatZScore(row.vas_z)}${flagOutlier(row.vas_z)}</td>
          <td>${row.vas_n}</td>
        `;
        tbody.appendChild(tr);
      });
    }

    function sortTable(blockType, colIndex, type) {
      const tbody = document.getElementById("tbody-" + blockType);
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

    // Populate all tables
    populateTable("pre", data_pre);
    populateTable("active", data_active);
    populateTable("post", data_post);
  </script>
</body>
</html>
')

html_content <- paste0(html_head, table_html, html_script)
writeLines(html_content, OUT_HTML)
message("Saved HTML: ", OUT_HTML)

# ── SUMMARY ───────────────────────────────────────────────────────────────────

cat("\n=== Intervention VAS Summaries Complete ===\n")

for (bt in block_types) {
  data <- summary_list[[bt]]
  cat("\n--- ", toupper(bt), " phase ---\n", sep = "")
  cat("Subjects:", n_distinct(data$sub_id), "\n")
  print(
    data |>
      group_by(group) |>
      summarise(n = n_distinct(sub_id), .groups = "drop")
  )
  cat("Outliers (|z| > 2):", sum(abs(data$vas_z) > 2, na.rm = TRUE), "\n")
}

cat("\n✓ Open intervention_vas_summaries.html in your browser to view the interactive tables.\n")

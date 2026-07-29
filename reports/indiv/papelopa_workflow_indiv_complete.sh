#!/bin/bash
# papelopa_workflow_indiv_complete.sh
# Run individual plots + render HTML report for a single subject

if [ -z "$1" ]; then
  echo "Usage: ./papelopa_workflow_indiv_complete.sh 015"
  exit 1
fi

SUB_ID=$1

# Navigate to papelopa_analysis root
PROJECT_ROOT="$(cd "$(dirname "$0")/../../" && pwd)"
cd "$PROJECT_ROOT" || exit 1

# Convert WSL path to Windows path with forward slashes
PROJECT_ROOT_WIN=$(cygpath -w "$PROJECT_ROOT" | sed 's/\\/\//g')

echo "→ Running individual plots for sub-$SUB_ID..."
R -e "setwd('$PROJECT_ROOT_WIN'); source('reports/indiv/papelopa_plot_indiv_batch.R'); papelopa_plot_indiv_batch('$SUB_ID')" || exit 1

echo "→ Rendering HTML report..."
quarto render reports/indiv/papelopa_report_indiv_descriptive.qmd \
  -P sub_id:"$SUB_ID" || exit 1

# Rename to include subject ID
mv "reports/indiv/papelopa_report_indiv_descriptive.html" \
   "reports/indiv/papelopa_report_indiv_descriptive_sub-$SUB_ID.html"

echo "✓ Completed all plots and report for sub-$SUB_ID"


#!/usr/bin/env bash
set -euo pipefail

# Run the full SOMA feasibility analysis pipeline end-to-end.
# Usage:
#   ./run_all_analysis.sh
#   ./run_all_analysis.sh --with-export

WITH_EXPORT=0
if [[ "${1:-}" == "--with-export" ]]; then
  WITH_EXPORT=1
fi

if ! command -v Rscript >/dev/null 2>&1; then
  echo "Error: Rscript not found in PATH. Please install R and retry." >&2
  exit 1
fi

echo "SOMA EMA Feasibility: full analysis run"
echo "Working directory: $(pwd)"
echo "Started: $(date)"

declare -a SCRIPTS=(
  "R/01_consort.R"
  "R/02_demographics.R"
  "R/03_engagement_compliance.R"
  "R/04_retention.R"
  "R/05_prediction.R"
  "R/06_at_risk.R"
  "R/07_weekly.R"
  "R/08_group_aggregate.R"
  "R/09_group_weekly.R"
  "R/11_prediction_feature_sets.R"
  "R/12_compliance_definitions.R"
  "R/13_weekly_trends.R"
  "R/14_landmark_prediction.R"
  "R/19_checkin_duration.R"
  # R/15 must run last among the table builders: it only formats outputs
  # written by the scripts above.
  "R/15_supplement_tables.R"
  # R/20 runs after everything: it reads the exported models and samples.
  "R/20_stats_manifest.R"
)

for script in "${SCRIPTS[@]}"; do
  echo
  echo "============================================================"
  echo "Running ${script}"
  echo "============================================================"
  Rscript "${script}"
done

if [[ ${WITH_EXPORT} -eq 1 ]]; then
  echo
  echo "============================================================"
  echo "Running optional public-data export"
  echo "============================================================"
  Rscript "R/export_public_data.R"
fi

echo
echo "Pipeline completed successfully: $(date)"
echo "Figures: output/figures"
echo "Tables:  output/tables"

# SOMA EMA Feasibility Study

[![Preprint DOI](https://img.shields.io/badge/Preprint-10.64898%2F2026.06.08.26355180-blue)](https://doi.org/10.64898/2026.06.08.26355180)
[![Code License: MIT](https://img.shields.io/badge/Code-MIT-green.svg)](https://opensource.org/licenses/MIT)
[![Data License: CC BY-NC 4.0](https://img.shields.io/badge/Data-CC%20BY--NC%204.0-lightgrey.svg)](https://creativecommons.org/licenses/by-nc/4.0/)
[![Open data](https://img.shields.io/badge/Open%20data-10.5281%2Fzenodo.25438102-orange.svg)](https://doi.org/10.5281/zenodo.25438102)
[![Restricted data](https://img.shields.io/badge/Restricted%20data-10.5281%2Fzenodo.25439207-red.svg)](https://doi.org/10.5281/zenodo.25439207)

Analysis code reproducing every figure and table for:

> **Daily digital symptom monitoring can be sustained over months but requires attention to early retention**
>
> Gunsilius, Pei, Carayannopoulos & Petzschner (2026). Under review; preprint at
> [10.64898/2026.06.08.26355180](https://doi.org/10.64898/2026.06.08.26355180)

## What This Repository Contains

Analysis code that reproduces every figure and table in the manuscript and its
Supplementary Information.

**The data is not in this repository.** It is archived on Zenodo in two
records, and the scripts read it from `data/`:

| Record | Contents | DOI |
|---|---|---|
| Open | 8 files: check-ins, screen timing, participants, flow counts and the aggregate pain files | [`10.5281/zenodo.25438102`](https://doi.org/10.5281/zenodo.25438102) |
| Restricted | `p1_baseline.csv`: age, sex, education and T0 questionnaire scores. Access on request | [`10.5281/zenodo.25439207`](https://doi.org/10.5281/zenodo.25439207) |

### Getting the data

```bash
# 1. Download the open record from https://doi.org/10.5281/zenodo.25438102
#    and unzip its CSV files into:
mkdir -p data/public && mv p1_*.csv data/public/

# 2. Optional: request the restricted record at https://doi.org/10.5281/zenodo.25439207
#    and place the file at:
mkdir -p data/restricted && mv p1_baseline.csv data/restricted/
```

The pipeline runs **with or without** the restricted file. Without it, the
analyses that need age, sex or the questionnaire scores are skipped and the
script says which outputs were not produced: Table 1's participant-level rows,
the Cox model, the prediction analyses and Supplementary Tables 2-3. 140 of the
158 rows in `results/stats_manifest.csv` need only the open record.

`data/README.md` documents every column of every file, with units.

## Repository Structure

```
soma-ema-feasibility/
├── README.md
├── LICENSE
├── CITATION.cff
├── FIGURE_TABLE_MAP.md
├── run_all_analysis.sh
├── data/
│   ├── README.md          <- the codebook; the CSVs come from Zenodo
│   ├── public/            <- place the open record's files here
│   └── restricted/        <- place p1_baseline.csv here, if you have it
├── R/                     <- the analysis pipeline, 00 through 20
├── output/
│   ├── figures/
│   └── tables/
└── results/               <- stats_manifest.csv and figure_counts.csv
```

## Prerequisites

- R >= 4.2
- Packages used across scripts:

```r
install.packages(c(
  "readr", "dplyr", "tidyr", "ggplot2", "ggdist", "patchwork",
  "broom", "knitr", "survival", "glmnet", "lme4", "lmerTest"
))
```

## How To Run The Full Analysis

### Option 1 (recommended): one-command full pipeline

From the repository root:

```bash
./run_all_analysis.sh
```

Optional: also export public analysis datasets at the end:

```bash
./run_all_analysis.sh --with-export
```

### Option 2: run scripts manually in order

```bash
Rscript R/01_consort.R
Rscript R/02_demographics.R
Rscript R/03_engagement_compliance.R
Rscript R/04_retention.R
Rscript R/05_prediction.R
Rscript R/06_at_risk.R
Rscript R/07_weekly.R
Rscript R/08_group_aggregate.R
Rscript R/09_group_weekly.R
Rscript R/11_prediction_feature_sets.R
Rscript R/12_compliance_definitions.R
Rscript R/13_weekly_trends.R
Rscript R/14_landmark_prediction.R
Rscript R/19_checkin_duration.R
# R/15 must run last: it only formats outputs written by the scripts above.
Rscript R/15_supplement_tables.R
```

## Script-to-Output Mapping

| Script | Main outputs |
|--------|--------------|
| `R/01_consort.R` | Figure 1 (`fig1_consort`) |
| `R/02_demographics.R` | Table 1 (`table1_demographics.csv`) |
| `R/03_engagement_compliance.R` | Figure 2 (`fig2_engagement`), Figure 3 (`fig3_compliance`), Table 3 (`table3_engagement.csv`) |
| `R/04_retention.R` | Figure 4 (`fig4_retention`), Table 4 (`table4_retention.csv`), Cox/KM supplementary tables |
| `R/05_prediction.R` | S-Figure 2 (`sfig2_prediction`), prediction supplementary tables |
| `R/06_at_risk.R` | Figure 5 (`fig5_at_risk`), Table 5 (`table5_at_risk.csv`), at-risk supplementary tables |
| `R/07_weekly.R` | Figure 6 (`fig6_weekly`), weekly supplementary tables |
| `R/08_group_aggregate.R` | S-Figure 3 (`sfig3_group_engagement`), S-Table 4 (`supplementary/stable4_engagement_bygroup.csv`) |
| `R/09_group_weekly.R` | S-Figure 4 (`sfig4_group_weekly`) |
| `R/11_prediction_feature_sets.R` | `prediction_feature_sets.csv` (baseline-only vs full model) |
| `R/12_compliance_definitions.R` | `compliance_definitions.csv` (all five compliance definitions, incl. same-day conjunction) |
| `R/13_weekly_trends.R` | `weekly_trend_models.csv` (within-person compliance trends, mixed-effects) |
| `R/14_landmark_prediction.R` | `landmark_prediction.csv` (day-14 landmark specifications) |
| `R/19_checkin_duration.R` | S-Figure 5 (`sfig5_checkin_duration`), `duration_results.csv`, `duration_weekly.csv` |

`R/19_checkin_duration.R` produces Supplementary Figure 5 and every statistic quoted in
Supplementary Results 5, writing all 36 of them to
`supplementary/duration_results.csv` so the supplement has a single reproducible source. It
reads `data/p1_paradata.csv`, the per-check-in screen timing described in
[`data/README.md`](data/README.md), and runs from a public clone like every other script
in the pipeline.

Response times are not in the app's standard export (`createdAt == updatedAt` in every
record). They were recovered from the raw application logs, where each response carries a
`timeline` array of screen-load events with their own timestamps;
that extraction is performed inside the internal pipeline. Coverage is complete: every one of the
26,898 in-window responses from all 214 participants carries a screen-event timeline. (An
earlier 2024-07-24 export reached only 73.4% of responses from 148 participants; for the
19,745 responses common to both, durations are unchanged.)

`R/15_supplement_tables.R` assembles the formatted supplementary tables
(`stable2`-`stable3`, `stable5`-`stable7`) from outputs written by the earlier
scripts, using the manuscript's own numbering (see FIGURE_TABLE_MAP.md). It fits no models and
performs no new computation, so it must run last; `run_all_analysis.sh` places it there.
Before it existed these tables were assembled by hand, which meant a pipeline rerun left
them silently stale.

The comparison of pain intensity between momentary and voluntary check-ins is
**not reproducible here at check-in level**: per-check-in symptom ratings are
not released. The script that computes it runs inside the internal analysis
pipeline and is not part of this repository. Its result is still reproducible
from the open record, because the test operates on per-person means, which
`p1_pain_by_type.csv` publishes; see `VOL_signedrank_all` in
`results/stats_manifest.csv`.

## Package Version Notes

The scripts were developed and tested with **tidyr 1.2.x**. Starting with **tidyr 1.3.0**, `pivot_longer()` rejects column names containing `\n` (newline characters) with the error `` `spec$.name` must be unique ``. The scripts have been updated to be compatible with **tidyr ≥ 1.3** (current CRAN version: 1.3.1) — anyone installing packages fresh from CRAN will not encounter this issue.

If you are using an older environment and see unexpected `pivot_longer` errors in `R/03_engagement_compliance.R` or `R/08_group_aggregate.R`, update tidyr:

```r
install.packages("tidyr")
```

## Notes on Reproducibility

- All analysis scripts source `R/00_setup.R` for shared parameters, themes, and helper functions.
- Core study constants are standardized there (`STUDY_WINDOW = 122`, `DROPOUT_GAP = 14`, `N_WEEKS = 17`).
- Outputs are written to `output/figures/` and `output/tables/`.

## Output Checklist (Post-Run)

After running `./run_all_analysis.sh`, verify these files exist.

### Main Figures

- `output/figures/fig1_consort.png`
- `output/figures/fig2_engagement.png`
- `output/figures/fig3_compliance.png`
- `output/figures/fig4_retention.png`
- `output/figures/sfig2_prediction.png`
- `output/figures/fig5_at_risk.png`
- `output/figures/fig6_weekly.png`
- `output/figures/sfig3_group_engagement.png`
- `output/figures/sfig4_group_weekly.png`
- `output/figures/sfig5_checkin_duration.png`

### Main Tables

- `output/tables/table1_demographics.csv`
- `output/tables/table3_engagement.csv`
- `output/tables/table4_retention.csv`
- `output/tables/table5_at_risk.csv`
- `output/tables/supplementary/stable4_engagement_bygroup.csv`

### Key Supplementary Tables

- `output/tables/supplementary/retention_cox.csv`
- `output/tables/supplementary/prediction_summary.csv`
- `output/tables/supplementary/prediction_coefficients.csv`
- `output/tables/supplementary/prediction_at_risk.csv`
- `output/tables/supplementary/compliance_tiers.csv`
- `output/tables/supplementary/weekly_engagement.csv`
- `output/tables/supplementary/weekly_user_compliance.csv`
- `output/tables/supplementary/per_user_metrics.csv`
- `output/tables/supplementary/duration_results.csv`
- `output/tables/supplementary/duration_weekly.csv`

## Citation

```bibtex
@article{petzschner2026soma,
  title={Daily digital symptom monitoring can be sustained over months but requires attention to early retention},
  author={Chloe Z. Gunsilius, Pangzhongyuan Pei, Alexios Carayannopoulos, Frederike H. Petzschner},
  journal={medRxiv},
  year={2026},
  doi={10.64898/2026.06.08.26355180},
  note={Preprint; the peer-reviewed version is under review}
}
```

## License

- Code: MIT License
- Data: CC BY-NC 4.0

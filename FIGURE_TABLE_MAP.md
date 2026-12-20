# Figure and table map

Code output names follow the manuscript's numbering: `figN_*` for a main-text
figure, `sfigN_*` for a supplementary figure, `tableN_*` and `stableN_*` for
tables. Renumbered 2026-12-13 after the revision moved the prediction and group
analyses to the Supplementary Information; before that the code carried the
original submission's numbering (10 main figures), which no longer matched.

## Main text — figures

| Manuscript | Content | Code output | Script |
|---|---|---|---|
| Figure 1 | Participant flow (CONSORT) | `figures/fig1_consort` | R/01 |
| Figure 2 | Engagement over four months (A–D) | `figures/fig2_engagement` | R/03 |
| Figure 3 | Prompted compliance, full window (A–B) | `figures/fig3_compliance` | R/03 |
| Figure 4 | Kaplan–Meier retention (A–D) | `figures/fig4_retention` | R/04 |
| Figure 5 | Individual activity, at-risk adjusted compliance (A–D) | `figures/fig5_at_risk` | R/06 |
| Figure 6 | Weekly engagement and compliance trajectories (A–F) | `figures/fig6_weekly` | R/07 |

## Main text — tables

| Manuscript | Content | Code output | Script |
|---|---|---|---|
| Table 1 | Baseline demographic and clinical characteristics | `tables/table1_demographics.csv` | R/02 |
| Table 2 | Per-user engagement and compliance metric definitions | — not generated (definitions table) | — |
| Table 3 | Engagement and compliance summary | `tables/table3_engagement.csv` | R/03 |
| Table 4 | Kaplan–Meier retention estimates | `tables/table4_retention.csv` | R/04 |
| Table 5 | Compliance, full window vs at-risk period | `tables/table5_at_risk.csv` | R/06 |

Table numbering has no gap: there is no main-text Table 6. The two "Table 6"
strings in the manuscript text are line-wrapped "Supplementary Table 6".

## Supplementary Information — figures

| Manuscript | Content | Code output | Script |
|---|---|---|---|
| S-Figure 1 | Soma app screenshots | `figures/sfig1_app.png/.ai` (hand-made, not script-generated) | — |
| S-Figure 2 | Elastic net prediction of disengagement (A–D) | `figures/sfig2_prediction` | R/05 |
| S-Figure 3 | Engagement and compliance by pain group (A–F) | `figures/sfig3_group_engagement` | R/08 |
| S-Figure 4 | Weekly trajectories by pain group (A–F) | `figures/sfig4_group_weekly` | R/09 |
| S-Figure 5 | Evening check-in duration | `figures/sfig5_checkin_duration` | R/19 |

**Every manuscript-cited figure and table can now be regenerated from a public
clone.** S-Figure 5 was the last exception: it used to be built by R/17 into a
gitignored folder from internal paradata. It is now produced by
`R/19_checkin_duration.R` from `data/p1_paradata.csv`, which is part of the data
release, and R/19 is in `run_all_analysis.sh`. The 36 quantities behind
Supplementary Results 5 reproduce identically from the public data; verified
against the internal R/18 output on 2026-12-19.

## Supplementary Information — tables

| Manuscript | Content | Code output | Script |
|---|---|---|---|
| S-Table 1 | Retention ascertainment summary | `tables/supplementary/stable1_retention_ascertainment.csv` | R/04 |
| S-Table 2 | Prediction results across specifications | `tables/supplementary/stable2_prediction_specifications.csv` | R/15 |
| S-Table 3 | Elastic net coefficients | `tables/supplementary/stable3_elastic_net_coefficients.csv` | R/15 |
| S-Table 4 | Engagement and compliance by pain group | `tables/supplementary/stable4_engagement_bygroup.csv` | R/08 |
| S-Table 5 | Within-person compliance slopes, five specifications | `tables/supplementary/stable5_compliance_slopes.csv` | R/15 |
| S-Table 6 | Group-by-week interaction models | `tables/supplementary/stable6_group_week_interaction.csv` | R/15 |
| S-Table 7 | Mean (SD) compliance by metric and group | `tables/supplementary/stable7_compliance_means.csv` | R/15 |

`stable5_compliance_slopes_by_metric.csv` is S-Table 5 transposed (one row per
metric), and additionally carries the GLMM odds ratios and the OLS true medians
that the S-Table 5 footnote quotes but the table body does not show. It is not a
separate supplementary table.

**Both `stable5_*` files and `stable6_*` carry a fifth metric, same-day
conjunction, that the printed S-Tables 5 and 6 omit.** S-Results 3 quotes five
conjunction p-values that therefore appear in no printed table.

## Outputs that appear in neither document

| Code output | Where it is used | Script |
|---|---|---|
| `figures/respfig_checkin_type` | Response to reviewers, R1 comment 2 (voluntary vs momentary pain ratings). Drawn at check-in level, so it is not reproducible from the data release and is not part of this repository | internal pipeline |
| `figures/reviewer/unused_response_variability` | Not used. Within-week rating variability; superseded by the duration analysis | R/17 (internal) |
| `unused_engagement_bygroup` | Not produced — the block in R/03 that would write it is inside `if (FALSE)` | R/03 |
| `supplementary/response_quality_trends.csv` | Not used. Response-variability analysis; no consumer | R/16 |
| `supplementary/response_quality_weekly.csv` | Not cited; consumed by R/17 for the unused variability figure | R/16 |
| `figures/fig1_consort_flow_diagram.png/.svg` | Hand-made CONSORT alternative. **Check which version is the published Figure 1** — this one carries the n = 27 withdrawal box the main text describes; R/01's output does not | — |

## Supporting outputs behind reported numbers

These are not numbered tables but carry quantities quoted in the text:

| File | What it backs |
|---|---|
| `supplementary/weekly_trend_models.csv` | within-person slopes, all specifications |
| `supplementary/weekly_trend_glmm.csv` | binomial GLMM row of S-Table 5 |
| `supplementary/weekly_trend_nonparametric.csv` | Wilcoxon row of S-Table 5, pseudomedian and true median |
| `supplementary/weekly_trend_group_slopes.csv` | S-Table 6 simple slopes |
| `supplementary/compliance_definitions.csv`, `compliance_tiers.csv` | Table 3 tier counts |
| `supplementary/compliance_means_benchmark.csv` | S-Table 7 source |
| `supplementary/prediction_*.csv`, `landmark_prediction.csv` | S-Tables 2–3, S-Results 1 |
| `supplementary/retention_cox.csv`, `retention_km_*.csv` | Table 4, Figure 4 |
| `supplementary/duration_results.csv` | every number in S-Results 5 (36 quantities) |
| `supplementary/duration_weekly.csv` | the series plotted in S-Figure 5 |
| `supplementary/checkin_type_pain_*.csv` | R1 comment 2 response |

## Known count discrepancy

The response letter states the supplement provides "4 additional figures and 7
tables". It now provides **5** figures (S-Figures 1–5) and 7 tables; S-Figure 5
(duration) was added after that sentence was written. The letter's sentence
needs updating to 5.

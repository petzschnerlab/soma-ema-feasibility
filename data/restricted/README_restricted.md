# Restricted data — SOMA EMA feasibility study

One file: **`p1_baseline.csv`**, 214 rows × 12 columns.

| Column | Unit | Description |
|---|---|---|
| `participant_id` | integer 1–214 | Joins to the open release |
| `pain_group` | factor | Healthy (41), Acute (19), Chronic (154) |
| `pain_group_broad` | factor | Healthy (41) or Pain (173) |
| `age` | years, 18–83 | Missing for 1 participant |
| `sex` | factor | Sex at birth, Female / Male. Missing for 1 participant |
| `education` | factor | ≤ High School / Associate-Bachelor / Graduate+ |
| `pain_intensity` | 0–10 | T0 pain intensity |
| `pain_interference` | 0–10 | T0 interference with daily activities |
| `pain_distress` | 0–10 | T0 pain-related distress |
| `phq8` | 0–24 | PHQ-8 depression total |
| `gad7` | 0–21 | GAD-7 anxiety total |
| `pcs` | 0–52 | Pain Catastrophizing Scale total |

All measured once, at enrollment. Full column notes are in the open release's
`README.md`, which documents this file alongside the other eight:
**10.5281/zenodo.25438102**.

## Why this file is separate

Age and sex are the fields that make a participant findable; the questionnaire
totals are the fields that would be exposed if one were found. The open release
is built so that neither is available there.

Measured across the 214 participants:

| Combination | Unique |
|---|---|
| Open files alone | 30 / 214 (14.0%) |
| **This file alone** — age + sex + education + pain group | **141 / 214 (65.9%)** |
| **Both linked** | **200 / 214 (93.5%)** |

Linking this file to the open release identifies most participants and attaches
a depression, anxiety and pain-catastrophizing score to each. That is the risk
the access condition exists to manage.

## Conditions of use

Access is granted for non-commercial research to requesters who state their
name, institution and intended use, and who agree not to attempt to
re-identify participants, not to share the data further, not to publish
individual-level data, and to cite the dataset.

In full, by requesting this file you agree:

1. **Non-commercial research use only.**
2. **No re-identification.** You will not attempt to identify any participant,
   alone or by linking to any other dataset.
3. **No redistribution.** You will not pass the file on. Direct others to
   request it themselves.
4. **No individual-level publication.** Report aggregate results. Do not
   publish rows, or any figure from which a row could be read.
5. **Cite the dataset**, using the DOI below.

## How to request access

Through the Zenodo record: **10.5281/zenodo.25439207**

Requests are reviewed by Chloe Z. Gunsilius. Expect a response within **10
working days**.

## What you can reproduce with it

All 158 rows of `results/stats_manifest.csv`. Without it, 140 are reproducible
and the 18 marked `requires_restricted` are not: 9 Table 1 rows (age, sex,
education and the six questionnaire and pain scores), the 4 Cox model rows,
and the 5 univariate prediction tests.

The other 7 Table 1 rows — gender, race, ethnicity, marital status, household
income and the two pain-duration items — are reproduced from
`p1_table1_counts.csv` in the open release and need nothing from here.

Place the file at `data/restricted/p1_baseline.csv` and rerun
`./run_all_analysis.sh`; the scripts detect it and include those analyses. With
it absent they skip them and say so, rather than writing partial tables.

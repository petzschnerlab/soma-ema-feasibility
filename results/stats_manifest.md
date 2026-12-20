# Statistics manifest

Generated 2026-12-20 01:15 from commit `f1c8a23c`.

Every inferential test reported in the manuscript or the Supplementary Information. Quote from the `formatted` column; do not retype numbers.

**158 tests**: 40 in the main text, 118 in the supplement. 0 could not be computed from the public data.

## Main text

### Methods > Participants: Table 1

| stat_id | Description | n | Full statistics | Appears in |
|---|---|---|---|---|
| `T1_gender` | Gender, Healthy vs Pain | 41 vs 173 | Fisher's exact test (Monte Carlo, B = 10,000), p = 0.862, Cramer's V = 0.04, 95% CI 0.00 to 0.14 | Table 1 row "Gender" |
| `T1_race` | Race, Healthy vs Pain | 41 vs 173 | Fisher's exact test (Monte Carlo, B = 10,000), p = 0.038, Cramer's V = 0.18, 95% CI 0.00 to 0.30 | Table 1 row "Race" |
| `T1_ethnicity` | Ethnicity, Healthy vs Pain | 41 vs 173 | Fisher's exact test, p = 0.772, OR = 0.73, 95% CI 0.13 to 2.70 | Table 1 row "Ethnicity" |
| `T1_marital` | Marital status, Healthy vs Pain | 41 vs 173 | Fisher's exact test (Monte Carlo, B = 10,000), p = 0.924, Cramer's V = 0.03, 95% CI 0.00 to 0.12 | Table 1 row "Marital status" |
| `T1_income` | Household income, Healthy vs Pain | 41 vs 173 | Fisher's exact test (Monte Carlo, B = 10,000), p = 0.698, Cramer's V = 0.08, 95% CI 0.00 to 0.17 | Table 1 row "Household income" |
| `T1_regpain` | Regular pain duration, Healthy vs Pain | 41 vs 173 | Fisher's exact test (Monte Carlo, B = 10,000), p < 0.001, Cramer's V = 0.89, 95% CI 0.75 to 1.00 | Table 1 row "Regular pain duration" |
| `T1_irregpain` | Irregular pain duration, Healthy vs Pain | 41 vs 173 | Fisher's exact test (Monte Carlo, B = 10,000), p < 0.001, Cramer's V = 0.72, 95% CI 0.58 to 0.85 | Table 1 row "Irregular pain duration" |
| `T1_age` | Age, years, Healthy vs Pain | 41 vs 172 | W = 3310, p = 0.543, r = 0.06, 95% CI -0.13 to 0.25 | Table 1 row "Age, years" |
| `T1_painint` | Pain intensity (0-10), Healthy vs Pain | 41 vs 173 | W = 1.5, p < 0.001, r = 1.00, 95% CI 1.00 to 1.00 | Table 1 row "Pain intensity (0-10)" |
| `T1_paininterf` | Pain interference (0-10), Healthy vs Pain | 41 vs 173 | W = 53, p < 0.001, r = 0.99, 95% CI 0.98 to 0.99 | Table 1 row "Pain interference (0-10)" |
| `T1_paindist` | Pain distress (0-10), Healthy vs Pain | 41 vs 173 | W = 7, p < 0.001, r = 1.00, 95% CI 1.00 to 1.00 | Table 1 row "Pain distress (0-10)" |
| `T1_phq8` | PHQ-8 (depression), Healthy vs Pain | 41 vs 173 | W = 1137.5, p < 0.001, r = 0.68, 95% CI 0.56 to 0.77 | Table 1 row "PHQ-8 (depression)" |
| `T1_gad7` | GAD-7 (anxiety), Healthy vs Pain | 41 vs 173 | W = 1859.5, p < 0.001, r = 0.48, 95% CI 0.31 to 0.61 | Table 1 row "GAD-7 (anxiety)" |
| `T1_pcs` | PCS (pain catastrophizing), Healthy vs Pain | 41 vs 173 | W = 1254, p < 0.001, r = 0.65, 95% CI 0.52 to 0.75 | Table 1 row "PCS (pain catastrophizing)" |
| `T1_sex` | Sex at birth, Healthy vs Pain | 41 vs 172 | Fisher's exact test, p = 0.653, OR = 0.84, 95% CI 0.33 to 2.32 | Table 1 row "Sex at birth" |
| `T1_education` | Education, Healthy vs Pain | 41 vs 173 | Fisher's exact test (Monte Carlo, B = 10,000), p = 0.090, Cramer's V = 0.15, 95% CI 0.00 to 0.27 | Table 1 row "Education" |

### Results > Retention was sustained in nearly half the sample across four months

| stat_id | Description | n | Full statistics | Appears in |
|---|---|---|---|---|
| `RET_logrank_group_14d` | Healthy vs Pain, retention, primary 14-day disengagement threshold | 41 vs 173 | chi2(1) = 7.02, p = 0.008, HR = 2.15, 95% CI 1.20 to 3.84 | text; Table 4 rows "Healthy" and "Pain"; Figure 4D legend; Supplement S-Results 2 |
| `RET_logrank_group_7d` | Healthy vs Pain, 7-day disengagement threshold | 41 vs 173 | chi2(1) = 5.11, p = 0.024, HR = 1.72, 95% CI 1.07 to 2.77 | text; Table 4 |
| `RET_logrank_group_28d` | Healthy vs Pain, 28-day disengagement threshold | 41 vs 173 | chi2(1) = 7.71, p = 0.005, HR = 2.56, 95% CI 1.29 to 5.10 | text; Table 4 |
| `RET_logrank_group_evening` | Healthy vs Pain, retention on evening check-ins only | 41 vs 173 | chi2(1) = 6.70, p = 0.010, HR = 1.98, 95% CI 1.17 to 3.35 | Table 4 |
| `RET_logrank_group_momentary` | Healthy vs Pain, retention on momentary check-ins only | 41 vs 173 | chi2(1) = 0.00, p = 0.955, HR = 1.01, 95% CI 0.69 to 1.49 | Table 4 |
| `RET_logrank_group_voluntary` | Healthy vs Pain, retention on voluntary check-ins only | 41 vs 173 | chi2(1) = 0.08, p = 0.776, HR = 1.06, 95% CI 0.72 to 1.54 | Table 4 |
| `RET_cox_global` | Cox model of disengagement: group, age, sex | 107 obs / 212 | LR chi2(3) = 17.1, p < 0.001 | text |
| `RET_cox_group` | Pain vs Healthy, adjusted for age and sex | 212 | z = 2.74, p = 0.006, HR = 2.26, 95% CI 1.26 to 4.05 | text (Results, Pain-status paragraph); Discussion; Supplement S-Results 2 |
| `RET_cox_age` | Age, per year, adjusted | 212 | z = -2.95, p = 0.003, HR = 0.98, 95% CI 0.97 to 0.99 | text |
| `RET_cox_sex` | Sex (Male vs Female), adjusted | 212 | z = 0.45, p = 0.654, HR = 1.12, 95% CI 0.68 to 1.84 | text |

### Results > Compliance conditional on retention: Table 5

| stat_id | Description | n | Full statistics | Appears in |
|---|---|---|---|---|
| `CMP_atrisk_evening` | At-risk evening compliance, Healthy vs Pain | 41 vs 173 | W = 3794, p = 0.488, r = -0.07, 95% CI -0.26 to 0.13 | Table 5 row "Evening"; text ("both p > 0.48"); Discussion; Supplement S-Results 2 and S-Results 4 |
| `CMP_atrisk_momentary` | At-risk momentary compliance, Healthy vs Pain | 41 vs 173 | W = 3389, p = 0.658, r = 0.04, 95% CI -0.15 to 0.24 | Table 5 row "Momentary"; text ("both p > 0.48"); Discussion; Supplement S-Results 2 and S-Results 4 |
| `CMP_atrisk_anyprompt` | At-risk any-prompt compliance, Healthy vs Pain | 41 vs 173 | W = 3728.5, p = 0.611, r = -0.05, 95% CI -0.24 to 0.14 | Table 5 row "Any-prompt compliance"; text ("both p > 0.48"); Discussion; Supplement S-Results 2 and S-Results 4 |
| `CMP_atrisk_composite` | At-risk composite compliance, Healthy vs Pain | 41 vs 173 | W = 3635.5, p = 0.804, r = -0.03, 95% CI -0.22 to 0.17 | Table 5 row "Composite compliance"; text ("both p > 0.48"); Discussion; Supplement S-Results 2 and S-Results 4 |

### Results > Engagement was stable and compliance declined slowly

| stat_id | Description | n | Full statistics | Appears in |
|---|---|---|---|---|
| `TRJ_trunc8_composite` | Composite compliance, within-person slope, first 8 weeks only | 972 obs / 189 | beta = -0.47 pp/week, t(102.7) = -1.47, p = 0.145, 95% CI -1.11 to 0.17 | text |
| `TRJ_trunc10_composite` | Composite compliance, within-person slope, first 10 weeks only | 1,225 obs / 189 | beta = -0.30 pp/week, t(108.4) = -1.09, p = 0.278, 95% CI -0.84 to 0.24 | text |
| `TRJ_trunc12_composite` | Composite compliance, within-person slope, first 12 weeks only | 1,474 obs / 189 | beta = -0.58 pp/week, t(122.4) = -2.57, p = 0.011, 95% CI -1.02 to -0.13 | text |

### Discussion > Voluntary check-ins capture engagement that prompted compliance metrics miss

| stat_id | Description | n | Full statistics | Appears in |
|---|---|---|---|---|
| `VOL_signedrank_all` | Within-person mean pain intensity, momentary minus voluntary; negative = higher pain at voluntary check-ins | 166 | V = 5797, p = 0.112, HL = -0.083 points, 95% CI -0.179 to 0.016 (momentary minus voluntary), r = -0.14 | text |

### Response to reviewers > Reviewer 1, comment 2

| stat_id | Description | n | Full statistics | Appears in |
|---|---|---|---|---|
| `VOL_median_overall` | Median within-person mean pain intensity, voluntary vs momentary, all participants with both check-in types |  | voluntary 4.21 vs momentary 4.11 (medians of person means, n = 166) | response letter, R1 comment 2 |
| `VOL_median_pain` | Median within-person mean pain intensity, voluntary vs momentary, Pain group only |  | voluntary 4.89 vs momentary 4.84 (medians of person means, n = 134) | response letter, R1 comment 2 |
| `VOL_signedrank_min3` | Within-person mean pain, momentary minus voluntary, participants with at least 3 ratings of each type | 134 | V = 4112, p = 0.363, HL = -0.045 points, 95% CI -0.137 to 0.050, n = 134 | response letter, R1 comment 2 |
| `VOL_signedrank_healthy` | Within-person mean pain, momentary minus voluntary, Healthy group only | 32 | V = 234, p = 0.984, HL = 0.001 points, 95% CI -0.099 to 0.096, n = 32 | response letter, R1 comment 2 |
| `VOL_overlap_overall` | Overlap of the pain rating distributions, momentary vs voluntary, Overall |  | OVL = 0.86 (weighted kernel density on 0.1-point binned counts; exact value 0.8573) | response letter, R1 comment 2; main-text Discussion |
| `VOL_overlap_pain` | Overlap of the pain rating distributions, momentary vs voluntary, Pain |  | OVL = 0.93 (weighted kernel density on 0.1-point binned counts; exact value 0.9348) | response letter, R1 comment 2; main-text Discussion |

## Supplement

### Supplement > S-Results 3: Supplementary Table 5

| stat_id | Description | n | Full statistics | Appears in |
|---|---|---|---|---|
| `TRJ_A_evening` | Evening compliance, within-person weekly slope (at-risk window) | 1,938 obs / 189 | beta = -1.06 pp/week, t(122.6) = -5.38, p < 0.001, 95% CI -1.45 to -0.68 | S-Table 5 row "at-risk window", column "Evening compliance"; main text |
| `TRJ_A_momentary` | Momentary compliance, within-person weekly slope (at-risk window) | 1,938 obs / 189 | beta = -0.04 pp/week, t(122.5) = -0.23, p = 0.815, 95% CI -0.42 to 0.33 | S-Table 5 row "at-risk window", column "Momentary compliance"; main text |
| `TRJ_A_anyprompt` | Any-prompt compliance, within-person weekly slope (at-risk window) | 1,938 obs / 189 | beta = -0.71 pp/week, t(101.2) = -3.84, p < 0.001, 95% CI -1.08 to -0.35 | S-Table 5 row "at-risk window", column "Any-prompt compliance"; main text |
| `TRJ_A_composite` | Composite compliance, within-person weekly slope (at-risk window) | 1,938 obs / 189 | beta = -0.57 pp/week, t(129.7) = -3.49, p < 0.001, 95% CI -0.89 to -0.25 | S-Table 5 row "at-risk window", column "Composite compliance"; main text |
| `TRJ_A_conjunction` | Same-day conjunction, within-person weekly slope (at-risk window) | 1,938 obs / 189 | beta = -0.35 pp/week, t(149.6) = -1.95, p = 0.053, 95% CI -0.69 to 0.00 | repository only (not reported as a test; conjunction appears in S-Table 7 as means) |
| `TRJ_B_evening` | Evening compliance, within-person weekly slope (last check-in) | 2,071 obs / 193 | beta = -0.90 pp/week, t(146.8) = -4.18, p < 0.001, 95% CI -1.33 to -0.48 | S-Table 5 row "last check-in", column "Evening compliance"; main text |
| `TRJ_B_momentary` | Momentary compliance, within-person weekly slope (last check-in) | 2,071 obs / 193 | beta = 0.09 pp/week, t(140.0) = 0.45, p = 0.653, 95% CI -0.29 to 0.46 | S-Table 5 row "last check-in", column "Momentary compliance"; main text |
| `TRJ_B_anyprompt` | Any-prompt compliance, within-person weekly slope (last check-in) | 2,071 obs / 193 | beta = -0.52 pp/week, t(137.7) = -2.50, p = 0.013, 95% CI -0.93 to -0.11 | S-Table 5 row "last check-in", column "Any-prompt compliance"; main text |
| `TRJ_B_composite` | Composite compliance, within-person weekly slope (last check-in) | 2,071 obs / 193 | beta = -0.40 pp/week, t(152.2) = -2.32, p = 0.021, 95% CI -0.74 to -0.06 | S-Table 5 row "last check-in", column "Composite compliance"; main text |
| `TRJ_B_conjunction` | Same-day conjunction, within-person weekly slope (last check-in) | 2,071 obs / 193 | beta = -0.24 pp/week, t(161.4) = -1.34, p = 0.183, 95% CI -0.59 to 0.11 | repository only (not reported as a test; conjunction appears in S-Table 7 as means) |
| `TRJ_C_composite` | Composite compliance, within-person weekly slope (at-risk, denom 7) | 1,938 obs / 189 | beta = -0.85 pp/week, t(126.2) = -5.26, p < 0.001, 95% CI -1.16 to -0.53 | S-Table 5 row "at-risk, denom 7", column "Composite compliance"; main text |
| `TRJ_C_evening` | Evening compliance, within-person weekly slope (at-risk, denom 7) | 1,938 obs / 189 | beta = -1.34 pp/week, t(120.4) = -7.01, p < 0.001, 95% CI -1.72 to -0.97 | S-Table 5 row "at-risk, denom 7", column "Evening compliance"; main text |
| `TRJ_C_momentary` | Momentary compliance, within-person weekly slope (at-risk, denom 7) | 1,938 obs / 189 | beta = -0.26 pp/week, t(133.4) = -1.42, p = 0.159, 95% CI -0.62 to 0.10 | S-Table 5 row "at-risk, denom 7", column "Momentary compliance"; main text |
| `TRJ_C_anyprompt` | Any-prompt compliance, within-person weekly slope (at-risk, denom 7) | 1,938 obs / 189 | beta = -1.20 pp/week, t(103.2) = -6.55, p < 0.001, 95% CI -1.56 to -0.84 | S-Table 5 row "at-risk, denom 7", column "Any-prompt compliance"; main text |
| `TRJ_C_conjunction` | Same-day conjunction, within-person weekly slope (at-risk, denom 7) | 1,938 obs / 189 | beta = -0.43 pp/week, t(149.8) = -2.49, p = 0.014, 95% CI -0.77 to -0.09 | repository only (not reported as a test; conjunction appears in S-Table 7 as means) |
| `TRJ_D_evening` | Evening compliance, binomial GLMM of days/7 on week | 1,938 obs / 189 | z = -5.00, p < 0.001, OR = 0.938, 95% CI 0.915 to 0.962 | S-Table 5 row "Binomial GLMM", column "Evening compliance"; main text |
| `TRJ_D_momentary` | Momentary compliance, binomial GLMM of days/7 on week | 1,938 obs / 189 | z = -1.28, p = 0.202, OR = 0.979, 95% CI 0.947 to 1.011 | S-Table 5 row "Binomial GLMM", column "Momentary compliance"; main text |
| `TRJ_D_anyprompt` | Any-prompt compliance, binomial GLMM of days/7 on week | 1,938 obs / 189 | z = -2.19, p = 0.028, OR = 0.968, 95% CI 0.940 to 0.997 | S-Table 5 row "Binomial GLMM", column "Any-prompt compliance"; main text |
| `TRJ_D_conjunction` | Same-day conjunction, binomial GLMM of days/7 on week | 1,938 obs / 189 | z = -4.02, p < 0.001, OR = 0.929, 95% CI 0.896 to 0.963 | repository only (not reported as a test; conjunction appears in S-Table 7 as means) |
| `TRJ_D_composite` | Composite compliance, binomial GLMM of days/7 on week | 1,938 obs / 189 | z = -3.10, p = 0.002, OR = 0.970, 95% CI 0.951 to 0.989 | S-Table 5 row "Binomial GLMM", column "Composite compliance"; main text |
| `TRJ_E_evening` | Evening compliance, per-participant OLS slopes tested against zero | 165 | V = 3640, p < 0.001, HL = -1.15 pp/week, 95% CI -1.75 to -0.65 | S-Table 5 row "Per-participant OLS + Wilcoxon", column "Evening compliance"; main text |
| `TRJ_E_momentary` | Momentary compliance, per-participant OLS slopes tested against zero | 165 | V = 5590.5, p = 0.785, HL = -0.03 pp/week, 95% CI -0.46 to 0.35 | S-Table 5 row "Per-participant OLS + Wilcoxon", column "Momentary compliance"; main text |
| `TRJ_E_anyprompt` | Any-prompt compliance, per-participant OLS slopes tested against zero | 165 | V = 5127, p = 0.010, HL = -0.56 pp/week, 95% CI -1.02 to -0.14 | S-Table 5 row "Per-participant OLS + Wilcoxon", column "Any-prompt compliance"; main text |
| `TRJ_E_composite` | Composite compliance, per-participant OLS slopes tested against zero | 165 | V = 4950, p = 0.003, HL = -0.57 pp/week, 95% CI -0.99 to -0.19 | S-Table 5 row "Per-participant OLS + Wilcoxon", column "Composite compliance"; main text |
| `TRJ_E_conjunction` | Same-day conjunction, per-participant OLS slopes tested against zero | 165 | V = 3436.5, p = 0.002, HL = -0.47 pp/week, 95% CI -0.85 to -0.14 | repository only (not reported as a test; conjunction appears in S-Table 7 as means) |

### Supplement > S-Results 2 and 3: Supplementary Table 6

| stat_id | Description | n | Full statistics | Appears in |
|---|---|---|---|---|
| `TRJ_INT_evening_healthy` | Evening compliance, simple slope, Healthy | 1,938 obs / 189 | beta = -1.55 pp/week, t(112.1) = -3.96, p < 0.001, 95% CI -2.32 to -0.78 | S-Table 6 row "Evening compliance" |
| `TRJ_INT_evening_pain` | Evening compliance, simple slope, Pain | 1,938 obs / 189 | beta = -0.90 pp/week, t(121.6) = -3.97, p < 0.001, 95% CI -1.34 to -0.45 | S-Table 6 row "Evening compliance" |
| `TRJ_INT_evening_interaction` | Evening compliance, week x group interaction (Pain vs Healthy) | 1,938 obs / 189 | beta = 0.65 pp/week, t(114.4) = 1.45, p = 0.151, 95% CI -0.23 to 1.54 | S-Table 6 row "Evening compliance"; main text (Pain-status paragraph) |
| `TRJ_INT_momentary_healthy` | Momentary compliance, simple slope, Healthy | 1,938 obs / 189 | beta = -0.73 pp/week, t(114.6) = -1.95, p = 0.053, 95% CI -1.47 to 0.00 | S-Table 6 row "Momentary compliance" |
| `TRJ_INT_momentary_pain` | Momentary compliance, simple slope, Pain | 1,938 obs / 189 | beta = 0.19 pp/week, t(124.2) = 0.88, p = 0.383, 95% CI -0.23 to 0.61 | S-Table 6 row "Momentary compliance" |
| `TRJ_INT_momentary_interaction` | Momentary compliance, week x group interaction (Pain vs Healthy) | 1,938 obs / 189 | beta = 0.92 pp/week, t(117.0) = 2.13, p = 0.035, 95% CI 0.07 to 1.77 | S-Table 6 row "Momentary compliance"; main text (Pain-status paragraph) |
| `TRJ_INT_anyprompt_healthy` | Any-prompt compliance, simple slope, Healthy | 1,938 obs / 189 | beta = -1.41 pp/week, t(92.2) = -3.86, p < 0.001, 95% CI -2.13 to -0.69 | S-Table 6 row "Any-prompt compliance" |
| `TRJ_INT_anyprompt_pain` | Any-prompt compliance, simple slope, Pain | 1,938 obs / 189 | beta = -0.49 pp/week, t(100.5) = -2.32, p = 0.022, 95% CI -0.90 to -0.08 | S-Table 6 row "Any-prompt compliance" |
| `TRJ_INT_anyprompt_interaction` | Any-prompt compliance, week x group interaction (Pain vs Healthy) | 1,938 obs / 189 | beta = 0.92 pp/week, t(94.2) = 2.19, p = 0.031, 95% CI 0.10 to 1.75 | S-Table 6 row "Any-prompt compliance"; main text (Pain-status paragraph) |
| `TRJ_INT_composite_healthy` | Composite compliance, simple slope, Healthy | 1,938 obs / 189 | beta = -1.15 pp/week, t(119.5) = -3.59, p < 0.001, 95% CI -1.78 to -0.52 | S-Table 6 row "Composite compliance" |
| `TRJ_INT_composite_pain` | Composite compliance, simple slope, Pain | 1,938 obs / 189 | beta = -0.37 pp/week, t(129.8) = -2.00, p = 0.048, 95% CI -0.73 to -0.01 | S-Table 6 row "Composite compliance" |
| `TRJ_INT_composite_interaction` | Composite compliance, week x group interaction (Pain vs Healthy) | 1,938 obs / 189 | beta = 0.78 pp/week, t(122.0) = 2.11, p = 0.037, 95% CI 0.06 to 1.51 | S-Table 6 row "Composite compliance"; main text (Pain-status paragraph) |
| `TRJ_INT_conjunction_healthy` | Same-day conjunction, simple slope, Healthy | 1,938 obs / 189 | beta = -0.87 pp/week, t(139.2) = -2.47, p = 0.015, 95% CI -1.55 to -0.18 | repository only (not reported as a test; conjunction appears in S-Table 7 as means) |
| `TRJ_INT_conjunction_pain` | Same-day conjunction, simple slope, Pain | 1,938 obs / 189 | beta = -0.17 pp/week, t(150.6) = -0.82, p = 0.416, 95% CI -0.56 to 0.23 | repository only (not reported as a test; conjunction appears in S-Table 7 as means) |
| `TRJ_INT_conjunction_interaction` | Same-day conjunction, week x group interaction (Pain vs Healthy) | 1,938 obs / 189 | beta = 0.70 pp/week, t(141.9) = 1.73, p = 0.086, 95% CI -0.09 to 1.49 | repository only (not reported as a test; conjunction appears in S-Table 7 as means) |

### Supplement > S-Results 2: Group comparisons

| stat_id | Description | n | Full statistics | Appears in |
|---|---|---|---|---|
| `GRP_full_totalcheckins` | Total check-ins, full window, Healthy vs Pain | 41 vs 173 | W = 3985.5, p = 0.219, r = -0.12, 95% CI -0.31 to 0.07 | S-Table 4 row "Total check-ins" |
| `GRP_full_activedays` | Active days, full window, Healthy vs Pain | 41 vs 173 | W = 4234.5, p = 0.054, r = -0.19, 95% CI -0.37 to 0.00 | S-Table 4 row "Active days" |
| `GRP_full_coverage` | Temporal coverage, %, full window, Healthy vs Pain | 41 vs 173 | W = 4234.5, p = 0.054, r = -0.19, 95% CI -0.37 to 0.00 | S-Table 4 row "Temporal coverage, %" |
| `GRP_full_perday` | Check-ins per active day, full window, Healthy vs Pain | 41 vs 173 | W = 3080.5, p = 0.192, r = 0.13, 95% CI -0.06 to 0.32 | S-Table 4 row "Check-ins per active day" |
| `GRP_full_interval` | Inter-check-in interval, hours, full window, Healthy vs Pain | 40 vs 172 | W = 3804, p = 0.298, r = -0.11, 95% CI -0.30 to 0.09 | S-Table 4 row "Inter-check-in interval, hours" |
| `GRP_full_comp_evening` | Composition: % evening, full window, Healthy vs Pain | 41 vs 173 | W = 4184, p = 0.074, r = -0.18, 95% CI -0.36 to 0.02 | S-Table 4 row "Composition: % evening" |
| `GRP_full_comp_momentary` | Composition: % momentary, full window, Healthy vs Pain | 41 vs 173 | W = 3086, p = 0.195, r = 0.13, 95% CI -0.07 to 0.32 | S-Table 4 row "Composition: % momentary" |
| `GRP_full_comp_voluntary` | Composition: % voluntary, full window, Healthy vs Pain | 41 vs 173 | W = 3250.5, p = 0.407, r = 0.08, 95% CI -0.11 to 0.27 | S-Table 4 row "Composition: % voluntary" |
| `GRP_full_evening` | Evening compliance, %, full window, Healthy vs Pain | 41 vs 173 | W = 4405.5, p = 0.016, r = -0.24, 95% CI -0.42 to -0.05 | S-Table 4 row "Evening compliance, %"; main Discussion ("both p < 0.05") |
| `GRP_full_momentary` | Momentary compliance, %, full window, Healthy vs Pain | 41 vs 173 | W = 3646, p = 0.780, r = -0.03, 95% CI -0.22 to 0.17 | S-Table 4 row "Momentary compliance, %" |
| `GRP_full_anyprompt` | Any-prompt compliance, %, full window, Healthy vs Pain | 41 vs 173 | W = 4325.5, p = 0.029, r = -0.22, 95% CI -0.40 to -0.03 | S-Table 4 row "Any-prompt compliance, %"; main Discussion ("both p < 0.05") |
| `GRP_full_composite` | Composite compliance, %, full window, Healthy vs Pain | 41 vs 173 | W = 4165.5, p = 0.083, r = -0.17, 95% CI -0.36 to 0.02 | S-Table 4 row "Composite compliance, %" |
| `GRP_full_tiers` | Engagement tier (High/Moderate/Low), Healthy vs Pain | 41 vs 173 | Fisher's exact test (Monte Carlo, B = 10,000), p = 0.030, Cramer's V = 0.18, 95% CI 0.00 to 0.30 | S-Table 4 rows "Engagement tier"; text; S-Figure 3D legend |

### Supplement > S-Results 2: weekly group comparisons (Supplementary Figure 4)

| stat_id | Description | n | Full statistics | Appears in |
|---|---|---|---|---|
| `WK_checkins_w01` | Check-ins per week (per at-risk participant), week 1, Healthy vs Pain | 41 vs 173 | W = 3865, p = 0.371, r = -0.09, 95% CI -0.28 to 0.11 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_checkins_w02` | Check-ins per week (per at-risk participant), week 2, Healthy vs Pain | 40 vs 157 | W = 3503.5, p = 0.258, r = -0.12, 95% CI -0.31 to 0.08 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_checkins_w03` | Check-ins per week (per at-risk participant), week 3, Healthy vs Pain | 39 vs 146 | W = 3605, p = 0.011, r = -0.27, 95% CI -0.44 to -0.07 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_checkins_w04` | Check-ins per week (per at-risk participant), week 4, Healthy vs Pain | 38 vs 137 | W = 2879, p = 0.317, r = -0.11, 95% CI -0.30 to 0.10 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_checkins_w05` | Check-ins per week (per at-risk participant), week 5, Healthy vs Pain | 36 vs 132 | W = 2344, p = 0.903, r = 0.01, 95% CI -0.20 to 0.22 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_checkins_w06` | Check-ins per week (per at-risk participant), week 6, Healthy vs Pain | 36 vs 129 | W = 2194, p = 0.614, r = 0.06, 95% CI -0.16 to 0.26 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_checkins_w07` | Check-ins per week (per at-risk participant), week 7, Healthy vs Pain | 36 vs 125 | W = 2081, p = 0.494, r = 0.08, 95% CI -0.14 to 0.28 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_checkins_w08` | Check-ins per week (per at-risk participant), week 8, Healthy vs Pain | 36 vs 124 | W = 1892, p = 0.165, r = 0.15, 95% CI -0.06 to 0.35 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_checkins_w09` | Check-ins per week (per at-risk participant), week 9, Healthy vs Pain | 36 vs 119 | W = 1882, p = 0.271, r = 0.12, 95% CI -0.09 to 0.33 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_checkins_w10` | Check-ins per week (per at-risk participant), week 10, Healthy vs Pain | 35 vs 116 | W = 1809.5, p = 0.331, r = 0.11, 95% CI -0.11 to 0.32 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_checkins_w11` | Check-ins per week (per at-risk participant), week 11, Healthy vs Pain | 35 vs 112 | W = 1618.5, p = 0.120, r = 0.17, 95% CI -0.04 to 0.38 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_checkins_w12` | Check-ins per week (per at-risk participant), week 12, Healthy vs Pain | 33 vs 108 | W = 1477.5, p = 0.138, r = 0.17, 95% CI -0.05 to 0.38 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_checkins_w13` | Check-ins per week (per at-risk participant), week 13, Healthy vs Pain | 33 vs 100 | W = 1289, p = 0.060, r = 0.22, 95% CI -0.01 to 0.42 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_checkins_w14` | Check-ins per week (per at-risk participant), week 14, Healthy vs Pain | 33 vs 96 | W = 1221.5, p = 0.050, r = 0.23, 95% CI 0.00 to 0.43 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_checkins_w15` | Check-ins per week (per at-risk participant), week 15, Healthy vs Pain | 32 vs 93 | W = 1105, p = 0.030, r = 0.26, 95% CI 0.03 to 0.46 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_checkins_w16` | Check-ins per week (per at-risk participant), week 16, Healthy vs Pain | 30 vs 84 | W = 830, p = 0.006, r = 0.34, 95% CI 0.11 to 0.54 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_checkins_w17` | Check-ins per week (per at-risk participant), week 17, Healthy vs Pain | 27 vs 76 | W = 700, p = 0.014, r = 0.32, 95% CI 0.07 to 0.53 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_evening_w01` | Weekly evening compliance, week 1, Healthy vs Pain | 41 vs 173 | W = 3844.5, p = 0.398, r = -0.08, 95% CI -0.27 to 0.11 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_evening_w02` | Weekly evening compliance, week 2, Healthy vs Pain | 40 vs 157 | W = 3497, p = 0.262, r = -0.11, 95% CI -0.31 to 0.09 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_evening_w03` | Weekly evening compliance, week 3, Healthy vs Pain | 39 vs 146 | W = 3414.5, p = 0.054, r = -0.20, 95% CI -0.39 to 0.00 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_evening_w04` | Weekly evening compliance, week 4, Healthy vs Pain | 38 vs 137 | W = 3068, p = 0.089, r = -0.18, 95% CI -0.37 to 0.03 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_evening_w05` | Weekly evening compliance, week 5, Healthy vs Pain | 36 vs 132 | W = 2719.5, p = 0.180, r = -0.14, 95% CI -0.34 to 0.07 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_evening_w06` | Weekly evening compliance, week 6, Healthy vs Pain | 36 vs 129 | W = 2649, p = 0.193, r = -0.14, 95% CI -0.34 to 0.07 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_evening_w07` | Weekly evening compliance, week 7, Healthy vs Pain | 36 vs 125 | W = 2390, p = 0.567, r = -0.06, 95% CI -0.27 to 0.15 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_evening_w08` | Weekly evening compliance, week 8, Healthy vs Pain | 36 vs 124 | W = 2325, p = 0.703, r = -0.04, 95% CI -0.25 to 0.17 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_evening_w09` | Weekly evening compliance, week 9, Healthy vs Pain | 36 vs 119 | W = 2296, p = 0.510, r = -0.07, 95% CI -0.28 to 0.14 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_evening_w10` | Weekly evening compliance, week 10, Healthy vs Pain | 35 vs 116 | W = 2122, p = 0.684, r = -0.05, 95% CI -0.26 to 0.17 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_evening_w11` | Weekly evening compliance, week 11, Healthy vs Pain | 35 vs 112 | W = 2042.5, p = 0.707, r = -0.04, 95% CI -0.26 to 0.18 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_evening_w12` | Weekly evening compliance, week 12, Healthy vs Pain | 33 vs 108 | W = 1950.5, p = 0.409, r = -0.09, 95% CI -0.31 to 0.13 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_evening_w13` | Weekly evening compliance, week 13, Healthy vs Pain | 33 vs 100 | W = 1546, p = 0.585, r = 0.06, 95% CI -0.16 to 0.28 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_evening_w14` | Weekly evening compliance, week 14, Healthy vs Pain | 33 vs 96 | W = 1596.5, p = 0.948, r = -0.01, 95% CI -0.23 to 0.22 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_evening_w15` | Weekly evening compliance, week 15, Healthy vs Pain | 32 vs 93 | W = 1498.5, p = 0.954, r = -0.01, 95% CI -0.24 to 0.22 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_evening_w16` | Weekly evening compliance, week 16, Healthy vs Pain | 30 vs 84 | W = 1170.5, p = 0.561, r = 0.07, 95% CI -0.17 to 0.30 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_evening_w17` | Weekly evening compliance, week 17, Healthy vs Pain | 27 vs 76 | W = 1024, p = 0.991, r = 0.00, 95% CI -0.25 to 0.25 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_momentary_w01` | Weekly momentary compliance, week 1, Healthy vs Pain | 40 vs 80 | W = 1384, p = 0.215, r = 0.14, 95% CI -0.08 to 0.34 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_momentary_w02` | Weekly momentary compliance, week 2, Healthy vs Pain | 39 vs 75 | W = 1304, p = 0.335, r = 0.11, 95% CI -0.12 to 0.32 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_momentary_w03` | Weekly momentary compliance, week 3, Healthy vs Pain | 38 vs 82 | W = 1579.5, p = 0.904, r = -0.01, 95% CI -0.23 to 0.21 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_momentary_w04` | Weekly momentary compliance, week 4, Healthy vs Pain | 38 vs 101 | W = 1907, p = 0.955, r = 0.01, 95% CI -0.21 to 0.22 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_momentary_w05` | Weekly momentary compliance, week 5, Healthy vs Pain | 36 vs 132 | W = 2435, p = 0.816, r = -0.02, 95% CI -0.23 to 0.19 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_momentary_w06` | Weekly momentary compliance, week 6, Healthy vs Pain | 36 vs 129 | W = 2166.5, p = 0.534, r = 0.07, 95% CI -0.15 to 0.27 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_momentary_w07` | Weekly momentary compliance, week 7, Healthy vs Pain | 36 vs 125 | W = 1980.5, p = 0.268, r = 0.12, 95% CI -0.09 to 0.32 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_momentary_w08` | Weekly momentary compliance, week 8, Healthy vs Pain | 36 vs 124 | W = 1725, p = 0.035, r = 0.23, 95% CI 0.02 to 0.42 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_momentary_w09` | Weekly momentary compliance, week 9, Healthy vs Pain | 36 vs 119 | W = 1602.5, p = 0.020, r = 0.25, 95% CI 0.04 to 0.44 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_momentary_w10` | Weekly momentary compliance, week 10, Healthy vs Pain | 35 vs 116 | W = 1652.5, p = 0.090, r = 0.19, 95% CI -0.03 to 0.39 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_momentary_w11` | Weekly momentary compliance, week 11, Healthy vs Pain | 35 vs 112 | W = 1500.5, p = 0.034, r = 0.23, 95% CI 0.02 to 0.43 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_momentary_w12` | Weekly momentary compliance, week 12, Healthy vs Pain | 33 vs 108 | W = 1292, p = 0.015, r = 0.27, 95% CI 0.06 to 0.47 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_momentary_w13` | Weekly momentary compliance, week 13, Healthy vs Pain | 33 vs 100 | W = 1300, p = 0.064, r = 0.21, 95% CI -0.01 to 0.42 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_momentary_w14` | Weekly momentary compliance, week 14, Healthy vs Pain | 33 vs 96 | W = 1116.5, p = 0.010, r = 0.30, 95% CI 0.07 to 0.49 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_momentary_w15` | Weekly momentary compliance, week 15, Healthy vs Pain | 32 vs 93 | W = 974, p = 0.003, r = 0.35, 95% CI 0.13 to 0.53 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_momentary_w16` | Weekly momentary compliance, week 16, Healthy vs Pain | 30 vs 84 | W = 677.5, p < 0.001, r = 0.46, 95% CI 0.25 to 0.63 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |
| `WK_momentary_w17` | Weekly momentary compliance, week 17, Healthy vs Pain | 27 vs 76 | W = 536, p < 0.001, r = 0.48, 95% CI 0.26 to 0.65 | repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend |

### Supplement > S-Results 1: Prediction of disengagement

| stat_id | Description | n | Full statistics | Appears in |
|---|---|---|---|---|
| `ML_wilcox_w1days` | Week-1 active days, retained vs disengaged | 105 vs 87 | W = 6121, p < 0.001, r = -0.34, 95% CI -0.48 to -0.19 | S-Figure 2D legend; text |
| `ML_wilcox_pcs` | Pain catastrophizing, retained vs disengaged | 105 vs 87 | W = 3549, p = 0.008, r = 0.22, 95% CI 0.06 to 0.37 | S-Figure 2C legend; text |
| `ML_wilcox_age` | Age, retained vs disengaged | 105 vs 87 | W = 5616.5, p = 0.006, r = -0.23, 95% CI -0.38 to -0.07 | S-Figure 2C legend; text |
| `ML_wilcox_painint` | Pain intensity, retained vs disengaged | 105 vs 87 | W = 3715.5, p = 0.025, r = 0.19, 95% CI 0.02 to 0.34 | S-Figure 2C legend; text |
| `ML_wilcox_w1checkins` | Week-1 check-in count, retained vs disengaged | 105 vs 87 | W = 5635, p = 0.005, r = -0.23, 95% CI -0.38 to -0.07 | text |

### Supplement > S-Results 5: Response duration (Supplementary Figure 5)

| stat_id | Description | n | Full statistics | Appears in |
|---|---|---|---|---|
| `DUR_slope_overall` | Evening check-in duration, within-person trend, all weeks | 10,972 obs / 208 | -2.53%/week, t(137.2) = -14.08, p < 0.001, 95% CI -2.88 to -2.18 | text |
| `DUR_slope_w1_8` | Evening check-in duration, within-person trend, weeks 1-8 | 6,032 obs / 208 | -4.31%/week, t(148.4) = -11.57, p < 0.001, 95% CI -5.03 to -3.59 | text |
| `DUR_slope_w9_17` | Evening check-in duration, within-person trend, weeks 9-17 | 4,940 obs / 151 | -1.53%/week, t(110.8) = -4.04, p < 0.001, 95% CI -2.27 to -0.78 | text |
| `DUR_quadratic` | Evening duration, quadratic term in week (positive = decelerating) | 10,972 obs / 208 | beta = 0.0018 log-s/week^2, t(9948.0) = 9.11, p < 0.001, 95% CI 0.0014 to 0.0022 | text |
| `DUR_mundlak_within` | Evening duration, within-person component (Mundlak decomposition) | 10,972 obs / 208 | -2.53%/week, t(135.7) = -13.98, p < 0.001, 95% CI -2.88 to -2.17 | text |
| `DUR_mundlak_between` | Evening duration, between-person component (Mundlak decomposition) | 10,972 obs / 208 | -0.13%/week, t(217.7) = -0.12, p = 0.905, 95% CI -2.28 to +2.07 | text |
| `DUR_pain_vs_zero` | Evening duration, pain above zero vs pain of zero (mixed model, not a two-sample test: check-ins are nested within participants) | 10,972 obs / 208 | +50.21%, t(10148.4) = 18.25, p < 0.001, 95% CI +43.79 to +56.92 | text |
| `DUR_slope_adjusted` | Evening duration, weekly trend adjusted for the pain-above-zero branch | 10,972 obs / 208 | -2.40%/week, t(137.5) = -13.30, p < 0.001, 95% CI -2.75 to -2.04 | text |
| `DUR_aic` | Logarithmic vs linear fit in week, AIC comparison |  | AIC linear 12784.4 vs log(week) 12642.8; log fits better by 141.7 | text |


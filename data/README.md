# Data

The analysis code is at **https://github.com/petzschnerlab/soma-ema-feasibility**;
the `../R/` paths below are relative to that repository.

Eight CSV files, and everything the analysis scripts read, apart from the
restricted baseline file described below. Every figure and table in the manuscript and its Supplementary
Information is generated from these by the scripts in `../R/`; nothing else is
needed. Run `../run_all_analysis.sh` to regenerate all of them.

This file is the codebook: every column of every file, with units, plus
provenance and what is deliberately withheld. It is the only data reference;
there is no separate codebook to keep in step with it.

| File | Rows | Unit of observation |
|------|------|---------------------|
| `p1_participants.csv` | 214 | one participant |
| `p1_responses.csv` | 26,898 | one EMA check-in |
| `p1_paradata.csv` | 26,898 | one EMA check-in |
| `p1_consort.csv` | 15 | one box in the participant-flow diagram |
| ~~`p1_baseline.csv`~~ | 214 | **not here** — age, sex, education and the T0 questionnaire scores are in the restricted Zenodo record, access on request |
| `p1_table1_counts.csv` | 24 | one category of one Table 1 variable |
| `p1_pain_by_type.csv` | 212 | one participant's mean and median pain, by check-in type |
| `p1_pain_bins.csv` | 303 | count of ratings in one 0.1-point bin |
| `p1_momentary_availability.csv` | 3,638 | whether the momentary prompt ran, per participant-week |

`participant_id` is an arbitrary integer, 1–214, and is the join key throughout.
It carries no meaning and maps to no study, app or device identifier.

---

## Two conventions to know before you start

### Check-in type labels

The data files use the app's internal names; the paper uses descriptive ones.
They map one-to-one:

| In the data (`subtype`) | In the paper | Meaning |
|---|---|---|
| `evening` | evening | Scheduled daily evening assessment, prompted in a 6–11 PM window |
| `random` | **momentary** | Scheduled momentary assessment, prompted at random times |
| `quick` | **voluntary** | Self-initiated check-in, not prompted |

### Calendar dates are shifted; study days are real

**Every calendar date in this release is fictitious.** Each participant's dates
are moved by a random offset, drawn once per participant in whole weeks, and the
offsets are not published.

What is preserved exactly, so no analysis is affected:

- `study_day` — enrollment and check-ins move together
- time of day, to the second
- day of week
- every interval, gap, duration and ordering within a participant

What is not recoverable in general: the real calendar, and any comparison of
dates *between* participants. Two people with adjacent enrollment dates here
were not enrolled at the same time. For 96 participants one real date can still
be derived; see **Residual linkage risk** under Privacy.

This is deliberate. Exact age, sex at birth and exact enrollment date together
singled out 97.2% of participants (208 of 214), and because this file and
`p1_baseline.csv` share `participant_id`, one matched row would have exposed
that person's PHQ-8, GAD-7 and pain catastrophizing scores. US Safe Harbor also
treats any person-linked date finer than the year as an identifier.

The residual risk that remains is set out under **Privacy** below.

### Timestamps are local, not UTC

**`created_at` is local time at the study site (America/New_York).** It is written
without a timezone suffix, and should not be read as UTC.

Earlier versions of these files carried a trailing `Z` on this column. That was
wrong: the value was always the local clock, and the suffix has been removed so
the files no longer contradict themselves. For one response, traced through the
source: the raw export recorded `2023-06-22 00:08:33` while that response's
screen-interaction events — which *are* UTC — ran from `04:06:11Z` to
`04:08:24Z`. 04:08 UTC is 00:08 local. Evening check-ins, prompted 6–11 PM local,
accordingly appear at hours 18–22 in this column.

This matters for day boundaries and time-of-day analyses. It does not affect
anything already published here: `study_day` is derived from the local date and
is correct as it stands, and `duration_s` was computed in true UTC before these
timestamps were written out, so no duration depends on reading this column.

---

## p1_paradata.csv

How long each check-in took. Derived from the app's screen-interaction logs, not
from the response export: the response export carries only a single submission
timestamp (`createdAt == updatedAt` in every record), so duration is not
recoverable from it. Each raw record carries a `timeline` array of interaction
events with their own timestamps; the extraction is performed inside the
internal analysis pipeline and is not part of the public repository.

Coverage is complete: all 26,898 in-window check-ins from all 214 participants.
Every row corresponds to a check-in that also appears in `p1_responses.csv`, on
`participant_id` + `created_at` + `subtype`.

| Column | Unit | Description |
|---|---|---|
| `participant_id` | integer 1–214 | Joins to every other file |
| `created_at` | ISO 8601, local site time (no suffix) | Submission timestamp; joins to `p1_responses.csv` |
| `subtype` | factor | `evening`, `random` (= momentary) or `quick` (= voluntary) |
| `duration_s` | seconds | First screen load → submission. **Time taken to complete the check-in.** Range −86,317 to 164,305; median 62.1 |
| `span_s` | seconds | First recorded event → last recorded event. Range 2.6 to 164,303; median 58.1 |
| `n_events` | count | Interaction events recorded (taps, entries, screen loads). Range 6–146; median 29 |
| `n_screens` | count | Screen loads recorded. Range 3–25; median 10 |
| `median_dwell_s` | seconds | Median interval between consecutive screen loads. Range 1.0–489.7; median 3.9 |
| `min_dwell_s` | seconds | Shortest interval between consecutive screen loads. Range 0.1–20.0; median 1.8 |
| `pain_reported` | 0 / 1 / NA | 1 = the conditional pain follow-up items were displayed (rating above zero), 0 = skipped (rating of zero), NA = item not answered. **Records only that the items appeared, never the rating.** 22,273 / 3,425 / 1,200 |

### `duration_s` versus `span_s`

They answer different questions and are computed from different clocks.

- **`duration_s`** measures the whole act of responding: from the moment the
  first screen loaded to the moment the response was submitted. It is the
  quantity the duration analysis uses. It differences the *submission* timestamp
  against the *timeline* timestamps, which are written by two different clocks,
  so a device whose clock is wrong can yield a nonsensical value — including a
  negative one.

- **`span_s`** measures only the stretch of recorded activity: last event minus
  first event. Both come from the timeline's own clock, so `span_s` is never
  negative. It omits the gap between the last interaction and the submission
  write, which is why it is usually the smaller of the two (median difference
  2.8 s).

`duration_s` exceeds `span_s` in 26,620 of 26,898 rows. In the remaining 278 the
submission stamp precedes the final recorded event, again a clock-offset effect.
Use `duration_s` for how long a check-in took; use `span_s` as a clock-independent
cross-check.

### Exclusions are applied by the code, not baked into this file

**This file is unfiltered, on purpose.** Across all check-in types it contains:

- **3 rows with a negative `duration_s`** — device clock error
- **0 rows with `duration_s` exactly zero**
- **107 rows with `duration_s` > 3600** — the application was left open

The duration analysis uses **evening check-ins only**, where the corresponding
counts are **1 negative and 57 over one hour**. Quote the evening figures when
describing that analysis; the all-type figures overstate what was dropped from
it. `../R/19_checkin_duration.R` prints and records both sets.

No duration is exactly zero, so "negative" is the accurate description of the
first exclusion; the filter is written as `duration_s > 0` and the zero case is
reported separately in case future data contains one.

`../R/19_checkin_duration.R` removes exactly those rows before analysis, via the
`MAX_PLAUSIBLE_S` threshold declared at the top of the script. Keeping the raw values here means the
published numbers can be checked against the unfiltered data, and that the
filtering rule is visible as code rather than as an undocumented edit to a
spreadsheet. Anyone applying a different rule can do so from the same starting
point.

---

## p1_pain_by_type.csv

Each participant's **mean and median** pain intensity for momentary and for
voluntary check-ins, with the number of ratings behind each. This is the one
place in the release where a symptom measure is summarized per person, and it
appears only as a summary: four numbers per participant rather than the 15,687
dated momentary and voluntary ratings behind them.

It exists so that the voluntary-versus-momentary comparison reported in the
Discussion can be reproduced. That test operates on person-level means, so the
individual ratings are not needed for it and are not published.

| Column | Unit | Description |
|---|---|---|
| `participant_id` | integer 1–214 | Joins to every other file |
| `n_momentary` | count | Momentary check-ins with a pain rating |
| `n_voluntary` | count | Voluntary check-ins with a pain rating |
| `mean_pain_momentary` | 0–10 | Mean pain across that participant's momentary check-ins |
| `mean_pain_voluntary` | 0–10 | Mean pain across that participant's voluntary check-ins |
| `median_pain_momentary` | 0–10 | Median of the same ratings |
| `median_pain_voluntary` | 0–10 | Median of the same ratings |

**212 rows**: every participant who gave at least one momentary or voluntary
rating. **166 have both**, and those are the paired sample the test uses; the
other 46 contributed only one type and appear with a missing value, so the
selection is visible rather than hidden. Evening check-ins are not included:
the comparison is between prompted-momentary and self-initiated check-ins.

The means are stored **unrounded**. Rounding them to three decimals creates
ties that move the signed-rank statistic from V = 5797 to V = 5795.5, so a
rounded file would not reproduce the published test.

---

## p1_pain_bins.csv

Counts of individual pain ratings per 0.1-point bin, split by check-in type and
pain group. **No participant identifiers and no timestamps** — a row says only
how many ratings in the whole study fell in one bin.

| Column | Unit | Description |
|---|---|---|
| `checkin_type` | factor | `Momentary` or `Voluntary` |
| `pain_group_broad` | factor | `Healthy` or `Pain` |
| `bin_mid` | 0–10 | Midpoint of a 0.1-point bin; 0.05 covers [0.0, 0.1) |
| `n_ratings` | count | Ratings falling in that bin |

303 rows covering 15,687 ratings. Evening ratings are not included: no reported
result needs their distribution.

This file exists so the overlapping coefficient quoted in the Discussion can be
reproduced. `../R/20_stats_manifest.R` computes that coefficient **from these
counts**, not from the individual ratings, so the published value and a
reader's recomputation are the same number by construction:

- a weighted kernel density per check-in type, weights being the bin counts
- bandwidth by Silverman's rule from the weighted moments, so it depends only
  on the counts
- both densities on one shared 1024-point grid over the pooled range
- OVL is the area under the pointwise minimum

Giving **OVL = 0.86 overall and 0.93 in the Pain group.**

---

## p1_responses.csv

One row per check-in: that it happened, when, and of which type. **No symptom
ratings.**

| Column | Unit | Description |
|---|---|---|
| `participant_id` | integer 1–214 | Joins to every other file |
| `created_at` | ISO 8601, local site time (no suffix) | Submission timestamp |
| `study_day` | integer 1–122 | Days since enrollment, inclusive of day 1 |
| `subtype` | factor | `evening`, `random` (= momentary) or `quick` (= voluntary) |

Nine exact duplicate rows — identical participant, timestamp and subtype — were
removed from the source.

### What each check-in type is

- **`evening`** — scheduled daily evening assessment, one prompt per day in a
  6–11 PM local window. 152 person-days across 44 participants carry more than
  one submission, median 2.8 h apart: the prompt schedule is one a day, but
  submissions are not capped.
- **`random`** (momentary in the paper) — scheduled momentary assessment. **Up
  to 3 prompts/day before 2024-02-08 and 1/day after, and not fielded at all
  before 2023-07-24.** This is why the momentary denominator is
  rollout-aware and why momentary compliance in weeks 1–4 rests on fewer
  participants than the other metrics.
- **`quick`** (voluntary in the paper) — self-initiated, never prompted,
  unlimited.

---

## p1_participants.csv

| Column | Unit | Description |
|---|---|---|
| `participant_id` | integer 1–214 | Joins to every other file |
| `pain_group` | factor | `Healthy` (41), `Acute` (19), `Chronic` (154) |
| `pain_group_broad` | factor | `Healthy` (41) or `Pain` (173); Acute and Chronic combine into Pain |
| `enroll_date` | date (YYYY-MM-DD) | App enrollment; **day 1 of this participant's 122-day window**. Shifted — see above. Real enrollment ran 2023-06-20 to 2025-11-13 |
| `momentary_start_day` | study day 1–122 | First day the momentary prompt was available to this participant; 1 for anyone enrolled after the rollout |
| `prompt_schedule_change_day` | study day, or NA | Day the prompt schedule changed from 3/day to 1/day, when that falls inside the window (11 participants) |
| `n_checkins` | count | Check-ins during the 122-day window |
| `study_days` | days | Observation window; 122 for every participant |

---

## p1_momentary_availability.csv

Whether the momentary prompt was actually being delivered, per participant and
study week.

| Column | Unit | Description |
|---|---|---|
| `participant_id` | integer 1–214 | Joins to every other file |
| `study_week` | integer 1–17 | Study week |
| `mom_available` | TRUE / FALSE | Was the momentary prompt running that week |

3,638 rows; available in 2,944 of them. Availability is a property of the
**platform on the real calendar** — the prompt went live partway through
recruitment, and 26 further calendar weeks were effectively dark. Because
calendar dates here are shifted per participant, that calendar cannot be
rebuilt from the release, so availability is published directly.

`../R/13_weekly_trends.R` uses it to exclude person-weeks where momentary
compliance was not measurable; without it the momentary denominator is wrong
and blackouts read as falling compliance. It drops 536 of 2,474 person-weeks.

---

## p1_baseline.csv

T0 demographics, clinical scores and questionnaire totals, one row per
participant. Individual questionnaire items are not included; these are totals.

| Column | Unit | Description |
|---|---|---|
| `participant_id` | integer 1–214 | Joins to every other file |
| `pain_group` | factor | `Healthy` (41), `Acute` (19), `Chronic` (154) |
| `pain_group_broad` | factor | `Healthy` (41) or `Pain` (173); the grouping used in almost every comparison |
| `age` | years | 18–83. Missing for 1 participant |
| `sex` | factor | Sex at birth: `Female` / `Male`. Missing for 1 participant |
| `education` | factor | `≤ High School` / `Associate/Bachelor` / `Graduate+` |
| `pain_intensity` | 0–10 | Pain intensity at T0 |
| `pain_interference` | 0–10 | Interference with daily activities at T0 |
| `pain_distress` | 0–10 | Pain-related distress at T0 |
| `phq8` | 0–24 | Patient Health Questionnaire-8 (depression) |
| `gad7` | 0–21 | Generalized Anxiety Disorder-7 (anxiety) |
| `pcs` | 0–52 | Pain Catastrophizing Scale total |

These are single measurements taken at enrollment, not longitudinal symptom
reports. They are what the Cox retention model, the prediction models and the
continuous rows of Table 1 require.

`pain_group` and `pain_group_broad` also appear in `p1_participants.csv`.
`../R/02_demographics.R` asserts that the two files agree and stops if they do
not, so the duplication cannot drift unnoticed.

### Columns not published at participant level

Seven further T0 variables — **gender, race, ethnicity, marital status,
household income**, and the two **pain-duration** items — feed Table 1 and nothing else:
no model, figure or other table uses them. Together with age and sex they made
92.5% of participants uniquely identifiable on attributes that are ordinarily
knowable about a person, which would have exposed each individual's depression,
anxiety and catastrophizing scores. They are therefore released as counts only,
in `p1_table1_counts.csv`.

Nothing is lost: every count, percentage and p-value in Table 1 remains exactly
reproducible, because the tests on those variables take the contingency table,
which the counts reconstruct precisely. Verified byte-for-byte against the
full-data output.

---

## p1_table1_counts.csv

Categorical counts for the seven Table 1 variables above.

| Column | Unit | Description |
|---|---|---|
| `variable` | text | Source variable: `gender`, `race`, `ethnicity`, `marital_status`, `income`, `regular_pain_duration`, `irregular_pain_duration` |
| `level` | text | Category within that variable |
| `healthy` | count | Participants in that category, Healthy group (n = 41) |
| `pain` | count | Participants in that category, Pain group (n = 173) |
| `n_missing` | count | Participants with no value for the variable; 0 for all seven |

**Row order is significant.** Rows are stored in the order R's `table()`
produced them, and `../R/02_demographics.R` rebuilds the contingency table in
that stored order. Re-sorting the file would change the sampling order of the
Monte Carlo test below and therefore its p-value.

### Statistical test and seed

Table 1 uses:

- **Fisher's exact test with Monte Carlo simulation** for every categorical
  variable: `fisher.test(tab, simulate.p.value = TRUE, B = 10000)`, preceded by
  **`set.seed(42)`** before each call. The seed is fixed so these p-values are
  exactly reproducible; without it, simulated p-values vary between runs.
- **Wilcoxon rank-sum** for every continuous variable.

---

## p1_consort.csv

Counts behind the participant-flow diagram (Figure 1).

| Column | Unit | Description |
|---|---|---|
| `stage` | text | Box label |
| `n` | count | Participants at that box |
| `breakdown` | text | Group composition, where reported; `NA` otherwise |
| `kind` | factor | `stage`, `exclusion` or `note` — see below |

`kind` distinguishes the three box types, and the distinction matters:

- `stage` — a box in the main vertical flow
- `exclusion` — an attrition arm branching off it
- `note` — an annotation, **not** a subtraction. The 27 participants who
  formally withdrew during the 122-day protocol are *retained* in the
  214-person analytic sample, so removing them from 214 would be an error.

`../R/01_consort.R` checks that the counts balance — each stage equals the one
above it minus the exclusions in between — and stops with an error if they do
not. Screening to consent is exempt from the check: 2,514 of the 2,943 screened
did not consent, and the published figure does not break that arm out.

The 27 formal withdrawals come from study administration records and are not
derivable from the analysis data.

---

## Privacy

This is the **open** half of a two-part release.

- **`data/public/`** — these eight files. No age, sex, education or
  questionnaire score; health information is limited to pain group and
  person-level summary pain ratings.
- **`data/restricted/`** — `p1_baseline.csv` alone: age, sex at birth,
  education and the T0 questionnaire totals (pain intensity, interference,
  distress, PHQ-8, GAD-7, PCS). Separate Zenodo record, access on request.

### What the open files contain

- **No identifiers.** `participant_id` is an arbitrary integer mapping to no
  study, app or device identifier.
- **No calendar.** Every date is shifted by a random per-participant offset;
  the offsets are not published. See "Calendar dates are shifted" above.
- **No symptom rating attributable to a person and a moment.** `pain_reported`
  is a binary branching flag, `p1_pain_by_type.csv` holds two per-person means and two
  medians,
  `p1_pain_bins.csv` holds counts with no ids and no dates.
- **No free text**, and no mood, emotion, activity or body-location value at
  any level.

### Residual linkage risk, stated honestly

Three fields tie a participant to the real calendar, because the momentary
denominator cannot be reproduced otherwise: `momentary_start_day` and
`prompt_schedule_change_day` in `p1_participants.csv`, and the week-by-week
pattern in `p1_momentary_availability.csv`. Together they place each
participant against platform events whose real dates are public.

Measured on these files, as the share of the 214 participants who are unique
on a given combination:

| Combination | Unique |
|---|---|
| **Open files alone** — both calendar anchors + availability pattern | **30 / 214 (14.0%)** |
| **Restricted file alone** — age + sex + education + pain group | **141 / 214 (65.9%)** |
| **Both linked** — age + sex + anchors + availability pattern | **200 / 214 (93.5%)** |
| Both linked, adding education | 208 / 214 (97.2%) |

**That 93.5% is why age, sex and the questionnaire scores are restricted.**
Neither half on its own approaches it, and it is the combination that would
attach a depression or anxiety score to an identifiable person. Anyone granted
the restricted file can perform that linkage, which is what the access
condition is for.

Note that behavioral detail is identifying too: `n_checkins` alone with the
calendar anchors reaches 79.4%. It is not usually something an outsider knows
about a specific person, which is why it stays open, but it is not anonymous.

### What is deliberately withheld

**Per-check-in symptom ratings are not released in any form.** The 15,687
timestamped momentary and voluntary ratings behind `p1_pain_by_type.csv` and
`p1_pain_bins.csv` stay internal, and no rating can be traced to a participant
or a moment. Across the 26,898 published check-ins, 25,698
carry a pain rating, 11,154 of them in evening check-ins and 14,544 in
momentary and voluntary ones. The 15,687 here are those 14,544 plus 1,143
momentary and voluntary check-ins recorded before 2025-05-20, when a skipped
rating meant that no pain was reported; those are coded as zero. A further 57,
recorded after that date, are genuinely missing and are excluded.

The data cutoff date is also not published. It is one real date shared by
every participant, so including it would let anyone recover each offset by
subtraction and undo the date shift entirely.

Gender, race, ethnicity, marital status, household income and the two
pain-duration items are released only as counts, in `p1_table1_counts.csv`;
see "Columns not published at participant level".

**Every statistic in the manuscript and supplement is reproducible** from the
two halves together. 140 of the 158 rows in `results/stats_manifest.csv` need
only these open files; the 18 marked `requires_restricted` need the other half.
The one figure that is not reproducible, `respfig_checkin_type`, belongs to the
response to reviewers rather than the manuscript.


---

## License and citation

- **Code** (`R/`, `python/`, `run_all_analysis.sh`): MIT. See `LICENSE`.
- **Data** (these files): **CC BY-NC 4.0**, matching the non-commercial
  research condition in the manuscript's Data Availability statement.
  https://creativecommons.org/licenses/by-nc/4.0/

### The two records

| Record | Contents | DOI |
|---|---|---|
| Open | these eight files | **10.5281/zenodo.25438102** |
| Restricted | `p1_baseline.csv`, access on request | `10.5281/zenodo.25439207` |

Access is granted for non-commercial research to requesters who state their
name, institution and intended use, and who agree not to attempt to
re-identify participants, not to share the data further, not to publish
individual-level data, and to cite the dataset.

### How to cite

Cite both records when you use both. In the manuscript these are references
[46] (open) and [47] (restricted).

```
Gunsilius, C. Z., Pei, P., Carayannopoulos, A., & Petzschner, F. H. (2026).
Data for: Daily digital symptom monitoring can be sustained over months but requires attention to early retention
[Data set]. Zenodo. https://doi.org/10.5281/zenodo.25438102

Gunsilius, C. Z., Pei, P., Carayannopoulos, A., & Petzschner, F. H. (2026).
Restricted baseline data for: Daily digital symptom monitoring can be sustained over months but requires attention to early retention
[Data set]. Zenodo. https://doi.org/10.5281/zenodo.25439207
```

These are references [46] and [47] in the manuscript. Use whatever form of the
author names the Zenodo records themselves carry.

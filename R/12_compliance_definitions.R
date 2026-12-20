#!/usr/bin/env Rscript
# ============================================================================
# 12_compliance_definitions.R — all five compliance definitions side by side
# ============================================================================
# Reviewer 2 asked us to "specify the numerator and denominator for each
# metric", having noticed that the metric labelled "strict compliance" was
# described in the Results as a same-day conjunction but defined in the Methods
# as the unweighted mean of two rates. The two are different quantities.
#
# This script computes all five definitions on one denominator so the reader
# can see exactly how they relate, including the same-day conjunction the
# reviewer described, which the submitted manuscript never reported:
#
#   evening      D_evening / N                 one prompted protocol
#   momentary    D_momentary / N               the other prompted protocol
#   any-prompt   D_either / N                  days with EITHER
#   composite    (D_evening + D_momentary)/2N  the unweighted MEAN of the two
#   conjunction  D_both / N                    days with BOTH  <- the reviewer's
#
# where D_x is the number of distinct study days with at least one response of
# type x. Each is computed over the full 122-day window and again over each
# participant's at-risk period (enrolment to first prolonged inactivity gap).
#
# The ordering constraint the reviewer invoked -- a conjunction cannot exceed
# either of its components -- is verified per participant and asserted below.
# It holds for all 214, which is the point: the constraint is real, and the
# composite was simply never the quantity it constrains.
#
# Outputs:
#   output/tables/supplementary/compliance_definitions.csv       (the SI table)
#   output/tables/supplementary/compliance_definitions_user.csv  (per participant)
# ============================================================================

source("R/00_setup.R")

cat(strrep("=", 70), "\nCOMPLIANCE DEFINITIONS — all five metrics\n", strrep("=", 70), "\n\n", sep = "")

# One global freeze date, identical for every participant, so max() just
# unwraps the constant.
# The data cutoff is a single real calendar date shared by every participant.
# It is NOT published: with per-participant date shifting, a shared real date
# in the release lets anyone recover each participant's offset by subtraction
# and undo the shift entirely. Every participant was required to have completed
# the 122-day window, so the cutoff never truncates one; the window end is
# simply enrolment + STUDY_WINDOW - 1.

resp <- responses %>%
  mutate(date = as.Date(created_at)) %>%
  filter(study_day >= 1L, study_day <= STUDY_WINDOW)

# ── At-risk denominator: enrolment to first >= DROPOUT_GAP inactivity gap ──
ci_dates <- resp %>% distinct(participant_id, date) %>% arrange(participant_id, date) %>%
  group_by(participant_id) %>% summarise(dates = list(date), .groups = "drop")

u <- participants %>% select(participant_id, enroll_date, pain_group, pain_group_broad) %>%
  mutate(enroll_date = as.Date(enroll_date)) %>% left_join(ci_dates, by = "participant_id")

surv_days <- integer(nrow(u))
for (i in seq_len(nrow(u))) {
  d <- u$dates[[i]]; e <- u$enroll_date[i]
  w <- e + STUDY_WINDOW - 1
  if (is.null(d) || length(d) == 0) { surv_days[i] <- 0L; next }
  g  <- c(as.numeric(diff(d)), as.numeric(w - d[length(d)]))
  fl <- which(g >= DROPOUT_GAP)[1]
  surv_days[i] <- as.integer(min(
    if (!is.na(fl)) as.numeric(d[fl] - e) else as.numeric(d[length(d)] - e), STUDY_WINDOW))
}
denom <- u %>% select(-dates) %>%
  mutate(at_risk_days = pmin(surv_days + 1L, as.integer(STUDY_WINDOW)))

# ── Distinct qualifying days, full window and at-risk ─────────────────────
count_days <- function(df) {
  df %>% group_by(participant_id) %>%
    summarise(
      d_evening   = n_distinct(date[subtype == "evening"]),
      d_momentary = n_distinct(date[subtype == "random"]),
      d_either    = n_distinct(date[subtype %in% c("evening", "random")]),
      d_both      = length(intersect(unique(date[subtype == "evening"]),
                                     unique(date[subtype == "random"]))),
      .groups = "drop")
}

full_days <- count_days(resp)
ar_days   <- resp %>% left_join(denom %>% select(participant_id, at_risk_days, enroll_date),
                                by = "participant_id") %>%
  filter(as.integer(date - enroll_date) + 1L <= at_risk_days) %>% count_days()

per_user <- denom %>%
  left_join(full_days, by = "participant_id") %>%
  left_join(ar_days %>% rename_with(~ paste0(.x, "_ar"), -participant_id), by = "participant_id") %>%
  mutate(across(starts_with("d_"), ~ replace_na(.x, 0L)),
         # full 122-day window
         evening     = 100 * d_evening   / STUDY_WINDOW,
         momentary   = 100 * d_momentary / STUDY_WINDOW,
         anyprompt   = 100 * d_either    / STUDY_WINDOW,
         composite   = 100 * (d_evening + d_momentary) / (2 * STUDY_WINDOW),
         conjunction = 100 * d_both      / STUDY_WINDOW,
         # at-risk window
         evening_ar     = 100 * d_evening_ar   / at_risk_days,
         momentary_ar   = 100 * d_momentary_ar / at_risk_days,
         anyprompt_ar   = 100 * d_either_ar    / at_risk_days,
         composite_ar   = 100 * (d_evening_ar + d_momentary_ar) / (2 * at_risk_days),
         conjunction_ar = 100 * d_both_ar      / at_risk_days)

# ── The reviewer's ordering constraint ─────────────────────────────────────
viol <- sum(per_user$conjunction > per_user$momentary + 1e-9 |
            per_user$conjunction > per_user$evening + 1e-9)
cat(sprintf("Ordering check: conjunction <= each component for %d of %d participants",
            nrow(per_user) - viol, nrow(per_user)))
cat(if (viol == 0) "  ✓\n\n" else sprintf("  -- %d VIOLATIONS\n\n", viol))
stopifnot("conjunction exceeds a component rate" = viol == 0)

# ── Summary table ──────────────────────────────────────────────────────────
DEFS <- tribble(
  ~metric,                 ~col,          ~formula,
  "Evening compliance",    "evening",     "D_evening / N",
  "Momentary compliance",  "momentary",   "D_momentary / N",
  "Any-prompt compliance", "anyprompt",   "D_either / N",
  "Composite compliance",  "composite",   "(D_evening + D_momentary) / (2N)",
  "Same-day conjunction",  "conjunction", "D_both / N"
)

summarise_metric <- function(x) {
  q <- quantile(x, c(.25, .5, .75), na.rm = TRUE)
  tibble(median = round(q[2], 1), q25 = round(q[1], 1), q75 = round(q[3], 1),
         mean = round(mean(x, na.rm = TRUE), 1), sd = round(sd(x, na.rm = TRUE), 1))
}

si_table <- DEFS %>%
  rowwise() %>%
  mutate(
    full   = list(summarise_metric(per_user[[col]])),
    atrisk = list(summarise_metric(per_user[[paste0(col, "_ar")]]))
  ) %>% ungroup() %>%
  mutate(
    `Full window, median (IQR)` = sprintf("%.1f (%.1f–%.1f)",
        sapply(full, `[[`, "median"), sapply(full, `[[`, "q25"), sapply(full, `[[`, "q75")),
    `Full window, mean`  = sprintf("%.1f", sapply(full, `[[`, "mean")),
    `At-risk, median (IQR)` = sprintf("%.1f (%.1f–%.1f)",
        sapply(atrisk, `[[`, "median"), sapply(atrisk, `[[`, "q25"), sapply(atrisk, `[[`, "q75")),
    `At-risk, mean` = sprintf("%.1f", sapply(atrisk, `[[`, "mean"))
  ) %>%
  select(Metric = metric, `Numerator / denominator` = formula,
         `Full window, median (IQR)`, `Full window, mean`,
         `At-risk, median (IQR)`, `At-risk, mean`)

print(as.data.frame(si_table), row.names = FALSE)

# Tier distribution for each definition (full window)
tiers <- DEFS %>% rowwise() %>%
  mutate(t = list({
    x <- per_user[[col]]
    tibble(Metric = metric,
           `High (>=75%)`     = sprintf("%d (%.1f%%)", sum(x >= 75), 100 * mean(x >= 75)),
           `Moderate (25-74%)`= sprintf("%d (%.1f%%)", sum(x >= 25 & x < 75), 100 * mean(x >= 25 & x < 75)),
           `Low (<25%)`       = sprintf("%d (%.1f%%)", sum(x < 25), 100 * mean(x < 25)))
  })) %>% ungroup() %>% pull(t) %>% bind_rows()
cat("\nCompliance tiers, full window:\n")
print(as.data.frame(tiers), row.names = FALSE)

# ============================================================================
# BENCHMARK TABLE — means, mirroring Table 5
# ============================================================================
# Table 5 reports medians (IQR), the standard summary for these heavily skewed
# distributions. The short-protocol literature we compare against reports MEANS
# -- Wrzus & Neubauer (2023) pool a mean of 79% across a median 7-day protocol;
# Morren et al. (2009) and Ono et al. (2019) report pooled completion of roughly
# 75-85% over 4-28 days. Comparing our medians against their means is a
# mismatch, and the direction is not uniform: for any-prompt compliance the
# at-risk mean (65.7%) sits 5.5 points BELOW the median (71.2%), while for
# momentary compliance the mean sits ~8 points ABOVE it.
#
# This table therefore restates every Table 5 cell as a mean (SD) so the
# benchmark comparison is like-for-like. Table 5 itself is unchanged.
cat("\n", strrep("=", 70), "\nBENCHMARK TABLE: means, mirroring Table 5\n",
    strrep("=", 70), "\n\n", sep = "")

msd <- function(x) sprintf("%.1f (%.1f)", mean(x, na.rm = TRUE), sd(x, na.rm = TRUE))

bench <- DEFS %>%
  rowwise() %>%
  mutate(
    `All (122 d), mean (SD)`      = msd(per_user[[col]]),
    `All (at-risk), mean (SD)`    = msd(per_user[[paste0(col, "_ar")]]),
    `Healthy (at-risk), mean (SD)`=
      msd(per_user[[paste0(col, "_ar")]][per_user$pain_group_broad == "Healthy"]),
    `Pain (at-risk), mean (SD)`   =
      msd(per_user[[paste0(col, "_ar")]][per_user$pain_group_broad == "Pain"]),
    # same Wilcoxon rank-sum test reported in Table 5, so the two tables agree
    p = sprintf("%.3f", suppressWarnings(wilcox.test(
          per_user[[paste0(col, "_ar")]] ~ per_user$pain_group_broad)$p.value))
  ) %>% ungroup() %>%
  select(Metric = metric, `Numerator / denominator` = formula,
         `All (122 d), mean (SD)`, `All (at-risk), mean (SD)`,
         `Healthy (at-risk), mean (SD)`, `Pain (at-risk), mean (SD)`, p)

print(as.data.frame(bench), row.names = FALSE)
cat("\nPublished benchmarks for comparison (all reported as MEANS):\n")
cat("  Wrzus & Neubauer (2023)  79%   cross-field, median protocol 7 days\n")
cat("  Morren et al. (2009)     ~75%  chronic pain EMA, pooled\n")
cat("  Ono et al. (2019)        ~85%  chronic pain EMA IPD, 4-28 days\n")

supp <- file.path(TABLE_DIR, "supplementary")
dir.create(supp, showWarnings = FALSE, recursive = TRUE)
write_csv(si_table %>% left_join(tiers, by = "Metric"),
          file.path(supp, "compliance_definitions.csv"))
write_csv(bench, file.path(supp, "compliance_means_benchmark.csv"))
write_csv(per_user %>%
            select(participant_id, pain_group, pain_group_broad, at_risk_days,
                   evening, momentary, anyprompt, composite, conjunction,
                   evening_ar, momentary_ar, anyprompt_ar, composite_ar, conjunction_ar) %>%
            mutate(across(where(is.numeric), ~ round(.x, 2))),
          file.path(supp, "compliance_definitions_user.csv"))
cat("\n  ✓ supplementary/compliance_definitions.csv\n")
cat("  ✓ supplementary/compliance_definitions_user.csv\n")

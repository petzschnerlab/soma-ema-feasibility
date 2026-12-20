#!/usr/bin/env Rscript
# ============================================================================
# 13_weekly_trends.R — within-person compliance trends (R2-03)
# ============================================================================
# Reviewer 2 points out that a flat weekly median does not establish stability,
# because the sample composition changes: low-compliance participants leave, so
# the surviving pool shifts upward even if no individual improves. In this
# cohort that is not hypothetical — mean evening compliance is ~41% among
# participants who lasted <=12 weeks and ~62% among those who lasted 13-17.
#
# A cross-sectional weekly median cannot separate those. A mixed-effects model
# can: it fits each participant their own intercept and slope over the weeks
# they contributed, and estimates the average within-person slope. Between-
# person composition cannot produce a non-zero fixed effect of week.
#
# Compliance is modelled in PERCENTAGE POINTS so the slope is directly
# comparable to the 2.3 pp/week decline reported by Ono et al. (2019), which
# the Introduction and Discussion both cite.
#
# Design (all three reviewer sub-questions answered by one analysis):
#
#   PRIMARY      compliance ~ week + (week | participant)
#                at-risk window = enrolment to the first qualifying >=14-day gap
#                (the denominator used everywhere else in the paper)
#   SENSITIVITY  same model on the weekly "last check-in" definition
#                -> answers Part A: the two definitions are immaterial
#   GROUP        compliance ~ week * group + (week | participant)
#                -> answers Part C: do trajectories diverge, or are they parallel?
#   BINOMIAL     days/7 as a binomial GLMM, respecting the bounded outcome
#   NONPARAM     per-participant OLS slopes + Wilcoxon signed-rank
#
# Evening and momentary are modelled SEPARATELY: they move in opposite
# directions, and a combined outcome would describe neither.
#
# Caveat to carry into the letter and limitations: the model removes the
# compositional artefact the reviewer identified. It does not eliminate all
# selection — it assumes dropout is uninformative conditional on each
# participant's own level and trend (missing at random given the random effects).
#
# Outputs:
#   output/tables/supplementary/weekly_trend_models.csv
#   output/tables/supplementary/weekly_trend_person_slopes.csv
# ============================================================================

source("R/00_setup.R")
suppressPackageStartupMessages({ library(lme4); library(lmerTest) })

N_WEEKS_USED <- N_WEEKS      # 17
DAYS_PER_WEEK <- 7L
ONO_BENCHMARK <- -2.3        # percentage points per week

cat(strrep("=", 70), "\nWITHIN-PERSON WEEKLY COMPLIANCE TRENDS (R2-03)\n",
    strrep("=", 70), "\n\n", sep = "")

# One global freeze date, identical for every participant, so max() just
# unwraps the constant.
# The data cutoff is a single real calendar date shared by every participant.
# It is NOT published: with per-participant date shifting, a shared real date
# in the release lets anyone recover each participant's offset by subtraction
# and undo the shift entirely. Every participant was required to have completed
# the 122-day window, so the cutoff never truncates one; the window end is
# simply enrolment + STUDY_WINDOW - 1.

# IMPORTANT: the first-gap loop below must see the FULL 122-day series. Weeks
# 1-17 cover days 1-119 only, but restricting the response set to <=119 before
# deriving the at-risk window would hide the 338 check-ins on days 120-122,
# inflate each affected participant's final gap, and truncate their at-risk
# window. That silently shortened the window for 82 of 214 participants in an
# earlier version of this script. The <=119 restriction is applied later, to
# the weekly panel only.
resp_full <- responses %>%
  mutate(date = as.Date(created_at)) %>%
  left_join(participants %>% select(participant_id, enroll_date), by = "participant_id") %>%
  mutate(study_day = as.integer(date - as.Date(enroll_date)) + 1L) %>%
  filter(study_day >= 1L, study_day <= STUDY_WINDOW)

resp <- resp_full %>%
  mutate(study_week = pmin(ceiling(study_day / DAYS_PER_WEEK), N_WEEKS_USED)) %>%
  filter(study_day <= N_WEEKS_USED * DAYS_PER_WEEK)

# ── Momentary platform availability ───────────────────────────────────────
# The momentary ("random") check-in type was NOT available for the first five
# weeks of the study: it goes live on 2023-07-24, and before that date there
# are 30 days with zero momentary responses while evening check-ins run at
# 40-58/day. There are also later calendar periods where momentary responses
# nearly vanish while evening continues normally (e.g. 2026-02: 220 evening
# person-days against 4 momentary).
#
# Person-weeks falling in those periods carry a structural zero for every
# momentary-dependent metric. Including them makes the rollout ramp look like
# rising compliance and the blackouts look like falling compliance. Evening is
# the natural control: it was available throughout, so its slope should be
# insensitive to this exclusion -- which is checked below.
# Momentary availability is a property of the PLATFORM on the real calendar:
# the prompt went live on 2023-07-24 and further calendar weeks were dark. The
# release carries per-participant shifted dates, so that calendar cannot be
# rebuilt from it; availability is published per participant-week instead.
mom_avail_tbl <- readr::read_csv(file.path(DATA_DIR, "p1_momentary_availability.csv"),
                                 show_col_types = FALSE)
cat(sprintf("Momentary availability: %d of %d participant-weeks available (%.1f%%)\n\n",
            sum(mom_avail_tbl$mom_available), nrow(mom_avail_tbl),
            100 * mean(mom_avail_tbl$mom_available)))

# ── Each participant's two possible "last informative day" definitions ─────
ci_dates <- resp_full %>% distinct(participant_id, date) %>% arrange(participant_id, date) %>%
  group_by(participant_id) %>% summarise(dates = list(date), .groups = "drop")

u <- participants %>% select(participant_id, enroll_date, pain_group_broad) %>%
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
  mutate(atrisk_last_day = pmin(surv_days + 1L, as.integer(STUDY_WINDOW))) %>%
  left_join(resp_full %>% group_by(participant_id) %>%
              summarise(lastci_last_day = max(study_day), .groups = "drop"),
            by = "participant_id")

# ── Weekly counts, then expand to the grid implied by each definition ──────
weekly_counts <- resp %>%
  group_by(participant_id, study_week) %>%
  summarise(days_evening   = n_distinct(date[subtype == "evening"]),
            days_momentary = n_distinct(date[subtype == "random"]),
            days_either    = n_distinct(date[subtype %in% c("evening", "random")]),
            days_both      = length(intersect(unique(date[subtype == "evening"]),
                                              unique(date[subtype == "random"]))),
            .groups = "drop")

# EXPOSURE CORRECTION. A participant's last included week is usually partial:
# their at-risk window ends mid-week, but a fixed denominator of 7 days counts
# the unexposed remainder as non-compliance. That depresses every participant's
# final observation and biases the slope downward. Here, 5.0% of person-weeks
# are partial, and under a fixed denominator they average 21.4% evening
# compliance against 63.4% for full weeks -- entirely an artefact.
# The denominator is therefore the number of days actually inside the window.
# The fixed-7 version is retained as a sensitivity analysis because it is what
# the published weekly figures (R/07_weekly.R) use.
build_panel <- function(last_day_col, label) {
  denom %>%
    select(participant_id, pain_group_broad, enroll_date, last_day = all_of(last_day_col)) %>%
    filter(!is.na(last_day), last_day > 0) %>%
    tidyr::crossing(study_week = seq_len(N_WEEKS_USED)) %>%
    mutate(wk_start = (study_week - 1L) * DAYS_PER_WEEK + 1L,
           wk_end   = study_week * DAYS_PER_WEEK) %>%
    filter(wk_start <= last_day) %>%
    mutate(exposure = pmin(wk_end, last_day) - wk_start + 1L,
           partial  = exposure < DAYS_PER_WEEK,
           wk_start_date = as.Date(enroll_date) + (study_week - 1L) * DAYS_PER_WEEK,
           wk_end_date   = as.Date(enroll_date) + study_week * DAYS_PER_WEEK - 1L) %>%
    left_join(mom_avail_tbl, by = c("participant_id", "study_week")) %>%
    mutate(mom_available = tidyr::replace_na(mom_available, FALSE)) %>%
    left_join(weekly_counts, by = c("participant_id", "study_week")) %>%
    mutate(across(c(days_evening, days_momentary, days_either, days_both),
                  ~ tidyr::replace_na(.x, 0L)),
           # primary: denominator = days actually inside the window
           evening    = 100 * pmin(days_evening   / exposure, 1),
           momentary  = 100 * pmin(days_momentary / exposure, 1),
           anyprompt  = 100 * pmin(days_either    / exposure, 1),
           # composite = unweighted MEAN of the two single-protocol rates
           composite  = 100 * pmin((days_evening + days_momentary) / (2 * exposure), 1),
           # conjunction = days with BOTH an evening and a momentary response
           conjunction = 100 * pmin(days_both / exposure, 1),
           # sensitivity: fixed 7-day denominator, as in the published figures
           evening7   = 100 * pmin(days_evening   / DAYS_PER_WEEK, 1),
           momentary7 = 100 * pmin(days_momentary / DAYS_PER_WEEK, 1),
           anyprompt7 = 100 * pmin(days_either    / DAYS_PER_WEEK, 1),
           composite7 = 100 * pmin((days_evening + days_momentary) / (2 * DAYS_PER_WEEK), 1),
           conjunction7 = 100 * pmin(days_both / DAYS_PER_WEEK, 1),
           definition = label)
}

panel_atrisk_all <- build_panel("atrisk_last_day", "at-risk window")
panel_lastci_all <- build_panel("lastci_last_day", "last check-in")

# PRIMARY panels drop person-weeks in which the momentary protocol was not
# running. Applied uniformly across outcomes so the panels stay comparable.
panel_atrisk <- panel_atrisk_all %>% filter(mom_available)
panel_lastci <- panel_lastci_all %>% filter(mom_available)
cat(sprintf("Platform-availability exclusion: %d of %d person-weeks dropped (%.1f%%)\n\n",
            nrow(panel_atrisk_all) - nrow(panel_atrisk), nrow(panel_atrisk_all),
            100 * (1 - nrow(panel_atrisk) / nrow(panel_atrisk_all))))

cat(sprintf("  partial final weeks: %d of %d person-weeks (%.1f%%) -- exposure-corrected\n",
            sum(panel_atrisk$partial), nrow(panel_atrisk), 100*mean(panel_atrisk$partial)))
cat(sprintf("Panel sizes: at-risk window %s person-weeks (%d participants) | last check-in %s (%d)\n\n",
            format(nrow(panel_atrisk), big.mark = ","), n_distinct(panel_atrisk$participant_id),
            format(nrow(panel_lastci), big.mark = ","), n_distinct(panel_lastci$participant_id)))

# ── Model helpers ──────────────────────────────────────────────────────────
fit_lmm <- function(df, outcome, label, definition) {
  d <- df %>% rename(y = all_of(outcome))
  m <- suppressMessages(suppressWarnings(
    lmerTest::lmer(y ~ week + (week | participant),
                   data = d %>% mutate(week = study_week, participant = factor(participant_id)),
                   REML = TRUE,
                   control = lmerControl(optimizer = "bobyqa",
                                         optCtrl = list(maxfun = 2e5)))))
  s  <- summary(m)$coefficients
  ci <- suppressMessages(confint(m, parm = "week", method = "Wald"))
  sl <- s["week", "Estimate"]; lo <- ci[1]; hi <- ci[2]
  bl <- coef(m)$participant[, "week"]
  tibble(outcome = label, definition = definition, model = "week only",
         n_obs = nrow(d), n_participants = n_distinct(d$participant_id),
         slope_pp_per_week = round(sl, 3), ci_low = round(lo, 3), ci_high = round(hi, 3),
         p_value = signif(s["week", "Pr(>|t|)"], 3),
         # Test statistic and Satterthwaite df, for the statistics manifest:
         # the editor asks for "t(df) = value" alongside the slope and CI.
         se = signif(s["week", "Std. Error"], 4),
         t_value = signif(s["week", "t value"], 4),
         df = signif(s["week", "df"], 5),
         pct_person_slopes_negative = round(100 * mean(bl < 0), 1),
         excludes_ono_2.3 = (lo > ONO_BENCHMARK),
         singular = isSingular(m))
}

# Export the modelling panel. The at-risk window, the rollout-aware momentary
# denominator and the exposure correction for partial final weeks are all
# derived above; exporting the result means R/20_stats_manifest.R can fit the
# truncation models and the per-week group comparisons on exactly the same
# person-weeks, rather than re-deriving that logic and risking divergence.
readr::write_csv(panel_atrisk,
                 file.path(TABLE_DIR, "supplementary", "weekly_panel_atrisk.csv"))
cat(sprintf("  \u2713 supplementary/weekly_panel_atrisk.csv (%s person-weeks, %d participants)\n\n",
            format(nrow(panel_atrisk), big.mark = ","),
            dplyr::n_distinct(panel_atrisk$participant_id)))

cat("########## PRIMARY: within-person slope, at-risk window ##########\n\n")
prim <- bind_rows(
  fit_lmm(panel_atrisk, "evening",   "Evening compliance",   "at-risk window"),
  fit_lmm(panel_atrisk, "momentary", "Momentary compliance", "at-risk window"),
  fit_lmm(panel_atrisk, "anyprompt", "Any-prompt compliance", "at-risk window"),
  fit_lmm(panel_atrisk, "composite",  "Composite compliance",  "at-risk window"),
  fit_lmm(panel_atrisk, "conjunction","Same-day conjunction",  "at-risk window"))
print(as.data.frame(prim %>% select(outcome, n_obs, n_participants, slope_pp_per_week,
                                    ci_low, ci_high, p_value, excludes_ono_2.3)),
      row.names = FALSE)

cat("\n########## CONTROL: evening, with and without the availability exclusion ##########\n")
cat("Evening was available throughout, so its slope should be insensitive to the\n")
cat("exclusion. If it moves materially, the exclusion is doing something else.\n\n")
print(as.data.frame(bind_rows(
  fit_lmm(panel_atrisk_all, "evening", "Evening, ALL person-weeks", "unfiltered"),
  fit_lmm(panel_atrisk,     "evening", "Evening, availability-filtered", "at-risk window")) %>%
    select(outcome, n_obs, slope_pp_per_week, ci_low, ci_high, p_value)), row.names = FALSE)

cat("\n########## SENSITIVITY: last check-in definition (Part A) ##########\n\n")
sens <- bind_rows(
  fit_lmm(panel_lastci, "evening",   "Evening compliance",   "last check-in"),
  fit_lmm(panel_lastci, "momentary", "Momentary compliance", "last check-in"),
  fit_lmm(panel_lastci, "anyprompt", "Any-prompt compliance", "last check-in"),
  fit_lmm(panel_lastci, "composite",  "Composite compliance",  "last check-in"),
  fit_lmm(panel_lastci, "conjunction","Same-day conjunction",  "last check-in"),
  fit_lmm(panel_atrisk, "composite7", "Composite (fixed 7-day denom)", "at-risk, denom 7"),
  fit_lmm(panel_atrisk, "evening7",   "Evening (fixed 7-day denom)",   "at-risk, denom 7"),
  fit_lmm(panel_atrisk, "momentary7", "Momentary (fixed 7-day denom)", "at-risk, denom 7"),
  fit_lmm(panel_atrisk, "anyprompt7", "Any-prompt (fixed 7-day denom)","at-risk, denom 7"),
  fit_lmm(panel_atrisk, "conjunction7", "Same-day conjunction (fixed 7-day denom)",
          "at-risk, denom 7"))
print(as.data.frame(sens %>% select(outcome, n_obs, n_participants, slope_pp_per_week,
                                    ci_low, ci_high, p_value)), row.names = FALSE)

# ── Group interaction (Part C) ─────────────────────────────────────────────
cat("\n########## GROUP x WEEK: parallel trajectories? (Part C) ##########\n\n")
fit_group <- function(df, outcome, label) {
  d <- df %>% rename(y = all_of(outcome)) %>%
    mutate(week = study_week, participant = factor(participant_id),
           group = factor(pain_group_broad, levels = c("Healthy", "Pain")))
  m <- suppressMessages(suppressWarnings(
    lmerTest::lmer(y ~ week * group + (week | participant), data = d, REML = TRUE,
                   control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5)))))
  s <- summary(m)$coefficients
  ci <- suppressMessages(confint(m, parm = c("groupPain", "week:groupPain"), method = "Wald"))
  # The `week` term of this (Healthy-reference) model IS the Healthy simple slope.
  # Refitting with Pain as reference yields the Pain simple slope, its CI and p
  # directly, which a linear combination of the original coefficients would not.
  dP <- d %>% mutate(group = relevel(group, ref = "Pain"))
  mP <- suppressMessages(suppressWarnings(
    lmerTest::lmer(y ~ week * group + (week | participant), data = dP, REML = TRUE,
                   control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5)))))
  sP  <- summary(mP)$coefficients
  ciH <- suppressMessages(confint(m,  parm = "week", method = "Wald"))
  ciP <- suppressMessages(confint(mP, parm = "week", method = "Wald"))
  tibble(outcome = label, definition = "at-risk window", model = "week * group",
         healthy_slope   = round(s["week", "Estimate"], 3),
         healthy_ci_low  = round(ciH[1], 3),
         healthy_ci_high = round(ciH[2], 3),
         healthy_p       = signif(s["week", "Pr(>|t|)"], 3),
         pain_slope      = round(sP["week", "Estimate"], 3),
         pain_ci_low     = round(ciP[1], 3),
         pain_ci_high    = round(ciP[2], 3),
         pain_p          = signif(sP["week", "Pr(>|t|)"], 3),
         n_obs = nrow(d), n_participants = n_distinct(d$participant_id),
         group_main_pp      = round(s["groupPain", "Estimate"], 2),
         group_ci_low       = round(ci["groupPain", 1], 2),
         group_ci_high      = round(ci["groupPain", 2], 2),
         group_p            = signif(s["groupPain", "Pr(>|t|)"], 3),
         interaction_pp_wk  = round(s["week:groupPain", "Estimate"], 3),
         inter_ci_low       = round(ci["week:groupPain", 1], 3),
         inter_ci_high      = round(ci["week:groupPain", 2], 3),
         interaction_p      = signif(s["week:groupPain", "Pr(>|t|)"], 3),
         # Statistics for the manifest: t and Satterthwaite df per term.
         healthy_t  = signif(s["week", "t value"], 4),
         healthy_df = signif(s["week", "df"], 5),
         healthy_se = signif(s["week", "Std. Error"], 4),
         pain_t     = signif(sP["week", "t value"], 4),
         pain_df    = signif(sP["week", "df"], 5),
         pain_se    = signif(sP["week", "Std. Error"], 4),
         inter_t    = signif(s["week:groupPain", "t value"], 4),
         inter_df   = signif(s["week:groupPain", "df"], 5),
         inter_se   = signif(s["week:groupPain", "Std. Error"], 4))
}
grp <- bind_rows(fit_group(panel_atrisk, "evening",   "Evening compliance"),
                 fit_group(panel_atrisk, "momentary", "Momentary compliance"),
                 fit_group(panel_atrisk, "anyprompt", "Any-prompt compliance"),
                 fit_group(panel_atrisk, "composite",  "Composite compliance"),
                 fit_group(panel_atrisk, "conjunction","Same-day conjunction"))
print(as.data.frame(grp %>% select(outcome, group_main_pp, group_ci_low, group_ci_high, group_p,
                                   interaction_pp_wk, inter_ci_low, inter_ci_high, interaction_p)),
      row.names = FALSE)
cat("\n  interaction = difference in slope (Pain minus Healthy), pp/week.\n")
cat("  A null interaction means parallel trajectories: the groups differ in level, not in trend.\n")

# ── Binomial GLMM, respecting the bounded outcome ──────────────────────────
cat("\n########## BINOMIAL GLMM (bounded-outcome robustness) ##########\n\n")
# Denominator is `exposure`, matching the primary LMM. Using a fixed 7 here
# would make this a robustness check on the SENSITIVITY specification rather
# than on the primary one, and would overstate the any-prompt decline.
fit_binom <- function(df, days_col, label) {
  d <- df %>% rename(k = all_of(days_col)) %>%
    mutate(week = study_week, participant = factor(participant_id),
           k = pmin(k, exposure))
  m <- suppressMessages(suppressWarnings(
    glmer(cbind(k, exposure - k) ~ week + (week | participant), data = d,
          family = binomial, control = glmerControl(optimizer = "bobyqa",
                                                    optCtrl = list(maxfun = 2e5)))))
  s <- summary(m)$coefficients
  cat(sprintf("  %-22s log-odds/week %+.4f (SE %.4f), p = %.3g  -> OR %.3f per week\n",
              label, s["week","Estimate"], s["week","Std. Error"],
              s["week","Pr(>|z|)"], exp(s["week","Estimate"])))
  e <- s["week","Estimate"]; se <- s["week","Std. Error"]
  tibble(outcome = label, spec = "Binomial GLMM",
         n_obs = nrow(d), n_participants = n_distinct(d$participant_id),
         log_odds_per_week = round(e, 4), se = round(se, 4),
         ci_low = round(e - 1.96 * se, 4), ci_high = round(e + 1.96 * se, 4),
         odds_ratio = round(exp(e), 3), p_value = signif(s["week","Pr(>|z|)"], 3),
         z_value = signif(s["week", "z value"], 4))
}
bin <- bind_rows(
  fit_binom(panel_atrisk, "days_evening",   "Evening compliance"),
  fit_binom(panel_atrisk, "days_momentary", "Momentary compliance"),
  fit_binom(panel_atrisk, "days_either",    "Any-prompt compliance"),
  fit_binom(panel_atrisk, "days_both",      "Same-day conjunction"),
# composite is a mean of two rates: binomial denominator is 2 x exposure
local({
  d <- panel_atrisk %>%
    mutate(week = study_week, participant = factor(participant_id),
           k = pmin(days_evening + days_momentary, 2 * exposure), n2 = 2 * exposure)
  m <- suppressMessages(suppressWarnings(
    glmer(cbind(k, n2 - k) ~ week + (week | participant), data = d, family = binomial,
          control = glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5)))))
  s <- summary(m)$coefficients
  cat(sprintf("  %-22s log-odds/week %+.4f (SE %.4f), p = %.3g  -> OR %.3f per week\n",
              "Composite compliance", s["week","Estimate"], s["week","Std. Error"],
              s["week","Pr(>|z|)"], exp(s["week","Estimate"])))
  e <- s["week","Estimate"]; se <- s["week","Std. Error"]
  tibble(outcome = "Composite compliance", spec = "Binomial GLMM",
         n_obs = nrow(d), n_participants = n_distinct(d$participant_id),
         log_odds_per_week = round(e, 4), se = round(se, 4),
         ci_low = round(e - 1.96 * se, 4), ci_high = round(e + 1.96 * se, 4),
         odds_ratio = round(exp(e), 3), p_value = signif(s["week","Pr(>|z|)"], 3),
         z_value = signif(s["week", "z value"], 4))
}))

# ── Non-parametric per-person slopes ───────────────────────────────────────
cat("\n########## NON-PARAMETRIC: per-participant OLS slopes ##########\n\n")
np_acc <- list()
person_slopes <- function(df, outcome, label, min_weeks = 3) {
  s <- df %>% rename(y = all_of(outcome)) %>%
    group_by(participant_id, pain_group_broad) %>%
    filter(n() >= min_weeks, var(study_week) > 0) %>%
    summarise(weeks = n(), slope = coef(lm(y ~ study_week))[2], .groups = "drop")
  w <- wilcox.test(s$slope, mu = 0, conf.int = TRUE, exact = FALSE)
  cat(sprintf("  %-22s n=%3d | median slope %+.3f pp/wk [%+.3f, %+.3f] p=%.3g | %.0f%% declining\n",
              label, nrow(s), w$estimate, w$conf.int[1], w$conf.int[2], w$p.value,
              100 * mean(s$slope < 0)))
  # w$estimate is the Hodges-Lehmann PSEUDOMEDIAN, not the median. Both are
  # stored so the supplement can label whichever it quotes correctly.
  np_acc[[label]] <<- tibble(
    outcome = label, spec = "Per-participant OLS + Wilcoxon",
    n_participants = nrow(s), min_weeks = min_weeks,
    pseudomedian = round(unname(w$estimate), 3),
    ci_low = round(w$conf.int[1], 3), ci_high = round(w$conf.int[2], 3),
    true_median = round(median(s$slope), 3),
    p_value = signif(w$p.value, 3),
    V = unname(w$statistic),
    pct_negative = round(100 * mean(s$slope < 0), 1))
  s %>% mutate(outcome = label)
}
ps <- bind_rows(person_slopes(panel_atrisk, "evening",   "Evening compliance"),
                person_slopes(panel_atrisk, "momentary", "Momentary compliance"),
                person_slopes(panel_atrisk, "anyprompt", "Any-prompt compliance"),
                person_slopes(panel_atrisk, "composite",  "Composite compliance"),
                person_slopes(panel_atrisk, "conjunction","Same-day conjunction"))

# ── Ono benchmark ──────────────────────────────────────────────────────────
cat("\n########## ONO ET AL. BENCHMARK (-2.3 pp/week) ##########\n\n")
for (i in seq_len(nrow(prim))) {
  r <- prim[i, ]
  cat(sprintf("  %-22s slope %+.3f [%+.3f, %+.3f] pp/wk -- %s\n", r$outcome,
              r$slope_pp_per_week, r$ci_low, r$ci_high,
              if (r$excludes_ono_2.3)
                "CI EXCLUDES -2.3: the short-protocol decay rate is ruled out"
              else "CI includes -2.3: cannot rule out the short-protocol rate"))
}
cat(sprintf("\n  Over %d weeks, the Ono rate implies %.1f pp of decline.\n",
            N_WEEKS_USED, ONO_BENCHMARK * N_WEEKS_USED))
for (i in seq_len(nrow(prim))) {
  r <- prim[i, ]
  cat(sprintf("  %-22s implies %+.1f pp [%+.1f, %+.1f] over the same span.\n", r$outcome,
              r$slope_pp_per_week * N_WEEKS_USED, r$ci_low * N_WEEKS_USED,
              r$ci_high * N_WEEKS_USED))
}

# ── Write ──────────────────────────────────────────────────────────────────
supp <- file.path(TABLE_DIR, "supplementary")
dir.create(supp, showWarnings = FALSE, recursive = TRUE)
# grp now also carries the per-group simple slopes; they go to their own file so
# weekly_trend_models.csv keeps the exact schema downstream consumers expect.
grp_simple <- grp %>% select(outcome, n_obs, n_participants,
                             healthy_slope, healthy_ci_low, healthy_ci_high, healthy_p,
                             pain_slope, pain_ci_low, pain_ci_high, pain_p,
                             interaction_pp_wk, inter_ci_low, inter_ci_high, interaction_p)
write_csv(bind_rows(prim, sens) %>%
            bind_rows(grp %>%
                        select(-healthy_slope, -healthy_ci_low, -healthy_ci_high, -healthy_p,
                               -pain_slope, -pain_ci_low, -pain_ci_high, -pain_p) %>%
                        mutate(slope_pp_per_week = NA_real_)),
          file.path(supp, "weekly_trend_models.csv"))
write_csv(grp_simple,     file.path(supp, "weekly_trend_group_slopes.csv"))
write_csv(bind_rows(np_acc), file.path(supp, "weekly_trend_nonparametric.csv"))
write_csv(bin,            file.path(supp, "weekly_trend_glmm.csv"))
cat("  \u2713 supplementary/weekly_trend_group_slopes.csv\n")
cat("  \u2713 supplementary/weekly_trend_nonparametric.csv\n")
cat("  \u2713 supplementary/weekly_trend_glmm.csv\n")
write_csv(ps %>% mutate(slope = round(slope, 4)),
          file.path(supp, "weekly_trend_person_slopes.csv"))
cat("\n  ✓ supplementary/weekly_trend_models.csv\n")
cat("  ✓ supplementary/weekly_trend_person_slopes.csv\n")

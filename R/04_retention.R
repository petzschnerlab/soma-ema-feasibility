#!/usr/bin/env Rscript
# ============================================================================
# 04_retention.R — Figure 5 & Table 4: Retention / Survival Analysis
# ============================================================================
# Kaplan-Meier survival curves, log-rank test, Cox PH model for app retention.
# Event = operational disengagement (≥14 consecutive days with no check-in).
# Stratified by pain group (Healthy / Pain).
#
# FIRST-GAP survival approach: scans ALL consecutive check-in gaps + final gap;
# event = FIRST gap ≥ threshold (correctly classifies "re-engagers").
#
# Inputs:
#   data/p1_participants.csv
#   data/p1_responses.csv
#   data/p1_baseline.csv
#
# Outputs:
#   output/figures/fig4_retention.png/.pdf
#   output/tables/table4_retention.csv
#   output/tables/supplementary/retention_cox.csv
#   output/tables/supplementary/retention_km_by_type.csv
#   output/tables/supplementary/retention_km_sensitivity.csv
# ============================================================================

source("R/00_setup.R")

# Load additional survival packages
suppressPackageStartupMessages({
  library(survival)
})

# Helper: extract median survival time from survfit object
surv_median <- function(fit) {
  tbl <- summary(fit)$table
  if (is.null(dim(tbl))) {
    # Single stratum
    tibble(
      strata = "Overall",
      median = tbl["median"],
      lower  = tbl["0.95LCL"],
      upper  = tbl["0.95UCL"]
    )
  } else {
    # Multiple strata
    tibble(
      strata = gsub(".*=", "", rownames(tbl)),
      median = tbl[, "median"],
      lower  = tbl[, "0.95LCL"],
      upper  = tbl[, "0.95UCL"]
    )
  }
}

cat("Figure 5 & Table 4: Retention Analysis\n")
cat(strrep("-", 70), "\n\n")

# ── Parameters ─────────────────────────────────────────────────────────────
study_window     <- STUDY_WINDOW  # from 00_setup.R (122 days)
disengagement_gap <- DROPOUT_GAP   # from 00_setup.R (14 days)

# ── Load data ──────────────────────────────────────────────────────────────
cat("Loading data...\n")

users <- participants %>%
  select(participant_id, pain_group, pain_group_broad, enroll_date, study_days) %>%
  mutate(enroll_date = as.Date(enroll_date))

resp <- responses %>%
  mutate(date = as.Date(created_at))

# Baseline is restricted and is needed only by the Cox model below. The KM
# curves, the log-rank tests, Table 4 and Figure 4 do not use it, so they are
# produced either way.
if (HAS_RESTRICTED) {
  baseline <- read_baseline()
  cat(sprintf("  Baseline: %d rows\n", nrow(baseline)))
} else {
  cat("  Baseline: restricted file absent -- the Cox model will be skipped\n")
}

# Reference date from data
study_end <- max(as.Date(responses$created_at), na.rm = TRUE)

cat(sprintf("  Participants: %d\n", nrow(users)))
cat(sprintf("  Responses: %d\n", nrow(resp)))
cat(sprintf("  Study window: %d days\n", study_window))

# Precompute sorted unique daily CI dates per user — reused for all thresholds
ci_dates_all <- resp %>%
  group_by(participant_id) %>%
  summarise(dates = list(sort(unique(date))), .groups = "drop")

# ============================================================================
# FIRST-GAP SURVIVAL FUNCTION
# ============================================================================
# Scans ALL consecutive check-in gaps plus the final gap (last CI → study
# window end) per user. The disengagement EVENT is the FIRST gap ≥ threshold,
# and the event time is the last CI immediately before that gap.
#
# Contrast with the old last-CI approach which only examined the final gap:
#   old: event iff  (window_end - last_ci) ≥ threshold
#   new: event iff  ANY gap in {diff(dates), window_end-last_ci} ≥ threshold
#
# Consequence: "re-engagers" — users who had a long early gap but returned —
# are correctly classified as events at the earlier time, giving the curves
# their shape throughout the observation window rather than only at the end.
.first_gap_surv <- function(users_tbl, ci_dates, threshold, study_end, study_window) {
  data <- users_tbl %>%
    left_join(ci_dates, by = "participant_id") %>%
    mutate(
      # window_end = last valid day = enroll_date + (study_window - 1)
      # e.g., 122-day window: days 1-122 = enroll_date + 0..121
      window_end = pmin(study_end, enroll_date + study_window - 1),
      # Normalise: missing list entries (users not in ci_dates) → empty Date vec
      dates = lapply(dates, function(d) {
        if (is.null(d) || (length(d) == 1 && is.na(d))) as.Date(character()) else as.Date(d)
      })
    )

  n         <- nrow(data)
  surv_days <- integer(n)
  events    <- integer(n)

  for (i in seq_len(n)) {
    d <- data$dates[[i]]
    w <- data$window_end[[i]]
    e <- data$enroll_date[[i]]

    if (length(d) == 0) {         # no check-ins at all → immediate event
      surv_days[i] <- 0L
      events[i]    <- 1L
      next
    }

    # all_gaps[k] = gap after d[k]; length always equals length(d)
    # (internal gaps have length(d)-1 elements, final gap adds 1)
    all_gaps   <- c(as.numeric(diff(d)), as.numeric(w - d[length(d)]))
    first_long <- which(all_gaps >= threshold)[1]

    if (!is.na(first_long)) {
      # d[first_long] is the last CI before the first long gap
      surv_days[i] <- as.integer(pmin(as.numeric(d[first_long] - e), study_window))
      events[i]    <- 1L
    } else {
      surv_days[i] <- as.integer(pmin(as.numeric(d[length(d)] - e), study_window))
      events[i]    <- 0L
    }
  }

  data %>%
    mutate(survival_days = surv_days, event = events) %>%
    select(-dates, -window_end)
}

# ============================================================================
# COMPUTE PRIMARY SURVIVAL DATA (14-day threshold)
# ============================================================================
cat("\nComputing time-to-disengagement (first-gap method)...\n")

user_surv <- .first_gap_surv(users, ci_dates_all, disengagement_gap, study_end, study_window)

# Ascertainment ceiling (R2-02): an onset at day t is datable only if the full
# gap fits in the window, i.e. (study_window - 1) - t >= disengagement_gap.
ASCERT_CEILING <- (study_window - 1) - disengagement_gap
cat(sprintf("  Ascertainment ceiling: onsets datable only through day %d\n",
            ASCERT_CEILING + 1))
cat(sprintf("  Latest observed event: day %d\n",
            max(user_surv$survival_days[user_surv$event == 1]) + 1))

n_no_ci  <- sum(!users$participant_id %in% resp$participant_id)
if (n_no_ci > 0)
  cat(sprintf("  ⚠ %d user(s) with 0 check-ins (immediate event at t=0)\n", n_no_ci))

# Validation: first-gap(14d) must be a superset of last-CI(14d) events.
.lc_comp <- resp %>%
  group_by(participant_id) %>%
  summarise(last_ci = max(date), .groups = "drop") %>%
  right_join(users %>% select(participant_id, enroll_date), by = "participant_id") %>%
  mutate(
    last_ci  = if_else(is.na(last_ci), enroll_date, last_ci),
    event_lc = as.integer(
      as.numeric(pmin(study_end, enroll_date + study_window - 1) - last_ci) >= disengagement_gap
    )
  )
.comp <- user_surv %>%
  select(participant_id, event_fg = event) %>%
  left_join(.lc_comp %>% select(participant_id, event_lc), by = "participant_id")
.n_reengagers <- sum(.comp$event_fg == 1 & .comp$event_lc == 0, na.rm = TRUE)
.n_lost       <- sum(.comp$event_fg == 0 & .comp$event_lc == 1, na.rm = TRUE)
stopifnot("first-gap is superset of last-CI events" = .n_lost == 0)
cat(sprintf("  Validation vs last-CI: %d re-engager(s) correctly classified\n", .n_reengagers))
rm(.lc_comp, .comp, .n_lost)

n_events <- sum(user_surv$event)
n_cens   <- sum(!user_surv$event)
cat(sprintf("  Events (disengagement): %d, Censored (retained): %d\n", n_events, n_cens))

# Re-engager analysis: disengaged who had ≥1 check-in AFTER their disengagement date
.disengagement_dates <- user_surv %>%
  filter(event == 1) %>%
  mutate(disengagement_date = enroll_date + survival_days) %>%
  select(participant_id, disengagement_date)
.last_ci_date <- resp %>%
  group_by(participant_id) %>%
  summarise(last_ci = max(date), .groups = "drop")
n_reengagers   <- .disengagement_dates %>%
  left_join(.last_ci_date, by = "participant_id") %>%
  filter(!is.na(last_ci), last_ci > disengagement_date) %>%
  nrow()
pct_reengagers <- round(100 * n_reengagers / n_events, 1)
rm(.disengagement_dates, .last_ci_date)
cat(sprintf("  Re-engagers (disengagement + ≥1 later CI): %d (%.1f%% of disengaged)\n",
            n_reengagers, pct_reengagers))

# ── Sanity checks: survival data ──────────────────────────────────────────
cat("\n── Sanity checks: survival data ──\n")
stopifnot("no negative survival_days" = all(user_surv$survival_days >= 0))
stopifnot("event is 0 or 1"          = all(user_surv$event %in% 0:1))
stopifnot("no NA in survival_days"   = !any(is.na(user_surv$survival_days)))
stopifnot("no NA in event"           = !any(is.na(user_surv$event)))
stopifnot("pain_group_broad present" = "pain_group_broad" %in% names(user_surv))
.ev_rate <- mean(user_surv$event)
cat(sprintf("  ✓ n=%d  events=%d (%.1f%%)  censored=%d  survival_days=[%d–%d]\n",
            nrow(user_surv), sum(user_surv$event), 100 * .ev_rate,
            sum(!user_surv$event),
            min(user_surv$survival_days), max(user_surv$survival_days)))

# ============================================================================
# SECTION 1: OVERALL RETENTION
# ============================================================================
cat(sprintf("\n%s\nSECTION 1: OVERALL RETENTION (N=%d)\n%s\n\n",
            strrep("=", 70), nrow(user_surv), strrep("=", 70)))

# 1a: All check-in types combined, primary 14-day inactivity criterion ---------
km_overall     <- survfit(Surv(survival_days, event) ~ 1, data = user_surv)
km_overall_end <- summary(km_overall, times = study_window, extend = TRUE)
surv_pct       <- round(100 * km_overall_end$surv, 1)
cat(sprintf("  1a. All types (14d): retention@day%d=%.1f%%  events=%d  censored=%d\n",
            study_window, surv_pct, sum(user_surv$event), sum(!user_surv$event)))

# 1b: Type-specific KM — survival restricted to each check-in subtype. ---------
cat("\n  1b. Type-specific (no group stratification):\n")

subtypes_map <- list(Evening = "evening", Momentary = "random", Voluntary = "quick")

surv_by_type <- lapply(names(subtypes_map), function(lbl) {
  code         <- subtypes_map[[lbl]]
  ci_dates_sub <- resp %>%
    filter(subtype == code) %>%
    group_by(participant_id) %>%
    summarise(dates = list(sort(unique(date))), .groups = "drop")

  # First-gap on subtype-only dates
  sd <- .first_gap_surv(users, ci_dates_sub, disengagement_gap, study_end, study_window)

  stopifnot("no NA event (type)"          = !any(is.na(sd$event)))
  stopifnot("no neg survival_days (type)" = all(sd$survival_days >= 0))

  km_t   <- survfit(Surv(survival_days, event) ~ 1, data = sd)
  km_end <- summary(km_t, times = study_window, extend = TRUE)
  n_no   <- sum(!users$participant_id %in% ci_dates_sub$participant_id)
  cat(sprintf("    %s: events=%d (%.1f%%)  retention@day%d=%.1f%%  no_%s_CI=%d\n",
              lbl, sum(sd$event), 100 * mean(sd$event), study_window,
              if (length(km_end$surv)) round(100 * km_end$surv, 1) else NA_real_,
              lbl, n_no))
  list(label = lbl, km = km_t, data = sd)
})
names(surv_by_type) <- names(subtypes_map)

# 1c: Sensitivity — inactivity threshold comparison (7 / 14 / 28 days). --------
cat("\n  1c. Sensitivity: inactivity threshold comparison:\n")

sensitivity_gaps <- c("7 days" = 7L, "14 days" = 14L, "28 days" = 28L)

surv_sens_list <- lapply(names(sensitivity_gaps), function(lbl) {
  gap <- sensitivity_gaps[[lbl]]
  sd  <- .first_gap_surv(users, ci_dates_all, gap, study_end, study_window)
  km_s   <- survfit(Surv(survival_days, event) ~ 1, data = sd)
  lr_sg  <- survdiff(Surv(survival_days, event) ~ pain_group_broad, data = sd)
  lr_p_s <- 1 - pchisq(lr_sg$chisq, length(lr_sg$n) - 1)
  med    <- surv_median(km_s)
  cat(sprintf("    %s: events=%d (%.1f%%)  median_surv=%s  Healthy vs Pain p=%.4f\n",
              lbl, sum(sd$event), 100 * mean(sd$event),
              if (is.na(med$median)) sprintf(">%d", study_window) else sprintf("%.0f", med$median),
              lr_p_s))
  list(label = lbl, gap = gap, km = km_s, data = sd, lr_p = lr_p_s)
})
names(surv_sens_list) <- names(sensitivity_gaps)

# Export the per-participant event data for every retention definition. The
# first-gap rule, the window conventions and the censoring are all applied by
# .first_gap_surv() above; exporting its output lets R/20_stats_manifest.R run
# the log-rank tests and hazard ratios for all six definitions on exactly these
# event times instead of re-deriving them.
{
  .supp <- file.path(TABLE_DIR, "supplementary")
  dir.create(.supp, showWarnings = FALSE, recursive = TRUE)
  .ev <- dplyr::bind_rows(
    lapply(names(surv_sens_list), function(l)
      surv_sens_list[[l]]$data %>%
        dplyr::transmute(definition = paste0("threshold: ", l),
                         participant_id, pain_group_broad, survival_days, event)),
    lapply(names(surv_by_type), function(l)
      surv_by_type[[l]]$data %>%
        dplyr::transmute(definition = paste0("check-in type: ", l),
                         participant_id, pain_group_broad, survival_days, event)))
  readr::write_csv(.ev, file.path(.supp, "retention_event_definitions.csv"))
  cat(sprintf("    \u2713 supplementary/retention_event_definitions.csv (%d rows, %d definitions)\n",
              nrow(.ev), dplyr::n_distinct(.ev$definition)))
}

# Validation: 14d sensitivity must reproduce primary user_surv exactly
stopifnot("14d sensitivity == primary user_surv" = {
  d14   <- surv_sens_list[["14 days"]]$data %>% select(participant_id, ev14 = event, sd14 = survival_days)
  dprim <- user_surv                        %>% select(participant_id, evp  = event, sdp  = survival_days)
  comp  <- inner_join(d14, dprim, by = "participant_id")
  all(comp$ev14 == comp$evp) && all(comp$sd14 == comp$sdp)
})
cat("  ✓ 14-day sensitivity reproduces primary survival data exactly\n")

# Monotonicity: stricter threshold → more events
.ev_vec <- sapply(surv_sens_list, function(x) sum(x$data$event))
stopifnot("events decrease with looser threshold" = all(diff(.ev_vec) < 0))
cat(sprintf("  ✓ Event counts monotone [%s]\n", paste(.ev_vec, collapse = " > ")))

# ============================================================================
# SECTION 2: GROUP DIFFERENCES (Healthy vs Pain)
# ============================================================================
cat(sprintf("\n%s\nSECTION 2: GROUP DIFFERENCES (Healthy vs Pain)\n%s\n\n",
            strrep("=", 70), strrep("=", 70)))

# 2a: Primary — all types, 14d, Healthy vs Pain --------------------------------
km_broad     <- survfit(Surv(survival_days, event) ~ pain_group_broad, data = user_surv)
lr_broad     <- survdiff(Surv(survival_days, event) ~ pain_group_broad, data = user_surv)
lr_p         <- 1 - pchisq(lr_broad$chisq, length(lr_broad$n) - 1)
med_broad    <- surv_median(km_broad)
km_broad_end <- summary(km_broad, times = study_window, extend = TRUE)
surv_healthy <- round(100 * km_broad_end$surv[grepl("Healthy", km_broad_end$strata)], 1)
surv_pain    <- round(100 * km_broad_end$surv[grepl("Pain",    km_broad_end$strata)], 1)
if (length(surv_healthy) == 0) surv_healthy <- NA_real_
if (length(surv_pain)    == 0) surv_pain    <- NA_real_

cat(sprintf("  2a. All types (14d): chi2=%.2f, df=%d, p=%.4f\n",
            lr_broad$chisq, length(lr_broad$n) - 1, lr_p))
cat(sprintf("      Day-%d: Healthy=%.1f%%  Pain=%.1f%%\n",
            study_window, surv_healthy, surv_pain))

# 2b: Type × group — each check-in type, Healthy vs Pain ----------------------
cat("\n  2b. Type × group:\n")
km_type_grp_list <- lapply(names(subtypes_map), function(lbl) {
  sd     <- surv_by_type[[lbl]]$data
  km_g   <- survfit(Surv(survival_days, event) ~ pain_group_broad, data = sd)
  lr_g   <- survdiff(Surv(survival_days, event) ~ pain_group_broad, data = sd)
  lr_p_g <- 1 - pchisq(lr_g$chisq, length(lr_g$n) - 1)
  cat(sprintf("    %s: chi2=%.2f, df=%d, p=%.4f\n",
              lbl, lr_g$chisq, length(lr_g$n) - 1, lr_p_g))
  list(label = lbl, km = km_g, data = sd, lr_p = lr_p_g)
})
names(km_type_grp_list) <- names(subtypes_map)

# 2c: Sensitivity × group — robustness of Healthy vs Pain log-rank result -----
cat("\n  2c. Sensitivity × group:\n")
km_sens_grp_list <- lapply(names(sensitivity_gaps), function(lbl) {
  sd      <- surv_sens_list[[lbl]]$data
  km_sg   <- survfit(Surv(survival_days, event) ~ pain_group_broad, data = sd)
  lr_sg   <- survdiff(Surv(survival_days, event) ~ pain_group_broad, data = sd)
  lr_p_sg <- 1 - pchisq(lr_sg$chisq, length(lr_sg$n) - 1)
  cat(sprintf("    %s: chi2=%.2f, df=%d, p=%.4f\n",
              lbl, lr_sg$chisq, length(lr_sg$n) - 1, lr_p_sg))
  list(label = lbl, km = km_sg, data = sd, lr_p = lr_p_sg)
})
names(km_sens_grp_list) <- names(sensitivity_gaps)

# ============================================================================
# COX PH MODEL (pain_group_broad + age + sex)
# ============================================================================
if (!HAS_RESTRICTED) {
  cat("\n── Cox PH Model ──\n")
  cat("  SKIPPED: needs data/restricted/p1_baseline.csv (age, sex).\n")
  cat("  Not produced: supplementary/retention_cox.csv, and the Cox rows\n")
  cat("  of the statistics manifest. See data/restricted/README_restricted.md.\n\n")
} else {
  cat("\n── Cox PH Model ──\n")

  # Join baseline data with survival data
  surv_cox <- user_surv %>%
    left_join(baseline %>% select(participant_id, age, sex), by = "participant_id") %>%
    mutate(
      pain_group_broad = factor(pain_group_broad, levels = c("Healthy", "Pain")),
      sex = factor(sex, levels = c("Female", "Male"))
    )

  cat(sprintf("  Cox data: %d participants with age/sex\n", sum(!is.na(surv_cox$age))))

  # Full model with pain_group_broad + age + sex
  cox_formula <- Surv(survival_days, event) ~ pain_group_broad + age + sex
  cox_fit     <- coxph(cox_formula, data = surv_cox)
  cox_sum     <- summary(cox_fit)
  cat("  Cox PH summary:\n")
  print(cox_sum)

  cox_tbl <- tibble(
    term  = rownames(cox_sum$coefficients),
    HR    = round(cox_sum$conf.int[, "exp(coef)"], 3),
    lower = round(cox_sum$conf.int[, "lower .95"], 3),
    upper = round(cox_sum$conf.int[, "upper .95"], 3),
    p     = round(cox_sum$coefficients[, "Pr(>|z|)"], 4)
  )
  write_csv(cox_tbl, file.path(TABLE_DIR, "supplementary", "retention_cox.csv"))
  cat(sprintf("  ✓ supplementary/retention_cox.csv (%d rows)\n", nrow(cox_tbl)))
}

# ============================================================================
# KM VERIFICATION (4 checks)
# ============================================================================
cat(sprintf("\n%s\nKM VERIFICATION\n%s\n\n", strrep("=", 70), strrep("=", 70)))

# V1: n_risk cross-check -------------------------------------------------------
cat("V1. n_risk cross-check (survfit n.risk vs manual count):\n")
.ck_times  <- c(1, 7, 14, 30, 60, 90, study_window)
.km_cksum  <- summary(km_overall, times = .ck_times, extend = TRUE)
.nrisk_km  <- as.integer(.km_cksum$n.risk)
.nrisk_man <- sapply(.ck_times, function(t) sum(user_surv$survival_days >= t, na.rm = TRUE))
for (i in seq_along(.ck_times)) {
  cat(sprintf("  t=%3d: n_risk=%3d  manual=%3d  %s\n",
              .ck_times[i], .nrisk_km[i], .nrisk_man[i],
              if (.nrisk_km[i] == .nrisk_man[i]) "✓" else "✗ MISMATCH"))
}
stopifnot("n_risk matches manual count at all timepoints" = all(.nrisk_km == .nrisk_man))
cat("  ✓ All n_risk values match manual count\n")

# V2: Product-limit formula cross-check ----------------------------------------
cat("\nV2. Product-limit S(t) = ∏(1 - d_i/n_i) cross-check:\n")
.km_ev <- data.frame(
  time     = km_overall$time[km_overall$n.event > 0],
  n_risk   = km_overall$n.risk[km_overall$n.event > 0],
  n_event  = km_overall$n.event[km_overall$n.event > 0],
  surv_km  = km_overall$surv[km_overall$n.event > 0]
)
.surv_manual <- cumprod(1 - .km_ev$n_event / .km_ev$n_risk)
.max_diff    <- max(abs(.surv_manual - .km_ev$surv_km))
cat(sprintf("  Event times: %d  |  Max |S_manual - S_survfit|: %.2e  %s\n",
            nrow(.km_ev), .max_diff, if (.max_diff < 1e-10) "✓" else "✗ MISMATCH"))
stopifnot("product-limit formula matches survfit" = .max_diff < 1e-10)
cat("  ✓ Product-limit formula correct\n")

# V3: Per-user spot check -------------------------------------------------------
cat("\nV3. Per-user spot check (first-gap algorithm):\n")

.spot_ids <- unique(c(
  # 1 censored (active throughout)
  user_surv %>% filter(event == 0, survival_days == study_window) %>%
    slice(1) %>% pull(participant_id),
  # 1 early event (dropped out within 14d)
  user_surv %>% filter(event == 1, survival_days <= 14) %>%
    slice(1) %>% pull(participant_id),
  # 1 late event
  user_surv %>% filter(event == 1, survival_days > 60, survival_days < study_window) %>%
    slice(1) %>% pull(participant_id)
))
.spot_ids <- .spot_ids[!is.na(.spot_ids)]

.n_fail <- 0L
for (uid in .spot_ids) {
  row    <- user_surv %>% filter(participant_id == uid)
  ci_u   <- sort(unique(resp$date[resp$participant_id == uid]))
  wend_u <- pmin(study_end, row$enroll_date[[1]] + study_window)

  if (length(ci_u) == 0) {
    exp_sd <- 0L; exp_ev <- 1L
  } else {
    gaps_u <- c(as.numeric(diff(ci_u)), as.numeric(wend_u - max(ci_u)))
    fl_u   <- which(gaps_u >= disengagement_gap)[1]
    if (!is.na(fl_u)) {
      exp_sd <- as.integer(pmin(as.numeric(ci_u[fl_u] - row$enroll_date[[1]]), study_window))
      exp_ev <- 1L
    } else {
      exp_sd <- as.integer(pmin(as.numeric(max(ci_u) - row$enroll_date[[1]]), study_window))
      exp_ev <- 0L
    }
  }
  ok <- (row$survival_days[[1]] == exp_sd) && (row$event[[1]] == exp_ev)
  if (!ok) .n_fail <- .n_fail + 1L

  type_lbl <- if (row$event[[1]] == 0) "censored" else
              if (row$survival_days[[1]] <= 14) "early-event" else "late-event"
  gaps_display <- if (length(ci_u) > 0)
    c(as.numeric(diff(ci_u)), as.numeric(wend_u - max(ci_u))) else numeric(0)
  cat(sprintf("  [%s] %-11s  n_ci=%3d  SD=%3d  ev=%d  gaps=[%s%s]\n",
              if (ok) "✓" else "✗", type_lbl,
              length(ci_u), row$survival_days[[1]], row$event[[1]],
              paste(head(round(gaps_display), 7), collapse = ","),
              if (length(gaps_display) > 7) ",..." else ""))
}
stopifnot("all spot-checks pass" = .n_fail == 0L)
cat(sprintf("  ✓ All %d spot-checks pass\n", length(.spot_ids)))

# V4: Log-rank O vs E events table ---------------------------------------------
cat("\nV4. Log-rank O vs E (Healthy vs Pain):\n")
.o_h <- sum(user_surv$event[user_surv$pain_group_broad == "Healthy"])
.o_p <- sum(user_surv$event[user_surv$pain_group_broad == "Pain"])
.n_h <- sum(user_surv$pain_group_broad == "Healthy")
.n_p <- sum(user_surv$pain_group_broad == "Pain")
.exp_vec <- lr_broad$exp
if (!is.null(names(.exp_vec)) && any(grepl("Healthy", names(.exp_vec)))) {
  .e_h <- .exp_vec[grepl("Healthy", names(.exp_vec))][[1]]
  .e_p <- .exp_vec[grepl("Pain",    names(.exp_vec))][[1]]
} else {
  .lvls <- levels(factor(user_surv$pain_group_broad))
  .e_h  <- .exp_vec[[ which(.lvls == "Healthy") ]]
  .e_p  <- .exp_vec[[ which(.lvls == "Pain") ]]
}
cat(sprintf("  Group    N    O     E     (O-E)^2/E\n"))
cat(sprintf("  Healthy %3d  %3d  %5.1f   %7.3f\n", .n_h, .o_h, .e_h, (.o_h - .e_h)^2 / .e_h))
cat(sprintf("  Pain    %3d  %3d  %5.1f   %7.3f\n", .n_p, .o_p, .e_p, (.o_p - .e_p)^2 / .e_p))
cat(sprintf("  chi2=%.4f  p=%.4f\n", lr_broad$chisq, lr_p))
cat("  ✓ Log-rank O/E table complete\n")

# ============================================================================
# TABLE 4: RETENTION SUMMARY
# ============================================================================
cat("\n── Building Table 4 ──\n")

# Helper: extract median survival with 95% CI
.get_median_ci <- function(km) {
  med <- surv_median(km)
  if (is.na(med$median)) {
    "Not reached"
  } else {
    lower_str <- if (is.na(med$lower)) "NA" else sprintf("%.0f", med$lower)
    upper_str <- if (is.na(med$upper)) "NA" else sprintf("%.0f", med$upper)
    sprintf("%.0f (%s–%s)", med$median, lower_str, upper_str)
  }
}

# Helper: extract retention at day 122 with 95% CI
.get_retention_ci <- function(km) {
  kend <- summary(km, times = study_window, extend = TRUE)
  if (length(kend$surv) == 0) return("—")
  sprintf("%.1f (%.1f–%.1f)", 
          100 * kend$surv, 100 * kend$lower, 100 * kend$upper)
}

# Helper: build row
.get_row <- function(km, label, data, lr_p_val = NA_real_) {
  tibble(
    Analysis = label,
    N = nrow(data),
    `Events (%)` = sprintf("%d (%.1f%%)", sum(data$event), 100 * mean(data$event)),
    `Median survival, days (95% CI)` = .get_median_ci(km),
    `Retention at day 122, % (95% CI)` = .get_retention_ci(km),
    `Log-rank p` = if (!is.na(lr_p_val)) sprintf("%.3f", lr_p_val) else "—"
  )
}

# Section header row
.section_row <- function(label) {
  tibble(
    Analysis = label, N = NA_integer_, `Events (%)` = "", 
    `Median survival, days (95% CI)` = "",
    `Retention at day 122, % (95% CI)` = "", `Log-rank p` = ""
  )
}

# Build table
table4 <- bind_rows(
  # Primary 14-day threshold
  .section_row("Primary (14-day threshold)"),
  .get_row(km_overall, "Overall", user_surv),
  .get_row(survfit(Surv(survival_days, event) ~ 1,
                   data = user_surv %>% filter(pain_group_broad == "Healthy")),
           "Healthy", user_surv %>% filter(pain_group_broad == "Healthy"), lr_p),
  .get_row(survfit(Surv(survival_days, event) ~ 1,
                   data = user_surv %>% filter(pain_group_broad == "Pain")),
           "Pain", user_surv %>% filter(pain_group_broad == "Pain")),

  # By check-in type
  .section_row("By check-in type (14-day threshold)"),
  .get_row(surv_by_type$Evening$km, "Evening",
           surv_by_type$Evening$data, km_type_grp_list$Evening$lr_p),
  .get_row(surv_by_type$Momentary$km, "Momentary",
           surv_by_type$Momentary$data, km_type_grp_list$Momentary$lr_p),
  .get_row(surv_by_type$Voluntary$km, "Voluntary",
           surv_by_type$Voluntary$data, km_type_grp_list$Voluntary$lr_p),

  # Sensitivity analysis
  .section_row("Sensitivity (threshold variation)"),
  .get_row(surv_sens_list[["7 days"]]$km, "7-day threshold",
           surv_sens_list[["7 days"]]$data, surv_sens_list[["7 days"]]$lr_p),
  .get_row(surv_sens_list[["14 days"]]$km, "14-day threshold",
           surv_sens_list[["14 days"]]$data, surv_sens_list[["14 days"]]$lr_p),
  .get_row(surv_sens_list[["28 days"]]$km, "28-day threshold",
           surv_sens_list[["28 days"]]$data, surv_sens_list[["28 days"]]$lr_p)
)

write_csv(table4, file.path(TABLE_DIR, "table4_retention.csv"))
cat(sprintf("  ✓ table4_retention.csv (%d rows)\n", nrow(table4)))

# Export supplementary tables
SUPP_DIR <- file.path(TABLE_DIR, "supplementary")
if (!dir.exists(SUPP_DIR)) dir.create(SUPP_DIR, recursive = TRUE)

km_tbl_by_type <- bind_rows(lapply(surv_by_type, function(kd) {
  s <- summary(kd$km, times = c(7, 14, 30, 60, 90, study_window), extend = TRUE)
  tibble(
    subtype  = kd$label,
    time     = s$time,
    n_risk   = s$n.risk,
    survival = round(s$surv, 3),
    lower_95 = round(s$lower, 3),
    upper_95 = round(s$upper, 3)
  )
}))
write_csv(km_tbl_by_type, file.path(SUPP_DIR, "retention_km_by_type.csv"))
cat(sprintf("  ✓ supplementary/retention_km_by_type.csv (%d rows)\n", nrow(km_tbl_by_type)))

km_tbl_sensitivity <- bind_rows(lapply(surv_sens_list, function(kd) {
  s <- summary(kd$km, times = c(7, 14, 30, 60, 90, study_window), extend = TRUE)
  tibble(
    threshold = kd$label,
    time      = s$time,
    n_risk    = s$n.risk,
    survival  = round(s$surv, 3),
    lower_95  = round(s$lower, 3),
    upper_95  = round(s$upper, 3)
  )
}))
write_csv(km_tbl_sensitivity, file.path(SUPP_DIR, "retention_km_sensitivity.csv"))

# ============================================================================
# EVENT ONSET / CONFIRMATION / CENSORING DATES (R2-02)
# ============================================================================
# Reviewer 2 asked us to clarify the event-onset, confirmation and censoring
# dates. Three distinct quantities, reported here explicitly:
#   onset        = last check-in before the first qualifying gap (the event time
#                  used in all KM and Cox models)
#   confirmation = onset + disengagement_gap (the day the gap becomes a
#                  qualifying gap; the first day we could KNOW about the event)
#   censoring    = last check-in, or the window end for those still active
# An onset is ascertainable only when confirmation <= study_window.
ascert <- user_surv %>%
  mutate(
    onset_day        = ifelse(event == 1, survival_days + 1, NA_integer_),
    confirmation_day = ifelse(event == 1, survival_days + 1 + disengagement_gap, NA_integer_),
    censor_day       = ifelse(event == 0, survival_days + 1, NA_integer_),
    ascertainable    = ifelse(event == 1, confirmation_day <= study_window, NA)
  )

ascert_summary <- tibble::tibble(
  quantity = c(
    "Observation window (days)",
    "Disengagement gap required (days)",
    "Latest ascertainable onset (study day)",
    "Latest onset actually observed (study day)",
    "Events with onset in days 1-28",
    "Events with onset in days 29-56",
    "Events with onset in days 57-84",
    "Events with onset in days 85-108",
    "Events with onset after day 108 (structurally impossible)",
    "Participants censored at window end",
    "Disengaged participants who later re-engaged"
  ),
  value = c(
    study_window,
    disengagement_gap,
    ASCERT_CEILING + 1,
    max(ascert$onset_day, na.rm = TRUE),
    sum(ascert$onset_day <= 28, na.rm = TRUE),
    sum(ascert$onset_day > 28 & ascert$onset_day <= 56, na.rm = TRUE),
    sum(ascert$onset_day > 56 & ascert$onset_day <= 84, na.rm = TRUE),
    sum(ascert$onset_day > 84 & ascert$onset_day <= 108, na.rm = TRUE),
    sum(ascert$onset_day > 108, na.rm = TRUE),
    sum(ascert$event == 0),
    n_reengagers
  )
)

write_csv(ascert_summary, file.path(SUPP_DIR, "stable1_retention_ascertainment.csv"))
write_csv(
  ascert %>% select(participant_id, pain_group_broad, event,
                    onset_day, confirmation_day, censor_day, ascertainable),
  file.path(SUPP_DIR, "retention_event_dates.csv")
)
cat("  \u2713 stable1_retention_ascertainment.csv / retention_event_dates.csv\n")

# Retention at the ascertainment ceiling vs at the window end. These are
# numerically identical whenever no event falls between them, which is the
# case here -- reporting the ceiling therefore costs nothing.
.km_at <- function(t) {
  i <- max(which(km_overall$time <= t))
  sprintf("%.1f%% (95%% CI %.1f-%.1f)",
          100 * km_overall$surv[i], 100 * km_overall$lower[i], 100 * km_overall$upper[i])
}
cat(sprintf("  Retention at ceiling (day %d): %s\n", ASCERT_CEILING + 1,
            .km_at(ASCERT_CEILING + 1)))
cat(sprintf("  Retention at window end (day %d): %s\n", study_window,
            .km_at(study_window)))
cat(sprintf("  ✓ supplementary/retention_km_sensitivity.csv (%d rows)\n", nrow(km_tbl_sensitivity)))

# ============================================================================
# FIGURE 5: RETENTION CURVES (4-panel: A=overall, B=type, C=sensitivity, D=group)
# ============================================================================
cat("\n── Building Figure 5 ──\n")

# Extract KM data for plotting
extract_km_data <- function(fit, strata_name = NULL, strata_prefix = NULL) {
  df <- data.frame(
    time = fit$time,
    surv = fit$surv,
    lower = fit$lower,
    upper = fit$upper,
    n.risk = fit$n.risk,
    n.event = fit$n.event
  )

  if (!is.null(fit$strata)) {
    strata <- rep(names(fit$strata), fit$strata)
    if (!is.null(strata_prefix)) {
      df$strata <- gsub(paste0("^", strata_prefix, "="), "", strata)
    } else {
      df$strata <- strata
    }
  } else if (!is.null(strata_name)) {
    df$strata <- strata_name
  }

  # Add time 0 (for each stratum if stratified)
  strata_vals <- if (!is.null(fit$strata)) unique(df$strata) else strata_name
  t0 <- do.call(rbind, lapply(strata_vals, function(s) {
    data.frame(time = 0, surv = 1, lower = 1, upper = 1,
               n.risk = NA, n.event = 0, strata = s)
  }))
  rbind(t0, df)
}

# ============================================================================
# ASCERTAINMENT CEILING (R2-02)
# ============================================================================
# A disengagement onset is only ascertainable if the full `disengagement_gap`
# fits inside the observation window. The event is dated at the last check-in
# BEFORE the gap, and the final gap is (window_end - last_ci) where
# window_end = enroll_date + (study_window - 1). So an onset at day t is
# observable only if (study_window - 1) - t >= disengagement_gap, i.e.
#
#     t <= (study_window - 1) - disengagement_gap = 107   -> study day 108
#
# No event can be DATED after this day by construction. The flat tail of the
# curve beyond it therefore carries no information about participant behaviour
# and must not be read as a behavioural steady state. We shade that region on
# every panel and report retention at the ceiling rather than at day 122.
# Reusable layers marking the structurally uninformative region
ceiling_layers <- function(label = TRUE) {
  ly <- list(
    annotate("rect", xmin = ASCERT_CEILING, xmax = study_window,
             ymin = 0, ymax = 100, fill = "grey55", alpha = 0.18),
    annotate("segment", x = ASCERT_CEILING, xend = ASCERT_CEILING,
             y = 0, yend = 100, linetype = "dotted",
             colour = "grey25", linewidth = 0.7)
  )
  if (label) {
    ly <- c(ly, list(
      annotate("text", x = ASCERT_CEILING - 2, y = 96,
               label = "no events datable \u2192", hjust = 1,
               size = 4.2, colour = "grey25")
    ))
  }
  ly
}

# ── Panel A: Overall KM curve ─────────────────────────────────────────────
cat("  Panel A: Overall retention...\n")
km_overall_df <- extract_km_data(km_overall, "Overall")

p5a <- ggplot(km_overall_df, aes(x = time, y = surv * 100)) +
  geom_ribbon(aes(ymin = lower * 100, ymax = upper * 100),
              fill = CHECKIN_TYPE_COLORS["Total"], alpha = 0.3) +
  geom_step(colour = CHECKIN_TYPE_COLORS["Total"], linewidth = 1.2) +
  ceiling_layers(label = TRUE) +
  scale_x_continuous(breaks = seq(0, 120, 30), limits = c(0, 122), expand = c(0.01, 0)) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(25, 100, 25), expand = c(0.02, 0)) +
  labs(x = "Days since enrollment",
       y = "Retention probability (%)",
       tag = "A",
       ) +
  theme_paper(base_size = 16) +
  theme(
    plot.tag = element_text(face = "bold", size = 22),
    plot.title = element_text(size = 20, face = "bold"),
    axis.title = element_text(size = 17),
    axis.text = element_text(size = 14),
    legend.position = "none",
    aspect.ratio = 0.85
  )

# ── Panel B: Retention by check-in type ───────────────────────────────────
cat("  Panel B: Retention by check-in type...\n")

# Combine type-specific KM data
km_type_df <- bind_rows(lapply(names(surv_by_type), function(nm) {
  extract_km_data(surv_by_type[[nm]]$km, strata_name = nm)
}))
km_type_df$strata <- factor(km_type_df$strata,
                             levels = c("Evening", "Momentary", "Voluntary"))

p5b <- ggplot(km_type_df, aes(x = time, y = surv * 100,
                               colour = strata)) +
  geom_step(linewidth = 1.2) +
  ceiling_layers(label = FALSE) +
  scale_colour_manual(values = CHECKIN_TYPE_COLORS[c("Evening", "Momentary", "Voluntary")],
                       name = NULL) +
  scale_x_continuous(breaks = seq(0, 120, 30), limits = c(0, 122), expand = c(0.01, 0)) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(25, 100, 25), expand = c(0.02, 0)) +
  labs(x = "Days since enrollment",
       y = "Retention probability (%)",
       tag = "B",
       ) +
  theme_paper(base_size = 16) +
  theme(
    plot.tag = element_text(face = "bold", size = 22),
    plot.title = element_text(size = 20, face = "bold"),
    axis.title = element_text(size = 17),
    axis.text = element_text(size = 14),
    legend.position = "bottom",
    legend.text = element_text(size = 13),
    legend.key.width = unit(1.5, "cm"),
    aspect.ratio = 0.85
  )

# ── Panel C: Sensitivity analysis (7/14/28-day threshold) ─────────────────
cat("  Panel C: Sensitivity analysis...\n")

# Combine sensitivity KM data
km_sens_df <- bind_rows(lapply(names(surv_sens_list), function(nm) {
  extract_km_data(surv_sens_list[[nm]]$km, strata_name = nm)
}))
km_sens_df$strata <- factor(km_sens_df$strata,
                             levels = c("7 days", "14 days", "28 days"))

SENSITIVITY_COLORS <- c("7 days" = "#E69F00", "14 days" = "#2E4A6B", "28 days" = "#009E73")

# Each inactivity threshold has its OWN ascertainment ceiling: an onset at day t
# is datable only if (study_window - 1) - t >= threshold. Shading a single
# ceiling here would misrepresent the 7-day curve, which legitimately carries
# events past the 14-day ceiling. We therefore mark all three.
sens_ceilings <- tibble::tibble(
  strata  = names(SENSITIVITY_COLORS),
  thresh  = c(7, 14, 28)
) %>%
  mutate(ceiling = (study_window - 1) - thresh)

p5c <- ggplot(km_sens_df, aes(x = time, y = surv * 100,
                               colour = strata)) +
  geom_step(linewidth = 1.2) +
  geom_vline(data = sens_ceilings,
             aes(xintercept = ceiling, colour = strata),
             linetype = "dotted", linewidth = 0.7, show.legend = FALSE) +
  scale_colour_manual(values = SENSITIVITY_COLORS, name = NULL) +
  scale_x_continuous(breaks = seq(0, 120, 30), limits = c(0, 122), expand = c(0.01, 0)) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(25, 100, 25), expand = c(0.02, 0)) +
  labs(x = "Days since enrollment",
       y = "Retention probability (%)",
       tag = "C",
       ) +
  theme_paper(base_size = 16) +
  theme(
    plot.tag = element_text(face = "bold", size = 22),
    plot.title = element_text(size = 20, face = "bold"),
    axis.title = element_text(size = 17),
    axis.text = element_text(size = 14),
    legend.position = "bottom",
    legend.text = element_text(size = 13),
    legend.key.width = unit(1.5, "cm"),
    aspect.ratio = 0.85
  )

# ── Panel D: Healthy vs Pain ──────────────────────────────────────────────
cat("  Panel D: Healthy vs Pain...\n")
km_group_df <- extract_km_data(km_broad, strata_prefix = "pain_group_broad")
km_group_df$strata <- factor(km_group_df$strata, levels = c("Healthy", "Pain"))

p5d <- ggplot(km_group_df, aes(x = time, y = surv * 100,
                                colour = strata, fill = strata)) +
  geom_ribbon(aes(ymin = lower * 100, ymax = upper * 100),
              alpha = 0.2, colour = NA) +
  geom_step(linewidth = 1.2) +
  ceiling_layers(label = FALSE) +
  scale_colour_manual(values = PAIN_GROUP_COLORS, name = NULL) +
  scale_fill_manual(values = PAIN_GROUP_COLORS, guide = "none") +
  scale_x_continuous(breaks = seq(0, 120, 30), limits = c(0, 122), expand = c(0.01, 0)) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(25, 100, 25), expand = c(0.02, 0)) +
  annotate("text", x = 5, y = 8,
           label = sprintf("p = %.3f", lr_p),
           size = 4, hjust = 0) +
  labs(x = "Days since enrollment",
       y = "Retention probability (%)",
       tag = "D",
       ) +
  theme_paper(base_size = 16) +
  theme(
    plot.tag = element_text(face = "bold", size = 22),
    plot.title = element_text(size = 20, face = "bold"),
    axis.title = element_text(size = 17),
    axis.text = element_text(size = 14),
    legend.position = "bottom",
    legend.text = element_text(size = 13),
    legend.key.width = unit(1.5, "cm"),
    aspect.ratio = 0.85
  )

# ── Combine 4 panels in 2×2 layout ────────────────────────────────────────
cat("  Combining 4 panels...\n")
fig5 <- (p5a + p5b) / (p5c + p5d)

save_figure(fig5, "fig4_retention", width = 14, height = 14)

# ============================================================================
# SUMMARY
# ============================================================================
cat("\n── Retention Summary ──\n")
cat(sprintf("  Overall retention at day %d: %.1f%%\n", study_window, surv_pct))
cat(sprintf("  Disengaged: %d (%.1f%%)\n", n_events, 100 * mean(user_surv$event)))
cat(sprintf("  Re-engagers: %d (%.1f%% of disengaged)\n", n_reengagers, pct_reengagers))
cat("\n  By Pain Group:\n")
cat(sprintf("    Healthy: %.1f%% retained (n=%d)\n", surv_healthy, .n_h))
cat(sprintf("    Pain: %.1f%% retained (n=%d)\n", surv_pain, .n_p))
cat(sprintf("    Log-rank p = %.4f\n", lr_p))
cat("\n  Cox PH (Pain vs Healthy):\n")
  if (exists("cox_tbl")) {
  cat(sprintf("    HR = %.3f (95%% CI: %.3f–%.3f), p = %.4f\n",
              cox_tbl$HR[1], cox_tbl$lower[1], cox_tbl$upper[1], cox_tbl$p[1]))
  } else {
    cat("  Cox PH: skipped (needs data/restricted/p1_baseline.csv)\n")
  }

cat(sprintf("\n  %s\n  04_retention.R complete\n  %s\n",
            strrep("=", 70), strrep("=", 70)))

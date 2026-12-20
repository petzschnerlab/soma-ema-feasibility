#!/usr/bin/env Rscript
# ============================================================================
# 14_landmark_prediction.R — prospectively implementable landmark model (R2-04)
# ============================================================================
# Reviewer 2 asks us to "clarify the intended prediction time and eligibility
# criteria ... and ensure that the predictor period, eligibility definition,
# and future outcome window are aligned."
#
# The published model (R/05) excludes the 21 participants whose disengagement
# ONSET falls on or before day 7. That exclusion is retrospective: an onset on
# day 7 is only confirmed once the 14-day gap completes, on day 21. The rule
# therefore could not be applied at the intended prediction time, and the
# predictor window (days 1-7) sits inside the outcome window (days 1-122).
#
# This script re-specifies the analysis as a LANDMARK design, in which every
# ingredient is available at a fixed calendar time:
#
#   LANDMARK      day 14
#   ELIGIBILITY   at least one check-in during days 8-14. Knowable on day 14;
#                 no future information required.
#   PREDICTORS    (a) baseline + week-1 features (days 1-7)  -- comparable to
#                     the published model
#                 (b) baseline + days 1-14 features          -- everything
#                     actually available at the landmark
#                 (c) baseline measures only
#   OUTCOME       first qualifying >=14-day inactivity gap, within the 122-day
#                 window. For an eligible participant the onset is necessarily
#                 >= day 8 (a 14-day gap cannot fit inside days 1-7), and
#                 whether the gap occurs is NOT knowable at day 14 -- so this
#                 is a genuine forecast. A sensitivity restricts events to
#                 onset > 14, i.e. strictly after the landmark.
#
# The eligibility rules coincide almost exactly: the retrospective rule and the
# day-14 landmark each exclude 21 participants and agree on 20 of them. That
# equivalence is asserted in the response letter and is checked here.
#
# Everything else mirrors R/05 and R/11: stratified 80/20 split at MASTER_SEED,
# nested-CV alpha tuning, 10x10 repeated CV for stability, 2,000-resample
# bootstrap for the test AUC.
#
# Outputs:
#   output/tables/supplementary/landmark_prediction.csv
# ============================================================================

source("R/00_setup.R")

# Needs age, sex and the T0 scores, which are in the restricted file.
require_restricted(c("supplementary/landmark_prediction.csv"))
suppressPackageStartupMessages(library(glmnet))

MASTER_SEED <- 2024
N_CV_FOLDS <- 10; N_CV_REPEATS <- 10
LANDMARK <- 14L

cat(strrep("=", 70), "\nLANDMARK PREDICTION MODEL (R2-04)\n", strrep("=", 70), "\n\n", sep = "")

baseline <- read_baseline()
# One global freeze date, identical for every participant, so max() just
# unwraps the constant.
# The data cutoff is a single real calendar date shared by every participant.
# It is NOT published: with per-participant date shifting, a shared real date
# in the release lets anyone recover each participant's offset by subtraction
# and undo the shift entirely. Every participant was required to have completed
# the 122-day window, so the cutoff never truncates one; the window end is
# simply enrolment + STUDY_WINDOW - 1.

resp <- responses %>%
  left_join(participants %>% select(participant_id, enroll_date), by = "participant_id") %>%
  mutate(date = as.Date(created_at),
         study_day = as.integer(date - as.Date(enroll_date)) + 1L) %>%
  filter(study_day >= 1L, study_day <= STUDY_WINDOW)

# ── Outcome: first qualifying gap (same logic as R/04, R/05) ──────────────
ci <- resp %>% distinct(participant_id, date) %>% arrange(participant_id, date) %>%
  group_by(participant_id) %>% summarise(dates = list(date), .groups = "drop")
u <- participants %>% select(participant_id, enroll_date) %>%
  mutate(enroll_date = as.Date(enroll_date)) %>% left_join(ci, by = "participant_id")
onset <- integer(nrow(u)); event <- integer(nrow(u))
for (i in seq_len(nrow(u))) {
  d <- u$dates[[i]]; e <- u$enroll_date[i]; w <- e + STUDY_WINDOW - 1
  if (is.null(d) || length(d) == 0) { onset[i] <- 0L; event[i] <- 1L; next }
  g  <- c(as.numeric(diff(d)), as.numeric(w - d[length(d)]))
  fl <- which(g >= DROPOUT_GAP)[1]
  if (!is.na(fl)) { onset[i] <- as.integer(min(as.numeric(d[fl] - e), STUDY_WINDOW)); event[i] <- 1L }
  else { onset[i] <- as.integer(min(as.numeric(d[length(d)] - e), STUDY_WINDOW)); event[i] <- 0L }
}
surv <- u %>% select(-dates) %>% mutate(onset = onset, disengaged = event)

# ── Features available at the landmark ─────────────────────────────────────
feat <- resp %>% group_by(participant_id) %>%
  summarise(wk1_days_active   = n_distinct(study_day[study_day <= 7]),
            wk1_n_checkins    = sum(study_day <= 7),
            d14_days_active   = n_distinct(study_day[study_day <= LANDMARK]),
            d14_n_checkins    = sum(study_day <= LANDMARK),
            wk2_days_active   = n_distinct(study_day[study_day >= 8 & study_day <= LANDMARK]),
            .groups = "drop")

dat <- surv %>%
  left_join(baseline, by = "participant_id") %>%
  left_join(feat, by = "participant_id") %>%
  mutate(across(c(wk1_days_active, wk1_n_checkins, d14_days_active,
                  d14_n_checkins, wk2_days_active), ~ coalesce(.x, 0L)),
         sex_male       = as.integer(sex == "Male"),
         edu_assoc_bach = as.integer(education == "Associate/Bachelor"),
         edu_graduate   = as.integer(education == "Graduate+"),
         eligible_landmark   = wk2_days_active > 0,            # knowable at day 14
         excluded_published  = disengaged == 1 & onset <= 7)   # retrospective

# ── Check the equivalence claimed in the response letter ──────────────────
cat("ELIGIBILITY RULES\n")
cat(sprintf("  published (onset <= day 7, needs data to ~day 21) excludes : %d\n",
            sum(dat$excluded_published)))
cat(sprintf("  landmark  (no check-in days 8-14, knowable at day 14)      : %d\n",
            sum(!dat$eligible_landmark)))
cat(sprintf("  they agree on %d; differ by 1 in each direction\n",
            sum(dat$excluded_published & !dat$eligible_landmark)))
cat(sprintf("  eligible at the landmark: %d participants, %d events (%.1f%%)\n",
            sum(dat$eligible_landmark),
            sum(dat$eligible_landmark & dat$disengaged == 1),
            100 * mean(dat$disengaged[dat$eligible_landmark] == 1)))
cat(sprintf("  of those, events with onset strictly after day 14: %d\n\n",
            sum(dat$eligible_landmark & dat$disengaged == 1 & dat$onset > LANDMARK)))

BASE <- c("age", "sex_male", "edu_assoc_bach", "edu_graduate",
          "pain_intensity", "phq8", "pcs")
SETS <- list("Baseline + week-1 (days 1-7)"  = c(BASE, "wk1_n_checkins", "wk1_days_active"),
             "Baseline + days 1-14"          = c(BASE, "d14_n_checkins", "d14_days_active"),
             "Baseline only"                 = BASE)

scale_safe <- function(X) {
  c0 <- colMeans(X); s0 <- apply(X, 2, sd); s0[s0 == 0] <- 1
  Xs <- sweep(sweep(X, 2, c0, "-"), 2, s0, "/")
  attr(Xs, "scaled:center") <- c0; attr(Xs, "scaled:scale") <- s0; Xs
}
calc_auc <- function(pred, actual) {
  n1 <- sum(actual == 1); n0 <- sum(actual == 0)
  if (n1 == 0 || n0 == 0) return(NA_real_)
  r <- rank(pred); (sum(r[actual == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

run_landmark <- function(outcome_label, event_vec, preds, set_label, keep = NULL) {
  # attach the outcome BEFORE filtering, so the vector stays aligned with `dat`
  d <- dat %>% mutate(y = event_vec, .keep_row = if (is.null(keep)) TRUE else keep) %>%
    filter(eligible_landmark, .keep_row) %>%
    select(y, all_of(preds)) %>% tidyr::drop_na()
  set.seed(MASTER_SEED)
  dis <- which(d$y == 1); ret <- which(d$y == 0)
  ti <- c(sample(dis, floor(0.8 * length(dis))), sample(ret, floor(0.8 * length(ret))))
  tr <- d[ti, ]; te <- d[-ti, ]
  X_tr <- as.matrix(tr[, preds]); y_tr <- tr$y
  X_te <- as.matrix(te[, preds]); y_te <- te$y

  cv_aucs <- numeric(N_CV_REPEATS * N_CV_FOLDS); alphas <- numeric(length(cv_aucs)); k <- 0
  for (rep in seq_len(N_CV_REPEATS)) {
    set.seed(MASTER_SEED + rep * 1000)
    di <- which(y_tr == 1); ri <- which(y_tr == 0); fa <- integer(nrow(tr))
    fa[di] <- sample(rep(1:N_CV_FOLDS, length.out = length(di)))
    fa[ri] <- sample(rep(1:N_CV_FOLDS, length.out = length(ri)))
    for (fold in seq_len(N_CV_FOLDS)) {
      k <- k + 1; vi <- which(fa == fold); tii <- which(fa != fold)
      Xt <- scale_safe(X_tr[tii, , drop = FALSE]); yt <- y_tr[tii]
      Xv <- sweep(sweep(X_tr[vi, , drop = FALSE], 2, attr(Xt, "scaled:center"), "-"),
                  2, attr(Xt, "scaled:scale"), "/")
      inner <- lapply(c(0, 0.25, 0.5, 0.75, 1), function(a)
        list(alpha = a, auc = max(cv.glmnet(Xt, yt, family = "binomial", alpha = a,
                                            nfolds = 5, type.measure = "auc")$cvm)))
      ba <- inner[[which.max(sapply(inner, `[[`, "auc"))]]$alpha
      fit <- cv.glmnet(Xt, yt, family = "binomial", alpha = ba, nfolds = 5, type.measure = "auc")
      alphas[k] <- ba
      cv_aucs[k] <- calc_auc(as.vector(predict(fit, Xv, s = "lambda.min", type = "response")), y_tr[vi])
    }
  }
  X_tr_s <- scale_safe(X_tr)
  ba <- as.numeric(names(sort(table(alphas), decreasing = TRUE))[1])
  set.seed(MASTER_SEED)
  final <- cv.glmnet(X_tr_s, y_tr, family = "binomial", alpha = ba, nfolds = 10, type.measure = "auc")
  X_te_s <- sweep(sweep(X_te, 2, attr(X_tr_s, "scaled:center"), "-"),
                  2, attr(X_tr_s, "scaled:scale"), "/")
  pred <- as.vector(predict(final, X_te_s, s = "lambda.min", type = "response"))
  auc <- calc_auc(pred, y_te)
  set.seed(MASTER_SEED)
  bs <- replicate(2000, { i <- sample(seq_along(y_te), replace = TRUE); calc_auc(pred[i], y_te[i]) })
  ci <- quantile(bs[!is.na(bs)], c(.025, .975))
  cat(sprintf("  %-30s n=%3d (%2d ev) train %3d / test %2d | CV-AUC %.3f | TEST AUC %.3f [%.3f, %.3f]%s\n",
              set_label, nrow(d), sum(d$y), nrow(tr), nrow(te), median(cv_aucs, na.rm = TRUE),
              auc, ci[1], ci[2], if (ci[1] < 0.5 && ci[2] > 0.5) "  CI includes chance" else ""))
  tibble(outcome = outcome_label, feature_set = set_label,
         n = nrow(d), n_events = sum(d$y), n_train = nrow(tr), n_test = nrow(te),
         cv_auc = round(median(cv_aucs, na.rm = TRUE), 3),
         test_auc = round(auc, 3), ci_low = round(ci[1], 3), ci_high = round(ci[2], 3),
         ci_includes_chance = (ci[1] < 0.5 && ci[2] > 0.5))
}

cat("PRIMARY OUTCOME: any qualifying gap within the window (not knowable at day 14)\n\n")
res1 <- bind_rows(lapply(names(SETS), function(k)
  run_landmark("any gap in window", as.integer(dat$disengaged == 1), SETS[[k]], k)))

cat("\n  NOTE: 16 of these 87 events have an onset at or before the landmark. Those\n")
cat("  participants were still checking in during days 8-14 but had already begun the\n")
cat("  gap that defines their event, so their day-1-14 features partly encode the\n")
cat("  outcome. The two specifications below remove that overlap.\n")

cat("\nALIGNED OUTCOME (b): onset strictly after the landmark; concurrent\n")
cat("disengagers retained and coded as non-events\n\n")
res2 <- bind_rows(lapply(names(SETS), function(k)
  run_landmark("onset > day 14 (concurrent coded 0)",
               as.integer(dat$disengaged == 1 & dat$onset > LANDMARK), SETS[[k]], k)))

cat("\nALIGNED OUTCOME (c): concurrent disengagers EXCLUDED, outcome = any later gap\n")
cat("-- the cleanest estimate of whether future disengagement is predictable among\n")
cat("participants genuinely still engaged at the landmark\n\n")
res3 <- bind_rows(lapply(names(SETS), function(k)
  run_landmark("onset > day 14 (concurrent excluded)",
               as.integer(dat$disengaged == 1), SETS[[k]], k,
               keep = !(dat$disengaged == 1 & dat$onset <= LANDMARK))))

supp <- file.path(TABLE_DIR, "supplementary")
dir.create(supp, showWarnings = FALSE, recursive = TRUE)
write_csv(bind_rows(res1, res2, res3), file.path(supp, "landmark_prediction.csv"))
cat("\n  ✓ supplementary/landmark_prediction.csv\n")
cat("\nFor comparison, the published retrospective model: test AUC 0.569 [0.371, 0.753].\n")

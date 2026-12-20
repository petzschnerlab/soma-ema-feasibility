#!/usr/bin/env Rscript
# ============================================================================
# 11_prediction_feature_sets.R — baseline surveys vs baseline + week-1 behaviour
# ============================================================================
# Reviewer 1 asks us to acknowledge that the baseline surveys were largely
# ineffective at predicting who disengages. R/05_prediction.R fits a single
# model containing BOTH baseline measures and first-week behavioural features,
# so it cannot answer that question on its own: its AUC of 0.57 is a property
# of the combined feature set.
#
# This script isolates the contribution by replicating R/05_prediction.R
# exactly — same sample, same locked 80/20 split, same nested-CV alpha tuning,
# same 2,000-resample bootstrap — and refitting on two feature sets:
#
#   BASELINE  7 predictors : age, sex, education x2, pain intensity, PHQ-8, PCS
#   FULL      9 predictors : baseline + week-1 check-ins, week-1 days active
#
# Both models use the SAME rows and the SAME test partition, so the held-out
# AUCs are directly comparable and their difference can be bootstrapped
# pairwise on shared resamples.
#
# The result is not the expected one: baseline-only scores HIGHER on the
# held-out set (0.64) than the full model (0.57), while cross-validation
# favours the full model (0.70 vs 0.61). With 39 held-out participants and 18
# events, both confidence intervals include chance and the difference between
# the two is not distinguishable from zero. The honest conclusion is that this
# sample supports neither individual-level prediction nor a ranking of feature
# sets — which is a stronger answer to the reviewer than the one we assumed.
#
# GUARD: the FULL model must reproduce the published Test AUC = 0.569 and
# CV-AUC = 0.696. The script stops if it does not, so that any drift in the
# upstream pipeline is caught here rather than silently changing the letter.
#
# Runtime: ~4 minutes (two 10x10 repeated-CV loops with inner alpha tuning).
#
# Outputs:
#   output/tables/supplementary/prediction_feature_sets.csv
# ============================================================================

source("R/00_setup.R")

# Needs age, sex and the T0 scores, which are in the restricted file.
require_restricted(c("supplementary/prediction_feature_sets.csv"))
suppressPackageStartupMessages(library(glmnet))

MASTER_SEED  <- 2024
N_CV_FOLDS   <- 10
N_CV_REPEATS <- 10

baseline <- read_baseline()
# One global freeze date, identical for every participant, so max() just
# unwraps the constant.
# The data cutoff is a single real calendar date shared by every participant.
# It is NOT published: with per-participant date shifting, a shared real date
# in the release lets anyone recover each participant's offset by subtraction
# and undo the shift entirely. Every participant was required to have completed
# the 122-day window, so the cutoff never truncates one; the window end is
# simply enrolment + STUDY_WINDOW - 1.

# ── Rebuild the modelling sample exactly as R/05_prediction.R does ─────────
ci_dates <- responses %>% mutate(date = as.Date(created_at)) %>%
  distinct(participant_id, date) %>% arrange(participant_id, date) %>%
  group_by(participant_id) %>% summarise(dates = list(date), .groups = "drop")

u <- participants %>% select(participant_id, enroll_date) %>%
  mutate(enroll_date = as.Date(enroll_date)) %>% left_join(ci_dates, by = "participant_id")

surv_days <- integer(nrow(u)); events <- integer(nrow(u))
for (i in seq_len(nrow(u))) {
  d <- u$dates[[i]]; e <- u$enroll_date[i]
  w <- e + STUDY_WINDOW - 1
  if (is.null(d) || length(d) == 0) { surv_days[i] <- 0L; events[i] <- 1L; next }
  g  <- c(as.numeric(diff(d)), as.numeric(w - d[length(d)]))
  fl <- which(g >= DROPOUT_GAP)[1]
  if (!is.na(fl)) {
    surv_days[i] <- as.integer(min(as.numeric(d[fl] - e), STUDY_WINDOW)); events[i] <- 1L
  } else {
    surv_days[i] <- as.integer(min(as.numeric(d[length(d)] - e), STUDY_WINDOW)); events[i] <- 0L
  }
}
surv <- u %>% mutate(survival_days = surv_days, disengaged = events) %>% select(-dates)

week1 <- responses %>% mutate(date = as.Date(created_at)) %>%
  filter(study_day >= 1, study_day <= 7) %>% group_by(participant_id) %>%
  summarise(week1_days_active = n_distinct(date), week1_n_checkins = n(), .groups = "drop")

ml_data <- surv %>%
  left_join(baseline, by = "participant_id") %>%
  left_join(week1, by = "participant_id") %>%
  mutate(across(c(week1_days_active, week1_n_checkins), ~ coalesce(.x, 0L)),
         sex_male       = as.integer(sex == "Male"),
         edu_assoc_bach = as.integer(education == "Associate/Bachelor"),
         edu_graduate   = as.integer(education == "Graduate+")) %>%
  filter(survival_days > 7 | disengaged == 0)

PRED_FULL     <- c("age", "sex_male", "edu_assoc_bach", "edu_graduate",
                   "pain_intensity", "phq8", "pcs",
                   "week1_n_checkins", "week1_days_active")
PRED_BASELINE <- setdiff(PRED_FULL, c("week1_n_checkins", "week1_days_active"))

ml_complete <- ml_data %>% select(disengaged, all_of(PRED_FULL)) %>% drop_na()
cat(sprintf("\nModelling sample: N = %d (disengaged %d) — script reports 192 / 87\n",
            nrow(ml_complete), sum(ml_complete$disengaged)))
stopifnot(nrow(ml_complete) == 192, sum(ml_complete$disengaged) == 87)

# ── Locked 80/20 split, identical for both feature sets ───────────────────
set.seed(MASTER_SEED)
dis <- which(ml_complete$disengaged == 1); ret <- which(ml_complete$disengaged == 0)
train_idx <- c(sample(dis, floor(0.8 * length(dis))),
               sample(ret, floor(0.8 * length(ret))))
train_data <- ml_complete[train_idx, ]; test_data <- ml_complete[-train_idx, ]
cat(sprintf("Train N = %d | Test N = %d (disengaged %d)\n\n",
            nrow(train_data), nrow(test_data), sum(test_data$disengaged)))

scale_safe <- function(X) {
  ctr <- colMeans(X, na.rm = TRUE); scl <- apply(X, 2, sd, na.rm = TRUE)
  scl[scl == 0] <- 1
  Xs <- sweep(sweep(X, 2, ctr, "-"), 2, scl, "/")
  attr(Xs, "scaled:center") <- ctr; attr(Xs, "scaled:scale") <- scl; Xs
}
calc_auc <- function(pred, actual) {
  n1 <- sum(actual == 1); n0 <- sum(actual == 0)
  if (n1 == 0 || n0 == 0) return(NA_real_)
  r <- rank(pred); (sum(r[actual == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

#' Run the published pipeline on one feature set
run_model <- function(predictors, label) {
  cat(sprintf("--- %s (%d predictors) ---\n", label, length(predictors)))
  X_tr <- as.matrix(train_data[, predictors]); y_tr <- train_data$disengaged
  X_te <- as.matrix(test_data[, predictors]);  y_te <- test_data$disengaged
  n_tr <- nrow(train_data)

  cv_aucs <- numeric(N_CV_REPEATS * N_CV_FOLDS); alphas <- numeric(length(cv_aucs))
  nz <- matrix(0, nrow = length(cv_aucs), ncol = length(predictors),
               dimnames = list(NULL, predictors))
  k <- 0
  for (rep in seq_len(N_CV_REPEATS)) {
    set.seed(MASTER_SEED + rep * 1000)
    di <- which(y_tr == 1); ri <- which(y_tr == 0)
    fa <- integer(n_tr)
    fa[di] <- sample(rep(1:N_CV_FOLDS, length.out = length(di)))
    fa[ri] <- sample(rep(1:N_CV_FOLDS, length.out = length(ri)))
    for (fold in seq_len(N_CV_FOLDS)) {
      k <- k + 1
      vi <- which(fa == fold); ti <- which(fa != fold)
      Xt <- scale_safe(X_tr[ti, , drop = FALSE]); yt <- y_tr[ti]
      Xv <- sweep(sweep(X_tr[vi, , drop = FALSE], 2, attr(Xt, "scaled:center"), "-"),
                  2, attr(Xt, "scaled:scale"), "/")
      inner <- lapply(c(0, 0.25, 0.5, 0.75, 1.0), function(a) {
        f <- cv.glmnet(Xt, yt, family = "binomial", alpha = a, nfolds = 5, type.measure = "auc")
        list(alpha = a, auc = max(f$cvm))
      })
      ba <- inner[[which.max(sapply(inner, `[[`, "auc"))]]$alpha
      fit <- cv.glmnet(Xt, yt, family = "binomial", alpha = ba, nfolds = 5, type.measure = "auc")
      cf <- as.vector(coef(fit, s = "lambda.min"))[-1]
      nz[k, ] <- as.integer(cf != 0); alphas[k] <- ba
      cv_aucs[k] <- calc_auc(as.vector(predict(fit, Xv, s = "lambda.min", type = "response")),
                             y_tr[vi])
    }
  }
  cv_med <- median(cv_aucs, na.rm = TRUE); cv_iqr <- quantile(cv_aucs, c(.25, .75), na.rm = TRUE)

  X_tr_s <- scale_safe(X_tr)
  best_alpha <- as.numeric(names(sort(table(alphas), decreasing = TRUE))[1])
  set.seed(MASTER_SEED)
  final <- cv.glmnet(X_tr_s, y_tr, family = "binomial", alpha = best_alpha,
                     nfolds = 10, type.measure = "auc")
  X_te_s <- sweep(sweep(X_te, 2, attr(X_tr_s, "scaled:center"), "-"),
                  2, attr(X_tr_s, "scaled:scale"), "/")
  pred <- as.vector(predict(final, X_te_s, s = "lambda.min", type = "response"))
  auc  <- calc_auc(pred, y_te)
  set.seed(MASTER_SEED)
  bs <- replicate(2000, { i <- sample(seq_along(y_te), replace = TRUE); calc_auc(pred[i], y_te[i]) })
  ci <- quantile(bs[!is.na(bs)], c(.025, .975))
  fc <- as.vector(coef(final, s = "lambda.min"))[-1]

  cat(sprintf("  CV-AUC   %.3f (IQR %.3f-%.3f) | alpha %.2f\n", cv_med, cv_iqr[1], cv_iqr[2], best_alpha))
  cat(sprintf("  TEST AUC %.3f (95%% CI %.3f-%.3f) | non-zero coefs %d/%d\n\n",
              auc, ci[1], ci[2], sum(fc != 0), length(predictors)))
  list(label = label, pred = pred, auc = auc, ci = ci, cv_med = cv_med, cv_iqr = cv_iqr,
       stability = round(100 * colMeans(nz), 0), y = y_te)
}

cat(strrep("=", 70), "\nOPTION A — baseline-only vs baseline + week-1 behaviour\n",
    strrep("=", 70), "\n\n", sep = "")
full <- run_model(PRED_FULL, "FULL (published model)")
base <- run_model(PRED_BASELINE, "BASELINE SURVEYS ONLY")

stopifnot("full-model test AUC drifted from the published 0.569" =
            abs(full$auc - 0.569) < 0.002,
          "full-model CV-AUC drifted from the published 0.696" =
            abs(full$cv_med - 0.696) < 0.002)

cat("REPLICATION CHECK against published values (0.569 test / 0.696 CV):\n")
cat(sprintf("  test AUC %.3f %s | CV-AUC %.3f %s\n\n", full$auc,
            ifelse(abs(full$auc - 0.569) < 0.002, "OK", "*** MISMATCH ***"),
            full$cv_med, ifelse(abs(full$cv_med - 0.696) < 0.002, "OK", "*** MISMATCH ***")))

set.seed(MASTER_SEED)
y <- full$y
d <- replicate(2000, {
  i <- sample(seq_along(y), replace = TRUE)
  calc_auc(full$pred[i], y[i]) - calc_auc(base$pred[i], y[i])
})
d <- d[!is.na(d)]; dci <- quantile(d, c(.025, .975))
cat("PAIRED DIFFERENCE, same test set and same bootstrap resamples:\n")
cat(sprintf("  full - baseline = %+.3f (95%% CI %+.3f to %+.3f), P(full > baseline) = %.2f\n\n",
            mean(d), dci[1], dci[2], mean(d > 0)))

cat("Predictor selection frequency (% of 100 CV fits):\n")
for (p in PRED_FULL)
  cat(sprintf("  %-18s full %3d%%   baseline %s\n", p, full$stability[[p]],
              ifelse(p %in% PRED_BASELINE, sprintf("%3d%%", base$stability[[p]]), "  --")))

# ============================================================================
# WRITE SUPPLEMENTARY TABLE
# ============================================================================
supp_dir <- file.path(TABLE_DIR, "supplementary")
dir.create(supp_dir, showWarnings = FALSE, recursive = TRUE)

out <- tibble(
  model = c("Baseline + week-1 (published)", "Baseline surveys only"),
  n_predictors   = c(length(PRED_FULL), length(PRED_BASELINE)),
  n_train        = nrow(train_data),
  n_test         = nrow(test_data),
  n_test_events  = sum(test_data$disengaged),
  cv_auc_median  = round(c(full$cv_med, base$cv_med), 3),
  cv_auc_q25     = round(c(full$cv_iqr[1], base$cv_iqr[1]), 3),
  cv_auc_q75     = round(c(full$cv_iqr[2], base$cv_iqr[2]), 3),
  test_auc       = round(c(full$auc, base$auc), 3),
  test_ci_low    = round(c(full$ci[1], base$ci[1]), 3),
  test_ci_high   = round(c(full$ci[2], base$ci[2]), 3),
  test_ci_width  = round(c(diff(full$ci), diff(base$ci)), 3),
  ci_includes_chance = c(full$ci[1] < 0.5 & full$ci[2] > 0.5,
                         base$ci[1] < 0.5 & base$ci[2] > 0.5),
  delta_auc_vs_baseline = c(round(mean(d), 3), NA_real_),
  delta_ci_low          = c(round(dci[1], 3), NA_real_),
  delta_ci_high         = c(round(dci[2], 3), NA_real_),
  p_full_better         = c(round(mean(d > 0), 3), NA_real_)
)
write_csv(out, file.path(supp_dir, "prediction_feature_sets.csv"))
cat("\n  \u2713 supplementary/prediction_feature_sets.csv\n")

cat("\n", strrep("=", 70), "\n", sep = "")
cat("Neither feature set achieved discrimination distinguishable from chance,\n")
cat("and the held-out sample cannot rank them.\n")

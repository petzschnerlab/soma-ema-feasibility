#!/usr/bin/env Rscript
# ============================================================================
# 05_prediction.R — Figure 6: Machine Learning Prediction of Disengagement
# ============================================================================
# Elastic Net logistic regression for predicting disengagement.
#
# METHODOLOGY (Best Practice):
#   1. Single stratified 80/20 train/test split (test set LOCKED)
#   2. Stability analysis via 10×10 repeated CV on TRAINING SET ONLY
#   3. Hyperparameter tuning within each CV fold (nested CV concept)
#   4. Final model trained on full training set
#   5. Test set used ONCE at the end for unbiased AUC estimate
#
# Model: Elastic Net (glmnet) with 10 baseline + week-1 predictors
# Outcome: Disengagement (≥14-day gap using first-gap method)
#
# Figure 6 panels:
#   A: ROC curve with bootstrap 95% CI (on test set)
#   B: Standardized coefficients (from final model, with CV stability bands)
#   C: Baseline predictor comparison (Disengaged vs Retained)
#   D: Week-1 behavioral predictor comparison (Disengaged vs Retained)
#
# Outputs:
#   output/figures/sfig2_prediction.png/.pdf
#   output/tables/supplementary/prediction_summary.csv
#   output/tables/supplementary/prediction_coefficients.csv
#   output/tables/supplementary/prediction_at_risk.csv
# ============================================================================

source("R/00_setup.R")

# Needs age, sex and the T0 scores, which are in the restricted file.
require_restricted(c("output/figures/sfig2_prediction (S-Figure 2)",
                     "supplementary/prediction_*.csv (S-Tables 2-3)",
                     "supplementary/prediction_modelling_sample.csv"))

suppressPackageStartupMessages({
  library(glmnet)
})

# Reproducibility
MASTER_SEED <- 2024
N_CV_FOLDS  <- 10    # K-fold CV
N_CV_REPEATS <- 10   # Repeated CV for stability

cat("Figure 6: ML Prediction of Disengagement\n")
cat(strrep("-", 60), "\n\n")

# ============================================================================
# PHASE A: DATA PREPARATION
# ============================================================================
cat("Phase A: Data Preparation\n\n")

baseline <- read_baseline()
cat(sprintf("  Baseline predictors: %d participants\n", nrow(baseline)))

# ── Compute survival (first-gap method) ────────────────────────────────────
cat("  Computing survival (first-gap method)...\n")

resp <- responses %>% mutate(date = as.Date(created_at))
users <- participants %>% mutate(enroll_date = as.Date(enroll_date))
study_end <- max(resp$date, na.rm = TRUE)

ci_dates_all <- resp %>%
  group_by(participant_id) %>%
  summarise(dates = list(sort(unique(date))), .groups = "drop")

.first_gap_surv <- function(users_tbl, ci_dates, threshold, study_end, study_window) {
  data <- users_tbl %>%
    left_join(ci_dates, by = "participant_id") %>%
    mutate(
      window_end = pmin(study_end, enroll_date + study_window - 1),
      dates = lapply(dates, function(d) {
        if (is.null(d) || (length(d) == 1 && is.na(d))) as.Date(character()) else as.Date(d)
      })
    )
  
  n <- nrow(data)
  surv_days <- integer(n)
  events <- integer(n)
  
  for (i in seq_len(n)) {
    d <- data$dates[[i]]; w <- data$window_end[[i]]; e <- data$enroll_date[[i]]
    if (length(d) == 0) { surv_days[i] <- 0L; events[i] <- 1L; next }
    all_gaps <- c(as.numeric(diff(d)), as.numeric(w - d[length(d)]))
    first_long <- which(all_gaps >= threshold)[1]
    if (!is.na(first_long)) {
      surv_days[i] <- as.integer(pmin(as.numeric(d[first_long] - e), study_window))
      events[i] <- 1L
    } else {
      surv_days[i] <- as.integer(pmin(as.numeric(d[length(d)] - e), study_window))
      events[i] <- 0L
    }
  }
  data %>% mutate(survival_days = surv_days, event = events) %>% select(-dates, -window_end)
}

user_surv <- .first_gap_surv(users, ci_dates_all, DROPOUT_GAP, study_end, STUDY_WINDOW)
cat(sprintf("    Disengaged: %d (%.1f%%)\n", sum(user_surv$event), 100 * mean(user_surv$event)))

# ── Week-1 compliance ──────────────────────────────────────────────────────
cat("  Computing week-1 compliance...\n")

week1_compliance <- resp %>%
  left_join(users %>% select(participant_id, enroll_date), by = "participant_id") %>%
  mutate(study_day = as.numeric(date - enroll_date) + 1) %>%
  filter(study_day >= 1, study_day <= 7) %>%
  group_by(participant_id) %>%
  summarise(week1_days_active = n_distinct(date), week1_n_checkins = n(), .groups = "drop") %>%
  mutate(week1_compliance = week1_days_active / 7)

week1_compliance <- users %>%
  select(participant_id) %>%
  left_join(week1_compliance, by = "participant_id") %>%
  mutate(
    week1_days_active = coalesce(week1_days_active, 0L),
    week1_n_checkins = coalesce(week1_n_checkins, 0L),
    week1_compliance = coalesce(week1_compliance, 0)
  )

cat(sprintf("    Mean week-1 compliance: %.1f%%\n", 100 * mean(week1_compliance$week1_compliance)))

# ── Build ML dataset ───────────────────────────────────────────────────────
cat("  Building ML dataset...\n")

ml_data <- user_surv %>%
  select(participant_id, survival_days, disengaged = event) %>%
  left_join(baseline, by = "participant_id") %>%
  left_join(week1_compliance, by = "participant_id") %>%
  mutate(
    sex_male = as.integer(sex == "Male"),
    edu_assoc_bach = as.integer(education == "Associate/Bachelor"),
    edu_graduate = as.integer(education == "Graduate+")
  ) %>%
  select(participant_id, disengaged, survival_days,
         age, sex_male, edu_assoc_bach, edu_graduate,
         pain_intensity, phq8, pcs,
         week1_compliance, week1_n_checkins, week1_days_active)

cat(sprintf("    Full sample: N = %d\n", nrow(ml_data)))

# Exclude week-1 disengagers
ml_data <- ml_data %>% filter(survival_days > 7 | disengaged == 0)
cat(sprintf("    After excluding week-1 disengagers: N = %d\n", nrow(ml_data)))

ml_data_complete <- ml_data %>% select(-participant_id, -survival_days) %>% drop_na()
# participant_id is dropped above, so capture the surviving ids in the SAME row order.
# train_idx indexes ml_data_complete, so any id lookup must use this vector -- not
# ml_data_cov, which retains the row drop_na() removed and is therefore offset by one.
ml_complete_ids <- ml_data$participant_id[
  complete.cases(ml_data %>% select(-participant_id, -survival_days))]
stopifnot(length(ml_complete_ids) == nrow(ml_data_complete))
cat(sprintf("    Complete cases: N = %d\n", nrow(ml_data_complete)))

# Export the modelling sample. The week-1 exclusion depends on survival_days as
# this script derives it, which is not reproducible from retention_event_dates
# alone; exporting the sample means R/20_stats_manifest.R reports the univariate
# tests on exactly the participants the figure and S-Results 1 describe.
{
  .supp <- file.path(TABLE_DIR, "supplementary")
  dir.create(.supp, showWarnings = FALSE, recursive = TRUE)
  readr::write_csv(
    ml_data_complete %>% mutate(participant_id = ml_complete_ids, .before = 1),
    file.path(.supp, "prediction_modelling_sample.csv"))
  cat(sprintf("    \u2713 supplementary/prediction_modelling_sample.csv (%d participants)\n",
              nrow(ml_data_complete)))
}
cat(sprintf("    Disengaged: %d (%.1f%%)\n", sum(ml_data_complete$disengaged), 
            100 * mean(ml_data_complete$disengaged)))

# ============================================================================
# PHASE A2: COLLINEARITY & CORRELATION DIAGNOSTICS
# ============================================================================
cat("\nPhase A2: Collinearity & Correlation Diagnostics\n\n")

predictors <- c("age", "sex_male", "edu_assoc_bach", "edu_graduate",
                "pain_intensity", "phq8", "pcs", 
                "week1_n_checkins", "week1_days_active")

predictor_labels <- c(
  age = "Age", sex_male = "Sex (Male)",
  edu_assoc_bach = "Edu (Assoc/Bach)", edu_graduate = "Edu (Graduate+)",
  pain_intensity = "Pain Intensity", phq8 = "Depression (PHQ-8)",
  pcs = "Pain Catast. (PCS)",
  week1_n_checkins = "W1 Check-ins",
  week1_days_active = "W1 Days Active"
)

X_all <- as.matrix(ml_data_complete[, predictors])

# ── Pairwise Pearson correlations ──────────────────────────────────────────
cat("  Pairwise Pearson correlations:\n")
cor_mat <- cor(X_all, use = "complete.obs")

# Print correlation matrix (upper triangle)
cat("  ")
cat(sprintf("%18s", predictor_labels[predictors]))
cat("\n")
for (i in seq_along(predictors)) {
  cat(sprintf("  %-18s", predictor_labels[predictors[i]]))
  for (j in seq_along(predictors)) {
    if (j < i) {
      cat(sprintf("%7.2f", cor_mat[i, j]))
    } else if (j == i) {
      cat("   1.00")
    } else {
      cat("      .")
    }
  }
  cat("\n")
}

# Flag high correlations (|r| > 0.7)
high_cor <- which(abs(cor_mat) > 0.7 & upper.tri(cor_mat), arr.ind = TRUE)
if (nrow(high_cor) > 0) {
  cat("\n  ⚠ High correlations (|r| > 0.7):\n")
  for (k in seq_len(nrow(high_cor))) {
    i <- high_cor[k, 1]; j <- high_cor[k, 2]
    cat(sprintf("    %s × %s: r = %.3f\n",
                predictor_labels[predictors[i]],
                predictor_labels[predictors[j]],
                cor_mat[i, j]))
  }
} else {
  cat("\n  ✓ No pairwise |r| > 0.7\n")
}

# ── VIF from logistic regression ───────────────────────────────────────────
cat("\n  Variance Inflation Factors (from logistic regression):\n")

vif_formula <- as.formula(paste("disengaged ~", paste(predictors, collapse = " + ")))
vif_fit <- glm(vif_formula, data = ml_data_complete, family = "binomial")

# Manual VIF: for each predictor, regress it on all others and compute 1/(1-R²)
vif_vals <- sapply(predictors, function(p) {
  others <- setdiff(predictors, p)
  f <- as.formula(paste(p, "~", paste(others, collapse = " + ")))
  lm_fit <- lm(f, data = ml_data_complete)
  r2 <- summary(lm_fit)$r.squared
  1 / (1 - r2)
})
names(vif_vals) <- predictors

vif_df <- tibble(
  predictor = predictors,
  label = predictor_labels[predictors],
  VIF = round(vif_vals, 2),
  tolerance = round(1 / vif_vals, 3)
) %>%
  arrange(desc(VIF))

for (i in seq_len(nrow(vif_df))) {
  flag <- if (vif_df$VIF[i] > 5) " ⚠ HIGH" else if (vif_df$VIF[i] > 2.5) " ⚡" else ""
  cat(sprintf("    %-20s VIF = %5.2f  (tolerance = %.3f)%s\n",
              vif_df$label[i], vif_df$VIF[i], vif_df$tolerance[i], flag))
}

cat(sprintf("\n  Max VIF: %.2f (%s)\n", max(vif_df$VIF), 
            vif_df$label[which.max(vif_df$VIF)]))
if (max(vif_df$VIF) < 5) {
  cat("  ✓ All VIFs < 5 — no severe multicollinearity\n")
} else {
  cat("  ⚠ VIF > 5 detected — consider removing or combining predictors\n")
}

# ── Export correlation & VIF tables ────────────────────────────────────────
cor_tbl <- as_tibble(cor_mat, rownames = "predictor") %>%
  mutate(predictor = predictor_labels[predictor])
names(cor_tbl)[-1] <- predictor_labels[predictors]

SUPP_DIR <- file.path(TABLE_DIR, "supplementary")
if (!dir.exists(SUPP_DIR)) dir.create(SUPP_DIR, recursive = TRUE)
write_csv(cor_tbl, file.path(SUPP_DIR, "prediction_correlations.csv"))
write_csv(vif_df, file.path(SUPP_DIR, "prediction_vif.csv"))
cat("  ✓ supplementary/prediction_correlations.csv\n")
cat("  ✓ supplementary/prediction_vif.csv\n")

# ============================================================================
# PHASE B: TRAIN/TEST SPLIT (TEST SET LOCKED)
# ============================================================================
cat("\nPhase B: Train/Test Split\n\n")

# Single stratified 80/20 split
set.seed(MASTER_SEED)
disengaged_idx <- which(ml_data_complete$disengaged == 1)
retained_idx <- which(ml_data_complete$disengaged == 0)

train_disengaged <- sample(disengaged_idx, floor(0.8 * length(disengaged_idx)))
train_retained <- sample(retained_idx, floor(0.8 * length(retained_idx)))
train_idx <- c(train_disengaged, train_retained)

train_data <- ml_data_complete[train_idx, ]
test_data <- ml_data_complete[-train_idx, ]

cat(sprintf("  Training set: N = %d (disengaged: %d, %.1f%%)\n", 
            nrow(train_data), sum(train_data$disengaged), 
            100 * mean(train_data$disengaged)))
cat(sprintf("  Test set:     N = %d (disengaged: %d, %.1f%%) 🔒 LOCKED\n", 
            nrow(test_data), sum(test_data$disengaged), 
            100 * mean(test_data$disengaged)))

# Prepare test set matrices (LOCKED - do not use until Phase E)
X_test <- as.matrix(test_data[, predictors])
y_test <- test_data$disengaged

# ============================================================================
# PHASE C: STABILITY ANALYSIS (TRAINING SET ONLY via Repeated K-fold CV)
# ============================================================================
cat("\nPhase C: Stability Analysis (Training Set Only)\n\n")

cat(sprintf("  Method: %d × %d-fold Repeated CV\n", N_CV_REPEATS, N_CV_FOLDS))
cat("  Test set remains LOCKED during this phase.\n\n")

# Safe scaling function
scale_safe <- function(X) {
  centers <- colMeans(X, na.rm = TRUE)
  scales <- apply(X, 2, sd, na.rm = TRUE)
  scales[scales == 0] <- 1
  X_scaled <- sweep(sweep(X, 2, centers, "-"), 2, scales, "/")
  attr(X_scaled, "scaled:center") <- centers
  attr(X_scaled, "scaled:scale") <- scales
  X_scaled
}

# AUC calculation
calc_auc <- function(pred, actual) {
  n1 <- sum(actual == 1); n0 <- sum(actual == 0)
  if (n1 == 0 || n0 == 0) return(NA_real_)
  ranks <- rank(pred)
  (sum(ranks[actual == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

# Storage for CV results
cv_results <- vector("list", N_CV_REPEATS * N_CV_FOLDS)
cv_aucs <- numeric(N_CV_REPEATS * N_CV_FOLDS)
cv_idx <- 0

X_train_full <- as.matrix(train_data[, predictors])
y_train_full <- train_data$disengaged
n_train <- nrow(train_data)

pb_width <- 50

for (rep in seq_len(N_CV_REPEATS)) {
  # Create fold assignments for this repeat
  set.seed(MASTER_SEED + rep * 1000)
  
  # Stratified fold assignment
  dis_idx <- which(y_train_full == 1)
  ret_idx <- which(y_train_full == 0)
  
  fold_assign <- integer(n_train)
  fold_assign[dis_idx] <- sample(rep(1:N_CV_FOLDS, length.out = length(dis_idx)))
  fold_assign[ret_idx] <- sample(rep(1:N_CV_FOLDS, length.out = length(ret_idx)))
  
  for (fold in seq_len(N_CV_FOLDS)) {
    cv_idx <- cv_idx + 1
    
    # Split into CV-train and CV-validation
    cv_val_idx <- which(fold_assign == fold)
    cv_train_idx <- which(fold_assign != fold)
    
    X_cv_train <- X_train_full[cv_train_idx, , drop = FALSE]
    y_cv_train <- y_train_full[cv_train_idx]
    X_cv_val <- X_train_full[cv_val_idx, , drop = FALSE]
    y_cv_val <- y_train_full[cv_val_idx]
    
    # Scale using CV-train statistics ONLY
    X_cv_train_scaled <- scale_safe(X_cv_train)
    X_cv_val_scaled <- sweep(sweep(X_cv_val, 2, 
                                    attr(X_cv_train_scaled, "scaled:center"), "-"),
                              2, attr(X_cv_train_scaled, "scaled:scale"), "/")
    
    # Tune alpha via inner CV (on CV-train only)
    mix_vals <- c(0, 0.25, 0.5, 0.75, 1.0)
    inner_cv <- lapply(mix_vals, function(alpha) {
      fit <- cv.glmnet(X_cv_train_scaled, y_cv_train, 
                       family = "binomial", alpha = alpha, 
                       nfolds = 5, type.measure = "auc")
      list(alpha = alpha, auc = max(fit$cvm))
    })
    best_alpha <- inner_cv[[which.max(sapply(inner_cv, `[[`, "auc"))]]$alpha
    
    # Fit model on CV-train with best alpha
    cv_fit <- cv.glmnet(X_cv_train_scaled, y_cv_train,
                        family = "binomial", alpha = best_alpha,
                        nfolds = 5, type.measure = "auc")
    
    # Extract coefficients
    coefs <- as.vector(coef(cv_fit, s = "lambda.min"))[-1]
    names(coefs) <- predictors
    
    # Predict on CV-validation (within training set)
    pred_val <- as.vector(predict(cv_fit, X_cv_val_scaled, s = "lambda.min", type = "response"))
    val_auc <- calc_auc(pred_val, y_cv_val)
    
    cv_aucs[cv_idx] <- val_auc
    cv_results[[cv_idx]] <- list(
      rep = rep, fold = fold, alpha = best_alpha,
      auc = val_auc, coefficients = coefs
    )
    
    # Progress bar
    pct <- cv_idx / (N_CV_REPEATS * N_CV_FOLDS)
    if (cv_idx %% 10 == 0 || cv_idx == N_CV_REPEATS * N_CV_FOLDS) {
      filled <- floor(pct * pb_width)
      bar <- paste0("[", strrep("=", filled), strrep(" ", pb_width - filled), "]")
      cat(sprintf("\r  %s %3d%%", bar, round(pct * 100)))
      if (cv_idx == N_CV_REPEATS * N_CV_FOLDS) cat("\n")
    }
  }
}

# ── Aggregate CV results ───────────────────────────────────────────────────
cat("\n  CV Results (Training Set Internal Validation):\n")
cv_auc_median <- median(cv_aucs, na.rm = TRUE)
cv_auc_iqr <- quantile(cv_aucs, c(0.25, 0.75), na.rm = TRUE)
cat(sprintf("    CV-AUC: %.2f (IQR: %.2f–%.2f)\n", cv_auc_median, cv_auc_iqr[1], cv_auc_iqr[2]))

# Coefficient stability across CV folds
coef_matrix <- do.call(rbind, lapply(cv_results, `[[`, "coefficients"))

coef_stability <- tibble(
  predictor = predictors,
  coef_median = apply(coef_matrix, 2, median),
  coef_q25 = apply(coef_matrix, 2, quantile, 0.25),
  coef_q75 = apply(coef_matrix, 2, quantile, 0.75),
  coef_mean = apply(coef_matrix, 2, mean),
  coef_sd = apply(coef_matrix, 2, sd),
  pct_nonzero = apply(coef_matrix != 0, 2, mean) * 100
) %>%
  mutate(
    predictor_label = case_when(
      predictor == "age" ~ "Age",
      predictor == "sex_male" ~ "Sex (Male)",
      predictor == "edu_assoc_bach" ~ "Education (Assoc/Bach)",
      predictor == "edu_graduate" ~ "Education (Graduate+)",
      predictor == "pain_intensity" ~ "Pain Intensity",
      predictor == "phq8" ~ "Depression (PHQ-8)",
      predictor == "pcs" ~ "Pain Catastrophizing",
      predictor == "week1_n_checkins" ~ "Week-1 Check-ins",
      predictor == "week1_days_active" ~ "Week-1 Days Active",
      TRUE ~ predictor
    ),
    direction = case_when(
      coef_median > 0.01 ~ "Risk (Dropout)",
      coef_median < -0.01 ~ "Protective (Retained)",
      TRUE ~ "Near Zero"
    )
  ) %>%
  arrange(coef_median)

n_stable <- sum(coef_stability$pct_nonzero > 50)
cat(sprintf("    Stable predictors (>50%% non-zero in CV): %d of %d\n\n", n_stable, length(predictors)))

cat("  Coefficient Stability (from CV on Training Set):\n")
for (i in seq_len(nrow(coef_stability))) {
  cat(sprintf("    %s: %.2f [%.2f, %.2f] (%.0f%% non-zero)\n",
              coef_stability$predictor_label[i],
              coef_stability$coef_median[i],
              coef_stability$coef_q25[i],
              coef_stability$coef_q75[i],
              coef_stability$pct_nonzero[i]))
}

# ============================================================================
# PHASE D: FINAL MODEL (FULL TRAINING SET)
# ============================================================================
cat("\nPhase D: Final Model (Full Training Set)\n\n")

# Scale full training set
X_train_scaled <- scale_safe(X_train_full)

# Select best alpha from CV results (most common)
all_alphas <- sapply(cv_results, `[[`, "alpha")
best_alpha <- as.numeric(names(sort(table(all_alphas), decreasing = TRUE))[1])
cat(sprintf("  Best alpha (most frequent in CV): %.2f\n", best_alpha))

# Fit final model on full training set
set.seed(MASTER_SEED)
final_cv <- cv.glmnet(X_train_scaled, y_train_full,
                      family = "binomial", alpha = best_alpha,
                      nfolds = 10, type.measure = "auc")

cat(sprintf("  Best lambda: %.4f\n", final_cv$lambda.min))

# Extract final coefficients
final_coef <- as.vector(coef(final_cv, s = "lambda.min"))[-1]
names(final_coef) <- predictors

final_coef_df <- tibble(
  predictor = predictors,
  coefficient = final_coef
) %>%
  left_join(coef_stability %>% select(predictor, predictor_label, pct_nonzero, coef_q25, coef_q75),
            by = "predictor") %>%
  mutate(
    direction = case_when(
      coefficient > 0.01 ~ "Risk (Dropout)",
      coefficient < -0.01 ~ "Protective (Retained)",
      TRUE ~ "Near Zero"
    )
  ) %>%
  arrange(coefficient)

n_nonzero <- sum(final_coef != 0)
cat(sprintf("  Non-zero coefficients: %d of %d\n\n", n_nonzero, length(predictors)))

cat("  Final Model Coefficients:\n")
for (i in seq_len(nrow(final_coef_df))) {
  if (final_coef_df$coefficient[i] != 0) {
    cat(sprintf("    %s: β = %.2f (CV stability: %.0f%% non-zero)\n",
                final_coef_df$predictor_label[i],
                final_coef_df$coefficient[i],
                final_coef_df$pct_nonzero[i]))
  }
}

# ============================================================================
# PHASE E: TEST SET EVALUATION (SINGLE USE)
# ============================================================================
cat("\nPhase E: Test Set Evaluation (SINGLE USE)\n\n")

cat("  🔓 Unlocking test set for final evaluation...\n\n")

# Scale test set using TRAINING set statistics
X_test_scaled <- sweep(sweep(X_test, 2, 
                              attr(X_train_scaled, "scaled:center"), "-"),
                        2, attr(X_train_scaled, "scaled:scale"), "/")

# Predict on test set
pred_test <- as.vector(predict(final_cv, X_test_scaled, s = "lambda.min", type = "response"))

# Calculate test AUC
test_auc <- calc_auc(pred_test, y_test)
cat(sprintf("  Test AUC: %.2f\n", test_auc))

# Bootstrap CI for test AUC
cat("  Bootstrap CI (2,000 resamples)...\n")
set.seed(MASTER_SEED)
n_boot <- 2000
boot_aucs <- replicate(n_boot, {
  idx <- sample(seq_len(length(y_test)), replace = TRUE)
  calc_auc(pred_test[idx], y_test[idx])
})
boot_aucs <- boot_aucs[!is.na(boot_aucs)]
auc_ci <- quantile(boot_aucs, c(0.025, 0.975))
cat(sprintf("    95%% CI: %.2f–%.2f\n", auc_ci[1], auc_ci[2]))

# ============================================================================
# PHASE E2: SECONDARY ANALYSIS — Predicting Temporal Coverage (continuous)
# ============================================================================
cat("\nPhase E2: Secondary Analysis — Predicting Temporal Coverage\n\n")

# Compute temporal coverage per user (proportion of study days with ≥1 check-in)
user_coverage <- resp %>%
  left_join(users %>% select(participant_id, enroll_date), by = "participant_id") %>%
  group_by(participant_id) %>%
  summarise(n_days_active = n_distinct(date), .groups = "drop") %>%
  right_join(users %>% select(participant_id), by = "participant_id") %>%
  mutate(n_days_active = coalesce(n_days_active, 0L)) %>%
  left_join(participants %>% select(participant_id, study_days), by = "participant_id") %>%
  mutate(temporal_coverage = n_days_active / study_days)

# Build regression dataset (same exclusions as primary: week-1 disengagers & complete cases)
ml_data_cov <- ml_data %>%
  left_join(user_coverage %>% select(participant_id, temporal_coverage), by = "participant_id") %>%
  filter(!is.na(temporal_coverage))

ml_cov_complete <- ml_data_cov %>% select(-survival_days) %>% drop_na()
cat(sprintf("  Sample: N = %d\n", nrow(ml_cov_complete)))

# Use the same train/test split as the primary model. train_idx holds row positions
# in ml_data_complete, so the ids must come from ml_complete_ids (built alongside it).
.train_ids <- ml_complete_ids[train_idx]
cov_train <- ml_cov_complete %>% filter(participant_id %in% .train_ids)
cov_test  <- ml_cov_complete %>% filter(!participant_id %in% .train_ids)
stopifnot("secondary split must match the primary split" =
            nrow(cov_train) == length(train_idx))

cat(sprintf("  Training: N = %d, Test: N = %d\n", nrow(cov_train), nrow(cov_test)))

X_cov_train <- as.matrix(cov_train[, predictors])
y_cov_train <- cov_train$temporal_coverage
X_cov_test  <- as.matrix(cov_test[, predictors])
y_cov_test  <- cov_test$temporal_coverage

# Scale using training set
X_cov_train_sc <- scale_safe(X_cov_train)
X_cov_test_sc  <- sweep(sweep(X_cov_test, 2,
                               attr(X_cov_train_sc, "scaled:center"), "-"),
                         2, attr(X_cov_train_sc, "scaled:scale"), "/")

# Fit elastic net (gaussian) with CV on training set
set.seed(MASTER_SEED)
cov_cv <- cv.glmnet(X_cov_train_sc, y_cov_train,
                    family = "gaussian", alpha = best_alpha,
                    nfolds = 10, type.measure = "mse")

# Predict on test set
pred_cov_test <- as.vector(predict(cov_cv, X_cov_test_sc, s = "lambda.min"))

# R² on test set
ss_res <- sum((y_cov_test - pred_cov_test)^2)
ss_tot <- sum((y_cov_test - mean(y_cov_test))^2)
r2_test <- 1 - ss_res / ss_tot

# RMSE
rmse_model <- sqrt(mean((y_cov_test - pred_cov_test)^2))
rmse_null  <- sqrt(mean((y_cov_test - mean(y_cov_train))^2))

cat(sprintf("  R² (test set): %.2f\n", r2_test))
cat(sprintf("  RMSE (model):  %.2f\n", rmse_model))
cat(sprintf("  RMSE (null):   %.2f\n", rmse_null))
cat(sprintf("  R² explained:  %.0f%%\n", r2_test * 100))

# Coefficients
cov_coef <- as.vector(coef(cov_cv, s = "lambda.min"))[-1]
names(cov_coef) <- predictors
n_nz_cov <- sum(cov_coef != 0)
cat(sprintf("  Non-zero coefficients: %d of %d\n", n_nz_cov, length(predictors)))
if (n_nz_cov > 0) {
  cat("  Coefficients:\n")
  for (p in predictors[cov_coef != 0]) {
    cat(sprintf("    %s: %.3f\n", predictor_labels[p], cov_coef[p]))
  }
}

# Add to summary table
secondary_tbl <- tibble(
  metric = c("Secondary_R2", "Secondary_RMSE_model", "Secondary_RMSE_null",
             "Secondary_N_train", "Secondary_N_test"),
  value = as.character(c(round(r2_test, 3), round(rmse_model, 3), round(rmse_null, 3),
            nrow(cov_train), nrow(cov_test)))
)

# ============================================================================
# PHASE F: FIGURE 6
# ============================================================================
cat("\nPhase F: Figure 6\n\n")

# ── Panel A: ROC Curve ─────────────────────────────────────────────────────
cat("  Panel A: ROC curve with bootstrap CI...\n")

thresholds <- sort(unique(c(0, pred_test, 1)))
roc_data <- tibble(threshold = thresholds) %>%
  rowwise() %>%
  mutate(
    tpr = sum(pred_test >= threshold & y_test == 1) / sum(y_test == 1),
    fpr = sum(pred_test >= threshold & y_test == 0) / sum(y_test == 0)
  ) %>%
  ungroup() %>%
  arrange(fpr, tpr)

# Bootstrap ROC band
fpr_grid <- seq(0, 1, length.out = 100)
boot_tpr_mat <- matrix(NA_real_, nrow = n_boot, ncol = length(fpr_grid))

set.seed(MASTER_SEED)
for (b in seq_len(n_boot)) {
  idx <- sample(seq_len(length(y_test)), replace = TRUE)
  pred_b <- pred_test[idx]; y_b <- y_test[idx]
  if (sum(y_b == 1) > 0 && sum(y_b == 0) > 0) {
    thresh_b <- sort(unique(c(0, pred_b, 1)))
    tpr_b <- sapply(thresh_b, function(t) sum(pred_b >= t & y_b == 1) / sum(y_b == 1))
    fpr_b <- sapply(thresh_b, function(t) sum(pred_b >= t & y_b == 0) / sum(y_b == 0))
    boot_tpr_mat[b, ] <- approx(fpr_b, tpr_b, xout = fpr_grid, rule = 2, ties = mean)$y
  }
}

roc_band <- tibble(
  fpr = fpr_grid,
  tpr = colMeans(boot_tpr_mat, na.rm = TRUE),
  lo = apply(boot_tpr_mat, 2, quantile, 0.025, na.rm = TRUE),
  hi = apply(boot_tpr_mat, 2, quantile, 0.975, na.rm = TRUE)
)

panel_a <- ggplot() +
  geom_ribbon(data = roc_band, aes(x = fpr, ymin = lo, ymax = hi),
              fill = "#2166AC", alpha = 0.15) +
  geom_line(data = roc_band, aes(x = fpr, y = tpr),
            colour = "#2166AC", linewidth = 1.2) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey50") +
  annotate("text", x = 0.55, y = 0.15,
           label = sprintf("AUC = %.2f\n95%% CI: %.2f–%.2f", test_auc, auc_ci[1], auc_ci[2]),
           size = 5.5, fontface = "bold", hjust = 0) +
  coord_equal() +
  scale_x_continuous(limits = c(0, 1), expand = c(0.01, 0.01)) +
  scale_y_continuous(limits = c(0, 1), expand = c(0.01, 0.01)) +
  labs(x = "False Positive Rate", y = "True Positive Rate") +
  theme_paper() +
  theme(plot.tag = element_text(face = "bold", size = 24, family = "Helvetica"),
        axis.title = element_text(size = 20, face = "bold"),
        axis.text = element_text(size = 18))

# ── Panel B: Coefficient plot with CV stability (stable predictors only) ───
cat("  Panel B: Elastic net coefficients (stable predictors only)...\n")

# Filter to stable predictors (>50% non-zero in CV) for cleaner visualization
stable_coef_df <- coef_stability %>%
  filter(pct_nonzero >= 50) %>%
  mutate(
    fill_color = case_when(
      coef_median > 0.01 ~ "Risk (Dropout)",
      coef_median < -0.01 ~ "Protective (Retained)",
      TRUE ~ "Near Zero"
    )
  )

panel_b <- ggplot(stable_coef_df, aes(x = coef_median, 
                                       y = reorder(predictor_label, coef_median),
                                       fill = fill_color)) +
  geom_col(width = 0.7) +
  geom_errorbar(aes(xmin = coef_q25, xmax = coef_q75), width = 0.3, linewidth = 0.5,
                orientation = "y") +
  geom_vline(xintercept = 0, linetype = "solid", colour = "grey30") +
  scale_fill_manual(values = c("Risk (Dropout)" = "#B2182B",
                               "Protective (Retained)" = "#2166AC",
                               "Near Zero" = "grey60"),
                    name = "") +
  labs(x = "Standardized Coefficient (median ± IQR from CV)", y = "",
       ) +
  theme_paper() +
  theme(plot.tag = element_text(face = "bold", size = 24, family = "Helvetica"),
        plot.title = element_text(size = 22, face = "bold"),
        axis.title = element_text(size = 20, face = "bold"),
        axis.text = element_text(size = 18),
        axis.text.y = element_text(size = 18),
        legend.position = "bottom",
        legend.text = element_text(size = 16),
        aspect.ratio = 0.6)

# ── Panel C: Baseline predictor comparison (Disengaged vs Retained) ────────
cat("  Panel C: Baseline predictor comparison...\n")

compare_data <- ml_data_complete %>%
  mutate(outcome = factor(ifelse(disengaged == 1, "Disengaged", "Retained"),
                          levels = c("Retained", "Disengaged")))

baseline_long <- compare_data %>%
  select(outcome, Age = age, `Pain Catast.` = pcs, `Pain Intensity` = pain_intensity) %>%
  pivot_longer(-outcome, names_to = "predictor", values_to = "value") %>%
  mutate(predictor = factor(predictor, levels = c("Age", "Pain Intensity", "Pain Catast.")))

baseline_pvals <- baseline_long %>%
  group_by(predictor) %>%
  summarise(
    p = wilcox.test(value ~ outcome)$p.value,
    .groups = "drop"
  ) %>%
  mutate(label = ifelse(p < 0.001, "p < 0.001", sprintf("p = %.3f", p)))

cat("    Baseline group comparisons (Wilcoxon):\n")
for (i in seq_len(nrow(baseline_pvals))) {
  cat(sprintf("      %s: %s\n", baseline_pvals$predictor[i], baseline_pvals$label[i]))
}

panel_c <- ggplot(baseline_long, aes(x = outcome, y = value, fill = outcome)) +
  geom_violin(alpha = 0.3, linewidth = 0.4) +
  geom_boxplot(width = 0.2, outlier.size = 0.8, alpha = 0.7) +
  facet_wrap(~ predictor, scales = "free_y", nrow = 1) +
  geom_text(data = baseline_pvals,
            aes(x = 1.5, y = Inf, label = label),
            inherit.aes = FALSE, vjust = 1.5, size = 4.5, fontface = "italic") +
  scale_fill_manual(values = c("Retained" = "#2166AC", "Disengaged" = "#B2182B")) +
  labs(x = "", y = "",
       ) +
  theme_paper() +
  theme(plot.tag = element_text(face = "bold", size = 24, family = "Helvetica"),
        plot.title = element_text(size = 22, face = "bold"),
        axis.title = element_text(size = 20, face = "bold"),
        strip.text = element_text(size = 18, face = "bold"),
        axis.text = element_text(size = 18),
        legend.position = "none")

# ── Panel D: Week-1 behavioral comparison (Disengaged vs Retained) ────────
cat("  Panel D: Week-1 behavioral comparison...\n")

week1_long <- compare_data %>%
  select(outcome, `Days Active` = week1_days_active) %>%
  pivot_longer(-outcome, names_to = "predictor", values_to = "value")

week1_pvals <- week1_long %>%
  group_by(predictor) %>%
  summarise(
    p = wilcox.test(value ~ outcome)$p.value,
    .groups = "drop"
  ) %>%
  mutate(label = ifelse(p < 0.001, "p < 0.001", sprintf("p = %.3f", p)))

cat("    Week-1 group comparisons (Wilcoxon):\n")
for (i in seq_len(nrow(week1_pvals))) {
  cat(sprintf("      %s: %s\n", week1_pvals$predictor[i], week1_pvals$label[i]))
}

panel_d <- ggplot(week1_long, aes(x = outcome, y = value, fill = outcome)) +
  geom_violin(alpha = 0.3, linewidth = 0.4) +
  geom_boxplot(width = 0.2, outlier.size = 0.8, alpha = 0.7) +
  geom_text(data = week1_pvals,
            aes(x = 1.5, y = Inf, label = label),
            inherit.aes = FALSE, vjust = 1.5, size = 5, fontface = "italic") +
  scale_fill_manual(values = c("Retained" = "#2166AC", "Disengaged" = "#B2182B")) +
  # Headroom for the p-value, which is drawn at y = Inf. Without it the label
  # overlapped the top of the Retained violin.
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.20))) +
  labs(x = "", y = "Days Active (Week 1)",
       ) +
  theme_paper() +
  theme(plot.tag = element_text(face = "bold", size = 24, family = "Helvetica"),
        plot.title = element_text(size = 22, face = "bold"),
        axis.title = element_text(size = 20, face = "bold"),
        axis.text = element_text(size = 18),
        legend.position = "none")

# ── Export group comparison table ─────────────────────────────────────────
at_risk_tbl <- compare_data %>%
  group_by(outcome) %>%
  summarise(
    n = n(),
    age_median = median(age), age_iqr_lo = quantile(age, 0.25), age_iqr_hi = quantile(age, 0.75),
    pain_intensity_median = median(pain_intensity), pi_iqr_lo = quantile(pain_intensity, 0.25), pi_iqr_hi = quantile(pain_intensity, 0.75),
    pcs_median = median(pcs), pcs_iqr_lo = quantile(pcs, 0.25), pcs_iqr_hi = quantile(pcs, 0.75),
    w1_days_median = median(week1_days_active), w1d_iqr_lo = quantile(week1_days_active, 0.25), w1d_iqr_hi = quantile(week1_days_active, 0.75),
    w1_checkins_median = median(week1_n_checkins), w1ci_iqr_lo = quantile(week1_n_checkins, 0.25), w1ci_iqr_hi = quantile(week1_n_checkins, 0.75),
    .groups = "drop"
  )
write_csv(at_risk_tbl, file.path(SUPP_DIR, "prediction_at_risk.csv"))
cat("  ✓ supplementary/prediction_at_risk.csv\n")

# ── Combine panels ─────────────────────────────────────────────────────────
cat("  Combining panels...\n")

fig6 <- (panel_a + panel_b) / (panel_c + panel_d + plot_layout(widths = c(3, 1.2))) +
  plot_layout(heights = c(1, 1)) +
  plot_annotation(tag_levels = "A")

save_figure(fig6, "sfig2_prediction", width = 16, height = 13)

# ============================================================================
# PHASE G: SUMMARY TABLES
# ============================================================================
cat("\nPhase G: Summary Tables\n\n")

summary_tbl <- bind_rows(
  tibble(
    metric = c("N_total", "N_train", "N_test",
               "CV_method", "CV_folds", "CV_repeats",
               "CV_AUC_median", "CV_AUC_IQR_lower", "CV_AUC_IQR_upper",
               "Test_AUC", "Test_AUC_CI_lower", "Test_AUC_CI_upper",
               "Best_alpha", "N_predictors", "N_stable_predictors"),
    value = c(nrow(ml_data_complete), nrow(train_data), nrow(test_data),
              "Repeated K-fold", N_CV_FOLDS, N_CV_REPEATS,
              round(cv_auc_median, 3), round(cv_auc_iqr[1], 3), round(cv_auc_iqr[2], 3),
              round(test_auc, 3), round(auc_ci[1], 3), round(auc_ci[2], 3),
              best_alpha, length(predictors), n_stable)
  ),
  secondary_tbl
)

write_csv(summary_tbl, file.path(SUPP_DIR, "prediction_summary.csv"))
cat("  ✓ supplementary/prediction_summary.csv\n")

write_csv(coef_stability, file.path(SUPP_DIR, "prediction_coefficients.csv"))
cat("  ✓ supplementary/prediction_coefficients.csv\n")

# ============================================================================
# FINAL SUMMARY
# ============================================================================
cat("\n", strrep("=", 60), "\n")
cat("Prediction Analysis Summary\n")
cat(strrep("=", 60), "\n\n")

cat("Methodology:\n")
cat(sprintf("  • Single 80/20 stratified split (seed: %d)\n", MASTER_SEED))
cat(sprintf("  • Stability via %d × %d-fold CV on TRAINING SET ONLY\n", N_CV_REPEATS, N_CV_FOLDS))
cat("  • Test set used ONCE for final unbiased AUC\n\n")

cat(sprintf("Sample: N = %d (train=%d, test=%d)\n", 
            nrow(ml_data_complete), nrow(train_data), nrow(test_data)))
cat(sprintf("CV-AUC (internal): %.2f (IQR: %.2f–%.2f)\n", cv_auc_median, cv_auc_iqr[1], cv_auc_iqr[2]))
cat(sprintf("Test AUC (held-out): %.2f (95%% CI: %.2f–%.2f)\n\n", test_auc, auc_ci[1], auc_ci[2]))

cat(sprintf("Stable predictors (>50%% non-zero in CV): %d of %d\n\n", n_stable, length(predictors)))

cat("Risk factors (positive β):\n")
risk <- final_coef_df %>% filter(direction == "Risk (Dropout)")
for (i in seq_len(nrow(risk))) {
  cat(sprintf("  %s: β = %.2f (%.0f%% stable)\n", 
              risk$predictor_label[i], risk$coefficient[i], risk$pct_nonzero[i]))
}

cat("\nProtective factors (negative β):\n")
prot <- final_coef_df %>% filter(direction == "Protective (Retained)")
for (i in seq_len(nrow(prot))) {
  cat(sprintf("  %s: β = %.2f (%.0f%% stable)\n", 
              prot$predictor_label[i], prot$coefficient[i], prot$pct_nonzero[i]))
}

cat("\n")

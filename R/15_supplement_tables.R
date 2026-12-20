#!/usr/bin/env Rscript
# ============================================================================
# 15_supplement_tables.R — formatted supplementary tables
# ============================================================================
# Assembles the manuscript-ready supplementary tables from outputs already
# written by R/05, R/11, R/12, R/13 and R/14. This script performs NO model
# fitting and NO new computation: it only reads, formats and writes. Every
# number it emits is traceable to the source CSV named in the block comment.
#
# Having these formatted tables generated rather than hand-assembled matters
# because they were previously built by hand, which meant a pipeline rerun
# silently left them stale.
#
# Inputs  (output/tables/supplementary/)
#   prediction_summary.csv, prediction_feature_sets.csv, landmark_prediction.csv
#   prediction_coefficients.csv, prediction_vif.csv
#   weekly_trend_models.csv, weekly_trend_glmm.csv, weekly_trend_nonparametric.csv
#   weekly_trend_group_slopes.csv, compliance_means_benchmark.csv
#
# Outputs (output/tables/supplementary/)
#   stable2_prediction_specifications.csv
#   stable3_elastic_net_coefficients.csv
#   stable5_compliance_slopes_by_metric.csv          (metric per row)
#   stable5_compliance_slopes.csv   (specification per row)
#   stable6_group_week_interaction.csv
#   stable7_compliance_means.csv
# ============================================================================

source("R/00_setup.R")

SUPP <- file.path(TABLE_DIR, "supplementary")
rd <- function(f) {
  p <- file.path(SUPP, f)
  if (!file.exists(p)) stop("missing input: ", p, "\n  run the upstream script first")
  readr::read_csv(p, show_col_types = FALSE)
}
# S-Tables 2 and 3 are formatted from the prediction outputs, which come from
# scripts that need the restricted baseline file. Without it those inputs do
# not exist, so those two tables are skipped and said to be skipped; the rest
# of the supplement is built from the weekly-trend outputs and is unaffected.
PRED_INPUTS <- c("prediction_feature_sets.csv", "landmark_prediction.csv",
                 "prediction_summary.csv", "prediction_coefficients.csv",
                 "prediction_vif.csv")
HAVE_PRED <- all(file.exists(file.path(SUPP, PRED_INPUTS)))
fp <- function(p) ifelse(is.na(p), "", ifelse(p < .001, "<.001", sprintf("%.3f", p)))
ci <- function(e, lo, hi, d = 2)
  ifelse(is.na(e), "", sprintf("%+.*f (%+.*f, %+.*f)", d, e, d, lo, d, hi))

cat(strrep("=", 70), "\nFORMATTED SUPPLEMENTARY TABLES\n", strrep("=", 70), "\n\n", sep = "")

if (!HAVE_PRED) {
  cat("  S-Tables 2 and 3 ... SKIPPED: the prediction outputs are absent,\n")
  cat("  because they come from scripts that need the restricted baseline\n")
  cat("  file. Not produced: stable2_prediction_specifications.csv,\n")
  cat("  stable3_elastic_net_coefficients.csv.\n")
} else {
  # ── S-Table 2: prediction across specifications ───────────────────────────
  # Sources: prediction_feature_sets.csv (primary), landmark_prediction.csv,
  #          prediction_summary.csv (secondary continuous outcome)
  fs  <- rd("prediction_feature_sets.csv")
  lm_ <- rd("landmark_prediction.csv")
  ps  <- rd("prediction_summary.csv")
  gv  <- function(k) ps$value[ps$metric == k][1]

  t1 <- dplyr::bind_rows(
    fs %>% transmute(
      Block = "Primary", Specification = model,
      Outcome = "Disengagement (first >=14-day gap)",
      N = n_train + n_test, `N train` = n_train, `N test` = n_test,
      `Events (test)` = n_test_events,
      `CV AUC (median)` = sprintf("%.3f", cv_auc_median),
      `CV AUC IQR` = sprintf("%.3f-%.3f", cv_auc_q25, cv_auc_q75),
      `Test AUC` = sprintf("%.3f", test_auc),
      `Test AUC 95% CI` = sprintf("%.3f-%.3f", test_ci_low, test_ci_high),
      `CI includes chance` = ifelse(ci_includes_chance, "Yes", "No")),
    lm_ %>% transmute(
      Block = paste("Landmark:", outcome), Specification = feature_set,
      Outcome = outcome, N = n, `N train` = n_train, `N test` = n_test,
      `Events (test)` = n_events,
      `CV AUC (median)` = sprintf("%.3f", cv_auc), `CV AUC IQR` = "",
      `Test AUC` = sprintf("%.3f", test_auc),
      `Test AUC 95% CI` = sprintf("%.3f-%.3f", ci_low, ci_high),
      `CI includes chance` = ifelse(ci_includes_chance, "Yes", "No")))

  sec <- sprintf(paste("Secondary analysis (continuous outcome, temporal coverage):",
                       "R2 = %s; RMSE model = %s vs null = %s; N train = %s, N test = %s"),
                 gv("Secondary_R2"), gv("Secondary_RMSE_model"), gv("Secondary_RMSE_null"),
                 gv("Secondary_N_train"), gv("Secondary_N_test"))
  t1 <- dplyr::bind_rows(t1, tibble::tibble(Block = sec))
  readr::write_csv(t1, file.path(SUPP, "stable2_prediction_specifications.csv"), na = "")
  cat(sprintf("  ✓ stable2_prediction_specifications.csv (%d rows)\n", nrow(t1)))

  # ── S-Table 3: elastic net coefficients ───────────────────────────────────
  # Sources: prediction_coefficients.csv, prediction_vif.csv
  co <- rd("prediction_coefficients.csv")
  vf <- rd("prediction_vif.csv")
  t2 <- co %>%
    left_join(vf %>% select(predictor, VIF), by = "predictor") %>%
    arrange(desc(pct_nonzero)) %>%
    transmute(Predictor = predictor_label,
              `Selection frequency (%)` = pct_nonzero,
              `Median coefficient` = sprintf("%+.3f", coef_median),
              `Coefficient IQR` = sprintf("%+.3f to %+.3f", coef_q25, coef_q75),
              `Mean coefficient` = sprintf("%+.3f", coef_mean),
              SD = sprintf("%.3f", coef_sd),
              Direction = direction, VIF = sprintf("%.2f", VIF))
  readr::write_csv(t2, file.path(SUPP, "stable3_elastic_net_coefficients.csv"))
  cat(sprintf("  ✓ stable3_elastic_net_coefficients.csv (%d predictors, %d stable)\n",
              nrow(t2), sum(co$pct_nonzero >= 75)))
}

# ── S-Table 5: compliance slopes across specifications ────────────────────
# Sources: weekly_trend_models.csv (LMM specs), weekly_trend_glmm.csv,
#          weekly_trend_nonparametric.csv
wm <- rd("weekly_trend_models.csv")
gl <- rd("weekly_trend_glmm.csv")
np <- rd("weekly_trend_nonparametric.csv")

METRICS <- c("Composite compliance", "Evening compliance", "Momentary compliance",
             "Any-prompt compliance", "Same-day conjunction")
SHORT   <- c("Composite", "Evening", "Momentary", "Any-prompt", "Same-day conjunction")
# the fixed-7 sensitivity rows carry their own outcome labels
FIXED7  <- c("Composite (fixed 7-day denom)", "Evening (fixed 7-day denom)",
             "Momentary (fixed 7-day denom)", "Any-prompt (fixed 7-day denom)",
             "Same-day conjunction (fixed 7-day denom)")

pick <- function(df, out, defn) {
  r <- df %>% filter(outcome == out, definition == defn, model == "week only")
  if (nrow(r) == 0) return(list(txt = "", p = NA_real_))
  list(txt = ci(r$slope_pp_per_week, r$ci_low, r$ci_high), p = r$p_value)
}

# Pre-allocate so the per-row assignments below do not each warn about an
# uninitialised column on the first pass (which would mask any real warning).
t5 <- tibble::tibble(
  Metric = SHORT,
  `Primary LMM` = NA_character_, p1 = NA_character_,
  `Alt at-risk (last check-in)` = NA_character_, p2 = NA_character_,
  `Fixed 7-day denom` = NA_character_, p3 = NA_character_,
  `GLMM log-odds/wk` = NA_character_, `GLMM OR` = NA_character_, p4 = NA_character_,
  `OLS pseudomedian` = NA_character_, `OLS true median` = NA_character_,
  p5 = NA_character_, `n OLS` = NA_integer_)
for (i in seq_along(METRICS)) {
  a <- pick(wm, METRICS[i], "at-risk window")
  b <- pick(wm, METRICS[i], "last check-in")
  c3 <- pick(wm, FIXED7[i], "at-risk, denom 7")
  g <- gl  %>% filter(outcome == METRICS[i])
  n <- np  %>% filter(outcome == METRICS[i])
  t5$`Primary LMM`[i]        <- a$txt; t5$p1[i] <- fp(a$p)
  t5$`Alt at-risk (last check-in)`[i] <- b$txt; t5$p2[i] <- fp(b$p)
  t5$`Fixed 7-day denom`[i]  <- c3$txt; t5$p3[i] <- fp(c3$p)
  t5$`GLMM log-odds/wk`[i]   <- if (nrow(g)) ci(g$log_odds_per_week, g$ci_low, g$ci_high, 3) else ""
  t5$`GLMM OR`[i]            <- if (nrow(g)) sprintf("%.3f", g$odds_ratio) else ""
  t5$p4[i]                   <- if (nrow(g)) fp(g$p_value) else ""
  t5$`OLS pseudomedian`[i]   <- if (nrow(n)) ci(n$pseudomedian, n$ci_low, n$ci_high) else ""
  t5$`OLS true median`[i]    <- if (nrow(n)) sprintf("%+.2f", n$true_median) else ""
  t5$p5[i]                   <- if (nrow(n)) fp(n$p_value) else ""
  t5$`n OLS`[i]              <- if (nrow(n)) n$n_participants else NA_integer_
}
readr::write_csv(t5, file.path(SUPP, "stable5_compliance_slopes_by_metric.csv"), na = "")
cat("  ✓ stable5_compliance_slopes_by_metric.csv\n")

# same content, one row per specification (the manuscript's layout)
SPECS <- list(
  c("Primary LMM (at-risk window, exposure denominator)", "Primary LMM", "p1"),
  c("Alternative at-risk definition (last check-in)", "Alt at-risk (last check-in)", "p2"),
  c("Fixed 7-day denominator", "Fixed 7-day denom", "p3"),
  c("Binomial GLMM (log-odds per week)", "GLMM log-odds/wk", "p4"),
  c("Per-participant OLS + Wilcoxon (pseudomedian)", "OLS pseudomedian", "p5"))
t5r <- lapply(SPECS, function(sp) {
  r <- tibble::tibble(Specification = sp[1],
                      n = ifelse(grepl("OLS", sp[1]),
                                 as.character(max(t5$`n OLS`, na.rm = TRUE)),
                                 as.character(wm$n_participants[1])))
  for (j in seq_along(SHORT)) {
    r[[paste0(SHORT[j], " slope (95% CI)")]] <- t5[[sp[2]]][j]
    r[[paste0(SHORT[j], " p")]]              <- as.character(t5[[sp[3]]][j])
  }
  r
}) %>% dplyr::bind_rows()
readr::write_csv(t5r, file.path(SUPP, "stable5_compliance_slopes.csv"), na = "")
cat("  ✓ stable5_compliance_slopes.csv\n")

# ── S-Table 6: group x week interaction ───────────────────────────────────
# Source: weekly_trend_group_slopes.csv
gs <- rd("weekly_trend_group_slopes.csv")
t6 <- gs %>%
  mutate(ord = match(outcome, METRICS)) %>% arrange(ord) %>%
  transmute(Metric = SHORT[ord],
            `Healthy slope (95% CI)` = ci(healthy_slope, healthy_ci_low, healthy_ci_high),
            `p Healthy` = fp(healthy_p),
            `Pain slope (95% CI)` = ci(pain_slope, pain_ci_low, pain_ci_high),
            `p Pain` = fp(pain_p),
            `Interaction (95% CI)` = ci(interaction_pp_wk, inter_ci_low, inter_ci_high),
            `p interaction` = fp(interaction_p))
readr::write_csv(t6, file.path(SUPP, "stable6_group_week_interaction.csv"))
cat(sprintf("  ✓ stable6_group_week_interaction.csv (%d metrics)\n", nrow(t6)))

# ── S-Table 7: mean compliance by metric and group ────────────────────────
# Source: compliance_means_benchmark.csv (written by R/12). Passed through
# unchanged except for the filename, so published benchmarks that report MEANS
# (Wrzus ~79%, Ono 75-85%) can be compared against the matching denominator.
b7 <- rd("compliance_means_benchmark.csv")
readr::write_csv(b7, file.path(SUPP, "stable7_compliance_means.csv"))
cat(sprintf("  ✓ stable7_compliance_means.csv (%d metrics)\n", nrow(b7)))

cat("\nAll supplementary tables regenerated.\n")

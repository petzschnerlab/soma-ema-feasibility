#!/usr/bin/env Rscript
# ============================================================================
# 20_stats_manifest.R — the statistics manifest
# ============================================================================
# Writes one row per inferential test reported in the manuscript or the
# Supplementary Information, with the full statistics the editor requires:
#
#   statistic (df) = value, p = value, effect size = value, 95% CI = values
#
# Outputs (all under results/):
#   stats_manifest.csv        one row per test; the machine-readable source
#   stats_manifest.md         the same rows as readable tables, by document
#   figure_counts.csv         exact n behind every plotted summary that varies
#   stats_manifest_meta.json  run timestamp, commit, data files, versions
#
# Nothing in the text should be typed by hand: every number quoted in the
# manuscript should come from a stat_id in this file.
#
# CONVENTIONS
#   p-values   three decimals with a leading zero; "p < 0.001" below that.
#              Never scientific notation.
#   direction  effect sizes are g2 relative to g1: Pain relative to Healthy,
#              disengaged relative to retained, later weeks relative to earlier.
#   W          reported in the orientation the published tables already use,
#              wilcox.test(g1, g2), so the manifest agrees with Supplementary
#              Table 4. The effect size and Hodges-Lehmann shift beside it are
#              computed g2-vs-g1 per the direction rule above, so a negative r
#              means lower values in Pain. These two conventions are deliberate
#              and are stated in each row's es_ci_method where relevant.
#
# This script fits no new models for results that already exist elsewhere in
# the pipeline; where it recomputes a published test it asserts that the
# p-value matches what the corresponding table reports, so the manifest cannot
# silently drift from the figures and tables.
# ============================================================================

source("R/00_setup.R")
suppressPackageStartupMessages({
  library(survival); library(lme4); library(lmerTest)
  library(effectsize); library(jsonlite)
})

RESULTS_DIR <- "results"
dir.create(RESULTS_DIR, showWarnings = FALSE, recursive = TRUE)
SUPP <- file.path(TABLE_DIR, "supplementary")
MC_B <- 10000L   # Monte Carlo replicates for r x c Fisher tests

if (HAS_RESTRICTED) baseline <- read_baseline()
t1cnt    <- readr::read_csv(file.path(DATA_DIR, "p1_table1_counts.csv"), show_col_types = FALSE)

# ── Accumulator ───────────────────────────────────────────────────────────
.rows <- list()
.seen <- character(0)
# Set TRUE around any block whose test needs data/restricted/p1_baseline.csv.
# add_row() stamps every row with it, so the manifest says which results a
# reader without the restricted file cannot reproduce.
.REQ <- FALSE

add_row <- function(stat_id, document, section, locations, description, test,
                    script, sided = "two-sided", adjustment = "none",
                    n_total = NA, n_g1 = NA, n_g2 = NA, n_obs = NA,
                    g1_label = NA, g2_label = NA,
                    g1_summary = NA, g2_summary = NA,
                    stat_name = NA, stat_value = NA, df1 = NA, df2 = NA,
                    p_value = NA, es_name = NA, es_value = NA,
                    es_ci_low = NA, es_ci_high = NA, es_ci_method = NA,
                    es_units = NA, hl_value = NA, hl_ci_low = NA,
                    hl_ci_high = NA, formatted = NA, status = "computed",
                    requires_restricted = NA) {
  if (stat_id %in% .seen) stop("duplicate stat_id: ", stat_id)
  .seen <<- c(.seen, stat_id)
  .rows[[length(.rows) + 1]] <<- tibble::tibble(
    stat_id = stat_id, document = document, section = section,
    locations = locations, description = description, test = test,
    sided = sided, adjustment = adjustment,
    n_total = n_total, n_g1 = n_g1, n_g2 = n_g2, n_obs = n_obs,
    g1_label = g1_label, g2_label = g2_label,
    g1_summary = g1_summary, g2_summary = g2_summary,
    stat_name = stat_name, stat_value = stat_value, df1 = df1, df2 = df2,
    p_value = p_value, es_name = es_name, es_value = es_value,
    es_ci_low = es_ci_low, es_ci_high = es_ci_high,
    es_ci_method = es_ci_method, es_units = es_units,
    hl_value = hl_value, hl_ci_low = hl_ci_low, hl_ci_high = hl_ci_high,
    formatted = formatted, script = script, status = status,
    requires_restricted = if (is.na(requires_restricted)) .REQ else requires_restricted)
  invisible(NULL)
}

# ── Formatters ────────────────────────────────────────────────────────────
fmt_p <- function(p) {
  if (is.na(p)) return("p = NA")
  if (p < 0.001) "p < 0.001" else sprintf("p = %.3f", p)
}
nf <- function(x, d = 2) if (is.na(x)) "NA" else sprintf(paste0("%.", d, "f"), x)
# Rank statistics are half-integers when ranks are tied. Print the .5 when it
# is there and drop a bare .0, rather than rounding it away.
nf_rank <- function(x) {
  if (is.na(x)) return("NA")
  if (isTRUE(all.equal(x, round(x)))) sprintf("%.0f", x) else sprintf("%.1f", x)
}
ci <- function(lo, hi, d = 2) sprintf("95%% CI %s to %s", nf(lo, d), nf(hi, d))

# Agreement check: a recomputed p must match what the published table prints.
check_p <- function(stat_id, p, published, tol = 5e-4) {
  if (is.na(published)) return(invisible(NULL))
  if (abs(round(p, 3) - published) > tol)
    warning(sprintf("%s: recomputed p = %.4f but published table says %.3f",
                    stat_id, p, published), call. = FALSE)
  invisible(NULL)
}

# ══════════════════════════════════════════════════════════════════════════
# TEST FAMILIES
# ══════════════════════════════════════════════════════════════════════════

# Wilcoxon rank-sum: W in published orientation, rank-biserial r and
# Hodges-Lehmann shift in the g2-vs-g1 direction.
reg_wilcox_rs <- function(stat_id, document, section, locations, description,
                          x_g1, x_g2, g1_label, g2_label, script,
                          es_units = NA, g1_summary = NA, g2_summary = NA,
                          published_p = NA, d = 2) {
  x_g1 <- x_g1[!is.na(x_g1)]; x_g2 <- x_g2[!is.na(x_g2)]
  w  <- wilcox.test(x_g1, x_g2, exact = FALSE)
  hl <- suppressWarnings(wilcox.test(x_g2, x_g1, exact = FALSE, conf.int = TRUE))
  rb <- suppressWarnings(effectsize::rank_biserial(x_g2, x_g1, ci = 0.95))
  check_p(stat_id, w$p.value, published_p)
  add_row(stat_id, document, section, locations, description,
          test = "Wilcoxon rank-sum", script = script,
          n_total = length(x_g1) + length(x_g2),
          n_g1 = length(x_g1), n_g2 = length(x_g2),
          g1_label = g1_label, g2_label = g2_label,
          g1_summary = g1_summary, g2_summary = g2_summary,
          stat_name = "W", stat_value = unname(w$statistic),
          p_value = w$p.value,
          es_name = "rank-biserial r", es_value = rb$r_rank_biserial,
          es_ci_low = rb$CI_low, es_ci_high = rb$CI_high,
          es_ci_method = "rank-biserial: g2 vs g1; W: g1 vs g2 (published orientation)",
          es_units = es_units,
          hl_value = unname(hl$estimate),
          hl_ci_low = hl$conf.int[1], hl_ci_high = hl$conf.int[2],
          formatted = sprintf("W = %s, %s, r = %s, %s",
                              nf_rank(unname(w$statistic)), fmt_p(w$p.value),
                              nf(rb$r_rank_biserial), ci(rb$CI_low, rb$CI_high)))
}

# Wilcoxon signed-rank against a null value (used for person-slope tests).
reg_wilcox_sr <- function(stat_id, document, section, locations, description,
                          x, mu = 0, script, es_units = NA, published_p = NA) {
  x <- x[!is.na(x)]
  w  <- suppressWarnings(wilcox.test(x, mu = mu, exact = FALSE, conf.int = TRUE))
  rb <- suppressWarnings(effectsize::rank_biserial(x, mu = mu, ci = 0.95))
  check_p(stat_id, w$p.value, published_p)
  add_row(stat_id, document, section, locations, description,
          test = "Wilcoxon signed-rank", script = script,
          n_total = length(x),
          stat_name = "V", stat_value = unname(w$statistic), p_value = w$p.value,
          es_name = "matched rank-biserial r", es_value = rb$r_rank_biserial,
          es_ci_low = rb$CI_low, es_ci_high = rb$CI_high,
          es_ci_method = "Wald", es_units = es_units,
          hl_value = unname(w$estimate),
          hl_ci_low = w$conf.int[1], hl_ci_high = w$conf.int[2],
          formatted = sprintf("V = %s, %s, HL = %s%s, %s",
                              nf_rank(unname(w$statistic)), fmt_p(w$p.value),
                              nf(unname(w$estimate)),
                              ifelse(is.na(es_units), "", paste0(" ", es_units)),
                              ci(w$conf.int[1], w$conf.int[2])))
}

# Fisher 2x2: odds ratio with exact CI.
reg_fisher_2x2 <- function(stat_id, document, section, locations, description,
                           tab, g1_label, g2_label, script, published_p = NA) {
  f <- fisher.test(tab)
  check_p(stat_id, f$p.value, published_p)
  add_row(stat_id, document, section, locations, description,
          test = "Fisher's exact test", script = script,
          n_total = sum(tab), n_g1 = sum(tab[, 1]), n_g2 = sum(tab[, 2]),
          g1_label = g1_label, g2_label = g2_label,
          stat_name = "none", p_value = f$p.value,
          es_name = "OR", es_value = unname(f$estimate),
          es_ci_low = f$conf.int[1], es_ci_high = f$conf.int[2],
          es_ci_method = "exact (conditional MLE)",
          formatted = sprintf("Fisher's exact test, %s, OR = %s, %s",
                              fmt_p(f$p.value), nf(unname(f$estimate)),
                              ci(f$conf.int[1], f$conf.int[2])))
}

# Fisher r x c by Monte Carlo: Cramer's V with CI. Seeded, so reproducible.
reg_fisher_rxc <- function(stat_id, document, section, locations, description,
                           tab, g1_label, g2_label, script, published_p = NA) {
  set.seed(42)
  f <- fisher.test(tab, simulate.p.value = TRUE, B = MC_B)
  # Unadjusted Cramer's V with a two-sided interval. effectsize defaults to the
  # bias-adjusted V and a one-sided interval, which returns [0, 1] for every
  # weak association and floors V itself at exactly 0 -- neither is informative
  # in a table the editor will read.
  v <- suppressWarnings(effectsize::cramers_v(tab, ci = 0.95,
                                              alternative = "two.sided",
                                              adjust = FALSE))
  check_p(stat_id, f$p.value, published_p)
  add_row(stat_id, document, section, locations, description,
          test = sprintf("Fisher's exact test (Monte Carlo, B = %s)",
                         format(MC_B, big.mark = ",")),
          script = script,
          n_total = sum(tab), n_g1 = sum(tab[, 1]), n_g2 = sum(tab[, 2]),
          g1_label = g1_label, g2_label = g2_label,
          stat_name = "none", p_value = f$p.value,
          df1 = (nrow(tab) - 1) * (ncol(tab) - 1),
          es_name = "Cramer's V", es_value = v[[1]],
          es_ci_low = v$CI_low, es_ci_high = v$CI_high,
          es_ci_method = sprintf("Monte Carlo p, B = %s; unadjusted V, two-sided analytic CI",
                                 format(MC_B, big.mark = ",")),
          formatted = sprintf("Fisher's exact test (Monte Carlo, B = %s), %s, Cramer's V = %s, %s",
                              format(MC_B, big.mark = ","), fmt_p(f$p.value),
                              nf(v[[1]]), ci(v$CI_low, v$CI_high)))
}

# Log-rank test plus the HR from a univariable Cox model on the same data.
reg_logrank <- function(stat_id, document, section, locations, description,
                        surv_formula, data, g1_label, g2_label, script,
                        published_p = NA) {
  sd_ <- survival::survdiff(surv_formula, data = data)
  chi <- unname(sd_$chisq); dfr <- length(sd_$n) - 1
  p   <- pchisq(chi, dfr, lower.tail = FALSE)
  cx  <- survival::coxph(surv_formula, data = data)
  s   <- summary(cx)
  check_p(stat_id, p, published_p)
  add_row(stat_id, document, section, locations, description,
          test = "log-rank", script = script,
          n_total = sum(sd_$n), n_g1 = unname(sd_$n[1]), n_g2 = unname(sd_$n[2]),
          g1_label = g1_label, g2_label = g2_label,
          stat_name = "chisq", stat_value = chi, df1 = dfr, p_value = p,
          es_name = "HR", es_value = unname(s$conf.int[1, "exp(coef)"]),
          es_ci_low = unname(s$conf.int[1, "lower .95"]),
          es_ci_high = unname(s$conf.int[1, "upper .95"]),
          es_ci_method = "Wald (univariable Cox)",
          formatted = sprintf("chi2(%d) = %s, %s, HR = %s, %s",
                              dfr, nf(chi), fmt_p(p),
                              nf(unname(s$conf.int[1, "exp(coef)"])),
                              ci(unname(s$conf.int[1, "lower .95"]),
                                 unname(s$conf.int[1, "upper .95"]))))
}

# One coefficient of a Cox model.
reg_cox_coef <- function(stat_id, document, section, locations, description,
                         model, term, script, es_units = NA, published_p = NA,
                         n_total = NA) {
  s <- summary(model); cf <- s$coefficients
  if (!term %in% rownames(cf)) stop("term not in Cox model: ", term)
  z <- unname(cf[term, "z"]); p <- unname(cf[term, "Pr(>|z|)"])
  hr <- unname(s$conf.int[term, "exp(coef)"])
  lo <- unname(s$conf.int[term, "lower .95"]); hi <- unname(s$conf.int[term, "upper .95"])
  check_p(stat_id, p, published_p)
  add_row(stat_id, document, section, locations, description,
          test = "Cox proportional hazards", script = script,
          n_total = ifelse(is.na(n_total), s$n, n_total),
          stat_name = "z", stat_value = z, p_value = p,
          es_name = "HR", es_value = hr, es_ci_low = lo, es_ci_high = hi,
          es_ci_method = "Wald", es_units = es_units,
          formatted = sprintf("z = %s, %s, HR = %s, %s",
                              nf(z), fmt_p(p), nf(hr), ci(lo, hi)))
}

# Global likelihood-ratio test of a Cox model.
reg_cox_global <- function(stat_id, document, section, locations, description,
                           model, script) {
  s <- summary(model)
  lr <- unname(s$logtest["test"]); dfr <- unname(s$logtest["df"])
  p <- unname(s$logtest["pvalue"])
  add_row(stat_id, document, section, locations, description,
          test = "Cox model, global likelihood-ratio", script = script,
          n_total = s$n, n_obs = s$nevent,
          stat_name = "LR chisq", stat_value = lr, df1 = dfr, p_value = p,
          es_name = "none",
          formatted = sprintf("LR chi2(%d) = %s, %s", dfr, nf(lr, 1), fmt_p(p)))
}

# One fixed-effect term of a linear mixed model (Satterthwaite df).
reg_lmm <- function(stat_id, document, section, locations, description,
                    model, term, script, es_units = "pp/week",
                    published_p = NA, scale = 1, digits = 2) {
  cf <- summary(model)$coefficients
  if (!term %in% rownames(cf)) stop("term not in LMM: ", term)
  b  <- unname(cf[term, "Estimate"]) * scale
  se <- unname(cf[term, "Std. Error"]) * scale
  tv <- unname(cf[term, "t value"]); dfr <- unname(cf[term, "df"])
  p  <- unname(cf[term, "Pr(>|t|)"])
  lo <- b - qt(0.975, dfr) * se; hi <- b + qt(0.975, dfr) * se
  check_p(stat_id, p, published_p)
  add_row(stat_id, document, section, locations, description,
          test = "linear mixed model", script = script,
          n_obs = nobs(model), n_total = ngrps(model)[[1]],
          stat_name = "t", stat_value = tv, df1 = dfr, p_value = p,
          es_name = "beta", es_value = b, es_ci_low = lo, es_ci_high = hi,
          es_ci_method = "Wald (Satterthwaite df)", es_units = es_units,
          formatted = sprintf("beta = %s%s, t(%s) = %s, %s, %s",
                              nf(b, digits), ifelse(is.na(es_units), "",
                                                    paste0(" ", es_units)),
                              nf(dfr, 1), nf(tv), fmt_p(p), ci(lo, hi, digits)))
}

# One fixed-effect term of a binomial GLMM, reported as an odds ratio.
reg_glmm <- function(stat_id, document, section, locations, description,
                     model, term, script, published_p = NA) {
  cf <- summary(model)$coefficients
  b  <- unname(cf[term, "Estimate"]); se <- unname(cf[term, "Std. Error"])
  z  <- unname(cf[term, "z value"]);  p <- unname(cf[term, "Pr(>|z|)"])
  add_row(stat_id, document, section, locations, description,
          test = "binomial GLMM", script = script,
          n_obs = nobs(model), n_total = ngrps(model)[[1]],
          stat_name = "z", stat_value = z, p_value = p,
          es_name = "OR", es_value = exp(b),
          es_ci_low = exp(b - 1.96 * se), es_ci_high = exp(b + 1.96 * se),
          es_ci_method = "Wald", es_units = "per week",
          formatted = sprintf("z = %s, %s, OR = %s, %s",
                              nf(z), fmt_p(p), nf(exp(b), 3),
                              ci(exp(b - 1.96 * se), exp(b + 1.96 * se), 3)))
}

# A mixed-model term on a log outcome, reported as a percentage change.
# log-seconds are unreadable in a table: a slope of -0.0256 log-s/week is
# -2.53% per week, which is what the supplement quotes. The CI is converted
# on the same scale, so the bounds stay the exponentiated Wald limits.
reg_lmm_pct <- function(stat_id, document, section, locations, description,
                        model, term, script, es_units = "%/week",
                        published_p = NA) {
  cf <- summary(model)$coefficients
  b  <- unname(cf[term, "Estimate"]); se <- unname(cf[term, "Std. Error"])
  tv <- unname(cf[term, "t value"]);  dfr <- unname(cf[term, "df"])
  p  <- unname(cf[term, "Pr(>|t|)"])
  pc   <- function(x) 100 * (exp(x) - 1)
  val  <- pc(b)
  lo   <- pc(b - qt(0.975, dfr) * se); hi <- pc(b + qt(0.975, dfr) * se)
  check_p(stat_id, p, published_p)
  add_row(stat_id, document, section, locations, description,
          test = "linear mixed model", script = script,
          n_obs = nobs(model), n_total = ngrps(model)[[1]],
          stat_name = "t", stat_value = tv, df1 = dfr, p_value = p,
          es_name = "percentage change", es_value = val,
          es_ci_low = lo, es_ci_high = hi,
          es_ci_method = "Wald on the log scale (Satterthwaite df), exponentiated",
          es_units = es_units,
          formatted = sprintf("%+.2f%s, t(%s) = %s, %s, 95%% CI %+.2f to %+.2f",
                              val, es_units, nf(dfr, 1), nf(tv), fmt_p(p), lo, hi))
}

# A quantity that is reported but is not a hypothesis test.
reg_descriptive <- function(stat_id, document, section, locations, description,
                            value, script, es_name = NA, ci_low = NA,
                            ci_high = NA, units = NA, formatted = NA,
                            status = "computed") {
  add_row(stat_id, document, section, locations, description,
          test = "descriptive", script = script,
          es_name = es_name, es_value = value,
          es_ci_low = ci_low, es_ci_high = ci_high, es_units = units,
          status = status,
          formatted = ifelse(is.na(formatted),
                             sprintf("%s = %s", es_name, nf(value, 3)), formatted))
}

cat(strrep("=", 70), "\nSTATISTICS MANIFEST\n", strrep("=", 70), "\n\n", sep = "")

# ══════════════════════════════════════════════════════════════════════════
# 3.1 MAIN TEXT — Table 1 (16 tests)
# ══════════════════════════════════════════════════════════════════════════
S_T1 <- "Methods > Participants: Table 1"

# The seven categorical variables released as counts are reproducible from
# p1_table1_counts.csv, which is in the open release, so they run either way.
cat("Table 1, counts-based rows ...\n")
cnt_tab <- function(v) {
  cc <- t1cnt %>% filter(variable == v)
  as.table(as.matrix(data.frame(Healthy = cc$healthy, Pain = cc$pain,
                                row.names = cc$level)))
}
t1_cnt <- list(
  c("T1_gender",    "gender",                  "Gender",                  "rxc"),
  c("T1_race",      "race",                    "Race",                    "rxc"),
  c("T1_ethnicity", "ethnicity",               "Ethnicity",               "2x2"),
  c("T1_marital",   "marital_status",          "Marital status",          "rxc"),
  c("T1_income",    "income",                  "Household income",        "rxc"),
  c("T1_regpain",   "regular_pain_duration",   "Regular pain duration",   "rxc"),
  c("T1_irregpain", "irregular_pain_duration", "Irregular pain duration", "rxc"))
for (r in t1_cnt) {
  tb <- cnt_tab(r[2])
  f  <- if (r[4] == "2x2") reg_fisher_2x2 else reg_fisher_rxc
  f(r[1], "main", S_T1, sprintf('Table 1 row "%s"', r[3]),
    sprintf("%s, Healthy vs Pain", r[3]), tb, "Healthy", "Pain",
    script = "R/02_demographics.R")
}

# Age, sex, education and the questionnaire totals are in the restricted file.
if (HAS_RESTRICTED) {
cat("Table 1, participant-level rows ...\n")
.REQ <- TRUE
df1 <- baseline
h <- df1 %>% filter(pain_group_broad == "Healthy")
p_ <- df1 %>% filter(pain_group_broad == "Pain")

t1_cont <- list(
  c("T1_age",         "age",               "Age, years"),
  c("T1_painint",     "pain_intensity",    "Pain intensity (0-10)"),
  c("T1_paininterf",  "pain_interference", "Pain interference (0-10)"),
  c("T1_paindist",    "pain_distress",     "Pain distress (0-10)"),
  c("T1_phq8",        "phq8",              "PHQ-8 (depression)"),
  c("T1_gad7",        "gad7",              "GAD-7 (anxiety)"),
  c("T1_pcs",         "pcs",               "PCS (pain catastrophizing)"))
for (r in t1_cont)
  reg_wilcox_rs(r[1], "main", S_T1, sprintf('Table 1 row "%s"', r[3]),
                sprintf("%s, Healthy vs Pain", r[3]),
                h[[r[2]]], p_[[r[2]]], "Healthy", "Pain",
                script = "R/02_demographics.R")

# Categorical variables held at participant level
reg_fisher_2x2("T1_sex", "main", S_T1, 'Table 1 row "Sex at birth"',
               "Sex at birth, Healthy vs Pain",
               table(df1$sex, df1$pain_group_broad), "Healthy", "Pain",
               script = "R/02_demographics.R")
reg_fisher_rxc("T1_education", "main", S_T1, 'Table 1 row "Education"',
               "Education, Healthy vs Pain",
               table(df1$education, df1$pain_group_broad), "Healthy", "Pain",
               script = "R/02_demographics.R")


.REQ <- FALSE
} else cat("Table 1, participant-level rows ... SKIPPED (needs the restricted file)\n")

# ══════════════════════════════════════════════════════════════════════════
# 3.1 MAIN TEXT — Retention (10 tests)
# ══════════════════════════════════════════════════════════════════════════
cat("Retention ...\n")
S_RET <- "Results > Retention was sustained in nearly half the sample across four months"
ev <- readr::read_csv(file.path(SUPP, "retention_event_dates.csv"), show_col_types = FALSE)
surv_df <- ev %>%
  mutate(time  = ifelse(event == 1, onset_day, censor_day),
         status = as.integer(event == 1)) %>%
  filter(!is.na(time)) %>%
  { if (HAS_RESTRICTED)
      left_join(., baseline %>% select(participant_id, age, sex), by = "participant_id")
    else . } %>%
  mutate(group = factor(pain_group_broad, levels = c("Healthy", "Pain")))

reg_logrank("RET_logrank_group_14d", "main", S_RET,
            'text; Table 4 rows "Healthy" and "Pain"; Figure 4D legend; Supplement S-Results 2',
            "Healthy vs Pain, retention, primary 14-day disengagement threshold",
            Surv(time, status) ~ group, surv_df, "Healthy", "Pain",
            script = "R/04_retention.R")

# The other five retention definitions: 7- and 28-day thresholds, and
# retention measured on each check-in type separately. R/04 exports the event
# times for all of them.
evd <- readr::read_csv(file.path(SUPP, "retention_event_definitions.csv"),
                       show_col_types = FALSE) %>%
  mutate(group = factor(pain_group_broad, levels = c("Healthy", "Pain")))
ret_defs <- list(
  c("RET_logrank_group_7d",        "threshold: 7 days",        "7-day disengagement threshold",            "text; Table 4"),
  c("RET_logrank_group_28d",       "threshold: 28 days",       "28-day disengagement threshold",           "text; Table 4"),
  c("RET_logrank_group_evening",   "check-in type: Evening",   "retention on evening check-ins only",      "Table 4"),
  c("RET_logrank_group_momentary", "check-in type: Momentary", "retention on momentary check-ins only",    "Table 4"),
  c("RET_logrank_group_voluntary", "check-in type: Voluntary", "retention on voluntary check-ins only",    "Table 4"))
for (r in ret_defs) {
  d <- evd %>% filter(definition == r[2])
  reg_logrank(r[1], "main", S_RET, r[4],
              sprintf("Healthy vs Pain, %s", r[3]),
              Surv(survival_days, event) ~ group, as.data.frame(d),
              "Healthy", "Pain", script = "R/04_retention.R")
}

# Cox model: group, age and sex together. Needs the restricted file.
if (HAS_RESTRICTED) {
.REQ <- TRUE
cox_df <- surv_df %>% filter(!is.na(age), !is.na(sex))
cx <- coxph(Surv(time, status) ~ group + age + sex, data = cox_df)
reg_cox_global("RET_cox_global", "main", S_RET, "text",
               "Cox model of disengagement: group, age, sex", cx,
               script = "R/04_retention.R")
reg_cox_coef("RET_cox_group", "main", S_RET,
             "text (Results, Pain-status paragraph); Discussion; Supplement S-Results 2",
             "Pain vs Healthy, adjusted for age and sex", cx, "groupPain",
             script = "R/04_retention.R")
reg_cox_coef("RET_cox_age", "main", S_RET, "text",
             "Age, per year, adjusted", cx, "age",
             script = "R/04_retention.R", es_units = "per year")
reg_cox_coef("RET_cox_sex", "main", S_RET, "text",
             "Sex (Male vs Female), adjusted", cx, "sexMale",
             script = "R/04_retention.R")
.REQ <- FALSE
} else cat("  Cox model ... SKIPPED (needs the restricted file)\n")

# ══════════════════════════════════════════════════════════════════════════
# 3.1 MAIN TEXT — Table 5, at-risk compliance (4 tests)
# ══════════════════════════════════════════════════════════════════════════
cat("At-risk compliance ...\n")
S_CMP <- "Results > Compliance conditional on retention: Table 5"
ar <- readr::read_csv(file.path(SUPP, "compliance_at_risk_per_user.csv"), show_col_types = FALSE)
t5 <- readr::read_csv(file.path(TABLE_DIR, "table5_at_risk.csv"), show_col_types = FALSE)
arh <- ar %>% filter(pain_group_broad == "Healthy")
arp <- ar %>% filter(pain_group_broad == "Pain")
cmp <- list(
  c("CMP_atrisk_evening",   "ar_evening",   "Evening",               "At-risk evening compliance"),
  c("CMP_atrisk_momentary", "ar_momentary", "Momentary",             "At-risk momentary compliance"),
  c("CMP_atrisk_anyprompt", "ar_either",    "Any-prompt compliance", "At-risk any-prompt compliance"),
  c("CMP_atrisk_composite", "ar_prompted",  "Composite compliance",  "At-risk composite compliance"))
for (r in cmp) {
  pub <- t5$p_value[t5$metric == r[3]]
  reg_wilcox_rs(r[1], "main", S_CMP,
                sprintf('Table 5 row "%s"; text ("both p > 0.48"); Discussion; Supplement S-Results 2 and S-Results 4', r[3]),
                sprintf("%s, Healthy vs Pain", r[4]),
                arh[[r[2]]] * 100, arp[[r[2]]] * 100, "Healthy", "Pain",
                script = "R/06_at_risk.R", es_units = "percentage points",
                published_p = if (length(pub)) as.numeric(pub) else NA)
}

# ══════════════════════════════════════════════════════════════════════════
# TRAJECTORIES — S-Table 5 (20 rows) and the truncation models
# ══════════════════════════════════════════════════════════════════════════
cat("Trajectory models ...\n")
S_TRJ <- "Results > Engagement was stable and compliance declined slowly"
S_SR3 <- "Supplement > S-Results 3: Supplementary Table 5"
trm  <- readr::read_csv(file.path(SUPP, "weekly_trend_models.csv"), show_col_types = FALSE)
tgl  <- readr::read_csv(file.path(SUPP, "weekly_trend_glmm.csv"), show_col_types = FALSE)
tnp  <- readr::read_csv(file.path(SUPP, "weekly_trend_nonparametric.csv"), show_col_types = FALSE)
tgs  <- readr::read_csv(file.path(SUPP, "weekly_trend_group_slopes.csv"), show_col_types = FALSE)
panel <- readr::read_csv(file.path(SUPP, "weekly_panel_atrisk.csv"), show_col_types = FALSE)

# Reported nowhere in the manuscript as a test. Same-day conjunction was
# removed from Supplementary Table 5; in the paper it survives only as means in
# Supplementary Table 7. The tests are kept here so the repository is complete.
CONJ_LOC <- "repository only (not reported as a test; conjunction appears in S-Table 7 as means)"
# The text makes no per-week claim, so these are not quoted anywhere. They stay
# in the manifest because the per-week n is what the S-Figure 4 legend needs.
WK_LOC <- "repository only (no per-week claim in the text); per-week n used by the S-Figure 4 legend"

key <- c("Evening compliance" = "evening", "Momentary compliance" = "momentary",
         "Any-prompt compliance" = "anyprompt", "Composite compliance" = "composite",
         "Same-day conjunction" = "conjunction")
spec_tag <- c("at-risk window" = "A", "last check-in" = "B", "at-risk, denom 7" = "C")

# A, B, C: linear mixed models, read from R/13's output (fitted once, there)
for (i in seq_len(nrow(trm))) {
  r <- trm[i, ]
  if (r$model != "week only") next
  base_outcome <- sub(" \\(fixed 7-day denom\\)$", " compliance", r$outcome)
  base_outcome <- sub("^Same-day conjunction compliance$", "Same-day conjunction", base_outcome)
  if (!base_outcome %in% names(key)) next
  tag <- spec_tag[[r$definition]]
  .k <- key[[base_outcome]]
  sid <- sprintf("TRJ_%s_%s", tag, .k)
  .loc <- if (.k == "conjunction") CONJ_LOC else
    sprintf("S-Table 5 row \"%s\", column \"%s\"; main text", r$definition, base_outcome)
  add_row(sid, "supplement", S_SR3, .loc,
          sprintf("%s, within-person weekly slope (%s)", base_outcome, r$definition),
          test = "linear mixed model", script = "R/13_weekly_trends.R",
          n_obs = r$n_obs, n_total = r$n_participants,
          stat_name = "t", stat_value = r$t_value, df1 = r$df, p_value = r$p_value,
          es_name = "beta", es_value = r$slope_pp_per_week,
          es_ci_low = r$ci_low, es_ci_high = r$ci_high,
          es_ci_method = "Wald (Satterthwaite df)", es_units = "pp/week",
          formatted = sprintf("beta = %s pp/week, t(%s) = %s, %s, %s",
                              nf(r$slope_pp_per_week), nf(r$df, 1), nf(r$t_value),
                              fmt_p(r$p_value), ci(r$ci_low, r$ci_high)))
}

# D: binomial GLMM
for (i in seq_len(nrow(tgl))) {
  r <- tgl[i, ]
  add_row(sprintf("TRJ_D_%s", key[[r$outcome]]), "supplement", S_SR3,
          if (key[[r$outcome]] == "conjunction") CONJ_LOC else
            sprintf("S-Table 5 row \"Binomial GLMM\", column \"%s\"; main text", r$outcome),
          sprintf("%s, binomial GLMM of days/7 on week", r$outcome),
          test = "binomial GLMM", script = "R/13_weekly_trends.R",
          n_obs = r$n_obs, n_total = r$n_participants,
          stat_name = "z", stat_value = r$z_value, p_value = r$p_value,
          es_name = "OR", es_value = r$odds_ratio,
          es_ci_low = exp(r$ci_low), es_ci_high = exp(r$ci_high),
          es_ci_method = "Wald", es_units = "per week",
          formatted = sprintf("z = %s, %s, OR = %s, %s", nf(r$z_value),
                              fmt_p(r$p_value), nf(r$odds_ratio, 3),
                              ci(exp(r$ci_low), exp(r$ci_high), 3)))
}

# E: per-participant OLS slopes tested against zero (Wilcoxon signed-rank)
for (i in seq_len(nrow(tnp))) {
  r <- tnp[i, ]
  add_row(sprintf("TRJ_E_%s", key[[r$outcome]]), "supplement", S_SR3,
          if (key[[r$outcome]] == "conjunction") CONJ_LOC else
            sprintf("S-Table 5 row \"Per-participant OLS + Wilcoxon\", column \"%s\"; main text", r$outcome),
          sprintf("%s, per-participant OLS slopes tested against zero", r$outcome),
          test = "Wilcoxon signed-rank", script = "R/13_weekly_trends.R",
          n_total = r$n_participants,
          stat_name = "V", stat_value = r$V, p_value = r$p_value,
          es_name = "Hodges-Lehmann pseudomedian", es_value = r$pseudomedian,
          es_ci_low = r$ci_low, es_ci_high = r$ci_high,
          es_ci_method = "Wilcoxon (exact = FALSE)", es_units = "pp/week",
          hl_value = r$pseudomedian, hl_ci_low = r$ci_low, hl_ci_high = r$ci_high,
          formatted = sprintf("V = %s, %s, HL = %s pp/week, %s",
                              nf_rank(r$V), fmt_p(r$p_value), nf(r$pseudomedian),
                              ci(r$ci_low, r$ci_high)))
}

# Truncation models: fitted here, on the exported panel, because no other
# script computes them. The text quotes p = .145, .278 and .011.
cat("  truncation models (8, 10, 12 weeks) ...\n")
for (K in c(8, 10, 12)) {
  d <- panel %>% filter(study_week <= K) %>%
    mutate(week = study_week, participant = factor(participant_id))
  m <- suppressMessages(suppressWarnings(
    lmerTest::lmer(composite ~ week + (week | participant), data = d, REML = TRUE,
                   control = lmerControl(optimizer = "bobyqa",
                                         optCtrl = list(maxfun = 2e5)))))
  reg_lmm(sprintf("TRJ_trunc%d_composite", K), "main", S_TRJ, "text",
          sprintf("Composite compliance, within-person slope, first %d weeks only", K),
          m, "week", script = "R/20_stats_manifest.R")
}

# ══════════════════════════════════════════════════════════════════════════
# INTERACTION MODELS — S-Table 6 (12 rows, plus conjunction)
# ══════════════════════════════════════════════════════════════════════════
cat("Interaction models ...\n")
S_SR2 <- "Supplement > S-Results 2: Group comparisons"
for (i in seq_len(nrow(tgs))) {
  r <- tgs[i, ]; k <- key[[r$outcome]]
  g <- trm %>% filter(outcome == r$outcome, model == "week * group")
  for (part in c("healthy", "pain", "interaction")) {
    sid <- sprintf("TRJ_INT_%s_%s", k, part)
    vals <- switch(part,
      healthy     = list(r$healthy_slope, r$healthy_ci_low, r$healthy_ci_high,
                         r$healthy_p, g$healthy_t, g$healthy_df,
                         "simple slope, Healthy"),
      pain        = list(r$pain_slope, r$pain_ci_low, r$pain_ci_high,
                         r$pain_p, g$pain_t, g$pain_df, "simple slope, Pain"),
      interaction = list(r$interaction_pp_wk, r$inter_ci_low, r$inter_ci_high,
                         r$interaction_p, g$inter_t, g$inter_df,
                         "week x group interaction (Pain vs Healthy)"))
    add_row(sid, "supplement", "Supplement > S-Results 2 and 3: Supplementary Table 6",
            if (k == "conjunction") CONJ_LOC else
              sprintf("S-Table 6 row \"%s\"%s", r$outcome,
                      if (part == "interaction") "; main text (Pain-status paragraph)" else ""),
            sprintf("%s, %s", r$outcome, vals[[7]]),
            test = "linear mixed model", script = "R/13_weekly_trends.R",
            n_obs = r$n_obs, n_total = r$n_participants,
            g1_label = "Healthy", g2_label = "Pain",
            stat_name = "t", stat_value = vals[[5]], df1 = vals[[6]],
            p_value = vals[[4]], es_name = "beta", es_value = vals[[1]],
            es_ci_low = vals[[2]], es_ci_high = vals[[3]],
            es_ci_method = "Wald (Satterthwaite df)", es_units = "pp/week",
            formatted = sprintf("beta = %s pp/week, t(%s) = %s, %s, %s",
                                nf(vals[[1]]), nf(vals[[6]], 1), nf(vals[[5]]),
                                fmt_p(vals[[4]]), ci(vals[[2]], vals[[3]])))
  }
}

# ══════════════════════════════════════════════════════════════════════════
# GROUP COMPARISONS — S-Table 4 (13 tests)
# ══════════════════════════════════════════════════════════════════════════
cat("Group comparisons ...\n")
pu <- readr::read_csv(file.path(SUPP, "per_user_metrics.csv"), show_col_types = FALSE)
puh <- pu %>% filter(pain_group_broad == "Healthy")
pup <- pu %>% filter(pain_group_broad == "Pain")
st4 <- readr::read_csv(file.path(SUPP, "stable4_engagement_bygroup.csv"), show_col_types = FALSE)
pub_p <- function(lbl) {
  v <- st4$p[st4$Metric == lbl]
  v <- suppressWarnings(as.numeric(gsub("[^0-9.]", "", v)))
  if (length(v) && !is.na(v[1])) v[1] else NA
}
grp_tests <- list(
  c("GRP_full_totalcheckins", "n_checkins",        "Total check-ins",                1),
  c("GRP_full_activedays",    "n_days_active",     "Active days",                    1),
  c("GRP_full_coverage",      "temporal_coverage", "Temporal coverage, %",         100),
  c("GRP_full_perday",        "ci_per_day",        "Check-ins per active day",       1),
  c("GRP_full_interval",      "median_ici_hours",  "Inter-check-in interval, hours", 1),
  c("GRP_full_comp_evening",  "pct_evening",       "Composition: % evening",         1),
  c("GRP_full_comp_momentary","pct_momentary",     "Composition: % momentary",       1),
  c("GRP_full_comp_voluntary","pct_voluntary",     "Composition: % voluntary",       1),
  c("GRP_full_evening",       "compliance_evening","Evening compliance, %",          1),
  c("GRP_full_momentary",     "compliance_momentary","Momentary compliance, %",      1),
  c("GRP_full_anyprompt",     "compliance_either", "Any-prompt compliance, %",       1),
  c("GRP_full_composite",     "compliance_prompted","Composite compliance, %",       1))
for (r in grp_tests) {
  mult <- as.numeric(r[4])
  extra <- if (r[1] %in% c("GRP_full_evening", "GRP_full_anyprompt"))
    "; main Discussion (\"both p < 0.05\")" else ""
  reg_wilcox_rs(r[1], "supplement", S_SR2,
                sprintf("S-Table 4 row \"%s\"%s", r[3], extra),
                sprintf("%s, full window, Healthy vs Pain", r[3]),
                puh[[r[2]]] * mult, pup[[r[2]]] * mult, "Healthy", "Pain",
                script = "R/08_group_aggregate.R", published_p = pub_p(r[3]))
}
# Engagement tiers, 3 x 2
tier_tab <- table(factor(pu$engagement_tier, levels = c("High", "Moderate", "Low")),
                  pu$pain_group_broad)
reg_fisher_rxc("GRP_full_tiers", "supplement", S_SR2,
               "S-Table 4 rows \"Engagement tier\"; text; S-Figure 3D legend",
               "Engagement tier (High/Moderate/Low), Healthy vs Pain",
               tier_tab, "Healthy", "Pain", script = "R/08_group_aggregate.R")

# ══════════════════════════════════════════════════════════════════════════
# WEEKLY GROUP COMPARISONS — 17 weeks x 3 metrics
# ══════════════════════════════════════════════════════════════════════════
cat("Weekly group comparisons (17 weeks x 3 metrics) ...\n")
S_WK <- "Supplement > S-Results 2: weekly group comparisons (Supplementary Figure 4)"
wgc <- readr::read_csv(file.path(SUPP, "weekly_group_compliance.csv"), show_col_types = FALSE)
wk_metrics <- list(
  c("WK_checkins",  "n_checkins",           "Check-ins per week (per at-risk participant)"),
  c("WK_evening",   "compliance_evening",   "Weekly evening compliance"),
  c("WK_momentary", "compliance_momentary", "Weekly momentary compliance"))
for (m in wk_metrics) {
  for (w in 1:N_WEEKS) {
    d <- wgc %>% filter(study_week == w, !is.na(.data[[m[2]]]))
    xg1 <- d[[m[2]]][d$pain_group_broad == "Healthy"]
    xg2 <- d[[m[2]]][d$pain_group_broad == "Pain"]
    if (length(xg1) < 2 || length(xg2) < 2) next
    mult <- if (grepl("compliance", m[2])) 100 else 1
    reg_wilcox_rs(sprintf("%s_w%02d", m[1], w), "supplement", S_WK,
                  WK_LOC,
                  sprintf("%s, week %d, Healthy vs Pain", m[3], w),
                  xg1 * mult, xg2 * mult, "Healthy", "Pain",
                  script = "R/20_stats_manifest.R",
                  es_units = if (mult == 100) "percentage points" else "check-ins")
  }
}

# ══════════════════════════════════════════════════════════════════════════
# PREDICTION — S-Results 1 (5 univariate tests)
# ══════════════════════════════════════════════════════════════════════════
if (HAS_RESTRICTED) {
cat("Prediction univariate tests ...\n")
.REQ <- TRUE
S_SR1 <- "Supplement > S-Results 1: Prediction of disengagement"
# R/05 exports the exact modelling sample it uses, so the univariate tests here
# describe the same 192 participants as Supplementary Figure 2 and S-Results 1.
# Rebuilding it from retention_event_dates gives 193: the week-1 exclusion turns
# on survival_days as R/05 derives it, which that file does not carry.
mlbase <- readr::read_csv(file.path(SUPP, "prediction_modelling_sample.csv"),
                          show_col_types = FALSE)
mlr <- mlbase %>% filter(disengaged == 0); mld <- mlbase %>% filter(disengaged == 1)
cat(sprintf("  modelling sample N = %d (retained %d, disengaged %d)\n",
            nrow(mlbase), nrow(mlr), nrow(mld)))
ml_tests <- list(
  c("ML_wilcox_w1days",    "week1_days_active", "Week-1 active days",   "S-Figure 2D legend; text"),
  c("ML_wilcox_pcs",       "pcs",               "Pain catastrophizing", "S-Figure 2C legend; text"),
  c("ML_wilcox_age",       "age",               "Age",                  "S-Figure 2C legend; text"),
  c("ML_wilcox_painint",   "pain_intensity",    "Pain intensity",       "S-Figure 2C legend; text"),
  c("ML_wilcox_w1checkins","week1_n_checkins",  "Week-1 check-in count","text"))
for (r in ml_tests)
  reg_wilcox_rs(r[1], "supplement", S_SR1, r[4],
                sprintf("%s, retained vs disengaged", r[3]),
                mlr[[r[2]]], mld[[r[2]]], "Retained", "Disengaged",
                script = "R/05_prediction.R")
.REQ <- FALSE
} else cat("Prediction univariate tests ... SKIPPED (needs the restricted file)\n")

# ══════════════════════════════════════════════════════════════════════════
# RESPONSE DURATION — S-Results 5
# ══════════════════════════════════════════════════════════════════════════
cat("Response duration ...\n")
S_SR5 <- "Supplement > S-Results 5: Response duration (Supplementary Figure 5)"
pd <- readr::read_csv(file.path(DATA_DIR, "p1_paradata.csv"), show_col_types = FALSE) %>%
  inner_join(participants %>% select(participant_id, enroll_date), by = "participant_id") %>%
  mutate(study_day = as.integer(as.Date(created_at) - as.Date(enroll_date)) + 1L) %>%
  filter(study_day >= 1, study_day <= N_WEEKS * 7,
         duration_s > 0, duration_s <= 3600) %>%
  mutate(week = pmin(ceiling(study_day / 7), N_WEEKS),
         participant = factor(participant_id))
eve <- pd %>% filter(subtype == "evening")
lmm_dur <- function(d) suppressWarnings(
  lmerTest::lmer(log(duration_s) ~ week + (week | participant), d,
                 control = lmerControl(calc.derivs = FALSE)))
pct_lab <- function(b) sprintf("%+.2f%%/week", 100 * (exp(b) - 1))

for (r in list(c("DUR_slope_overall", "all weeks", "0"),
               c("DUR_slope_w1_8",    "weeks 1-8", "8"),
               c("DUR_slope_w9_17",   "weeks 9-17", "9"))) {
  d <- if (r[3] == "0") eve else if (r[3] == "8") eve %>% filter(week <= 8) else eve %>% filter(week >= 9)
  m <- lmm_dur(d)
  reg_lmm_pct(r[1], "supplement", S_SR5, "text",
              sprintf("Evening check-in duration, within-person trend, %s", r[2]),
              m, "week", script = "R/19_checkin_duration.R")
}
m_q <- suppressWarnings(lmerTest::lmer(log(duration_s) ~ week + I(week^2) + (week | participant),
                                       eve, control = lmerControl(calc.derivs = FALSE)))
reg_lmm("DUR_quadratic", "supplement", S_SR5, "text",
        "Evening duration, quadratic term in week (positive = decelerating)",
        m_q, "I(week^2)", script = "R/19_checkin_duration.R",
        es_units = "log-s/week^2", digits = 4)
mu <- eve %>% group_by(participant_id) %>% mutate(wbar = mean(week)) %>% ungroup()
m_mu <- suppressWarnings(lmerTest::lmer(log(duration_s) ~ week + wbar + (week | participant),
                                        mu, control = lmerControl(calc.derivs = FALSE)))
reg_lmm_pct("DUR_mundlak_within", "supplement", S_SR5, "text",
            "Evening duration, within-person component (Mundlak decomposition)",
            m_mu, "week", script = "R/19_checkin_duration.R")
reg_lmm_pct("DUR_mundlak_between", "supplement", S_SR5, "text",
            "Evening duration, between-person component (Mundlak decomposition)",
            m_mu, "wbar", script = "R/19_checkin_duration.R")
ez <- eve %>% filter(!is.na(pain_reported))
m_b <- suppressWarnings(lmerTest::lmer(log(duration_s) ~ week + pain_reported + (week | participant),
                                       ez, control = lmerControl(calc.derivs = FALSE)))
reg_lmm_pct("DUR_pain_vs_zero", "supplement", S_SR5, "text",
            "Evening duration, pain above zero vs pain of zero (mixed model, not a two-sample test: check-ins are nested within participants)",
            m_b, "pain_reported", script = "R/19_checkin_duration.R", es_units = "%")
reg_lmm_pct("DUR_slope_adjusted", "supplement", S_SR5, "text",
            "Evening duration, weekly trend adjusted for the pain-above-zero branch",
            m_b, "week", script = "R/19_checkin_duration.R")
m_log <- suppressWarnings(lmerTest::lmer(log(duration_s) ~ log(week) + (week | participant),
                                         eve, control = lmerControl(calc.derivs = FALSE)))
reg_descriptive("DUR_aic", "supplement", S_SR5, "text",
                "Logarithmic vs linear fit in week, AIC comparison",
                value = AIC(lmm_dur(eve)) - AIC(m_log), script = "R/19_checkin_duration.R",
                es_name = "delta AIC",
                formatted = sprintf("AIC linear %s vs log(week) %s; log fits better by %s",
                                    nf(AIC(lmm_dur(eve)), 1), nf(AIC(m_log), 1),
                                    nf(AIC(lmm_dur(eve)) - AIC(m_log), 1)))

# ══════════════════════════════════════════════════════════════════════════
# NOT COMPUTABLE FROM THE PUBLIC DATA
# ══════════════════════════════════════════════════════════════════════════
# Voluntary versus momentary pain intensity. Reproducible from the release:
# data/p1_pain_by_type.csv carries each participant's mean pain for each
# check-in type, which is what this paired test consumes. Per-check-in ratings
# are not published and are not needed for it.
cat("Voluntary vs momentary pain ...\n")
pbt <- readr::read_csv(file.path(DATA_DIR, "p1_pain_by_type.csv"),
                       show_col_types = FALSE) %>%
  filter(!is.na(mean_pain_momentary), !is.na(mean_pain_voluntary))
{
  w  <- suppressWarnings(wilcox.test(pbt$mean_pain_momentary, pbt$mean_pain_voluntary,
                                     paired = TRUE, conf.int = TRUE, exact = FALSE))
  rb <- suppressWarnings(effectsize::rank_biserial(pbt$mean_pain_momentary,
                                                   pbt$mean_pain_voluntary,
                                                   paired = TRUE, ci = 0.95))
  # Cross-check against the internal pipeline's own run of this test, when its
  # output happens to be present. Absent in a public clone, and skipped then.
  .vf <- file.path(SUPP, "checkin_type_pain_tests.csv")
  if (file.exists(.vf)) {
    .v <- readr::read_csv(.vf, show_col_types = FALSE) %>%
      filter(group == "Overall", encoding == "restored", min_ratings_per_type == 1)
    if (nrow(.v) == 1 && abs(unname(w$statistic) - .v$V) > 1e-6)
      warning(sprintf("VOL_signedrank_all: public V = %s but the internal run reports %s",
                      w$statistic, .v$V), call. = FALSE)
  }
  add_row("VOL_signedrank_all", "main",
          "Discussion > Voluntary check-ins capture engagement that prompted compliance metrics miss",
          "text", paste("Within-person mean pain intensity, momentary minus voluntary;",
                        "negative = higher pain at voluntary check-ins"),
          test = "Wilcoxon signed-rank", script = "R/20_stats_manifest.R",
          n_total = nrow(pbt), g1_label = "Momentary", g2_label = "Voluntary",
          g1_summary = sprintf("mean %.2f", mean(pbt$mean_pain_momentary)),
          g2_summary = sprintf("mean %.2f", mean(pbt$mean_pain_voluntary)),
          stat_name = "V", stat_value = unname(w$statistic), p_value = w$p.value,
          es_name = "matched rank-biserial r", es_value = rb$r_rank_biserial,
          es_ci_low = rb$CI_low, es_ci_high = rb$CI_high,
          es_ci_method = "Wilcoxon (paired, exact = FALSE); HL in the hl_ columns",
          es_units = "points (0-10)",
          hl_value = unname(w$estimate),
          hl_ci_low = w$conf.int[1], hl_ci_high = w$conf.int[2],
          formatted = sprintf("V = %s, %s, HL = %s points, %s (momentary minus voluntary), r = %s",
                              nf_rank(unname(w$statistic)), fmt_p(w$p.value),
                              nf(unname(w$estimate), 3),
                              ci(w$conf.int[1], w$conf.int[2], 3),
                              nf(rb$r_rank_biserial)))
}

# ── Supporting values for the Reviewer 1 comment 2 reply ──────────────────
# Same script, data and sign convention as the headline test above.
S_R1C2 <- "Response to reviewers > Reviewer 1, comment 2"
pbt_g <- readr::read_csv(file.path(DATA_DIR, "p1_pain_by_type.csv"),
                         show_col_types = FALSE) %>%
  left_join(participants %>% select(participant_id, pain_group_broad),
            by = "participant_id") %>%
  filter(!is.na(mean_pain_momentary), !is.na(mean_pain_voluntary))

# Medians ACROSS participants of each person's MEAN pain, matching the paired
# test, which also operates on person means.
for (g in list(c("VOL_median_overall", "Overall", "all participants with both check-in types"),
               c("VOL_median_pain", "Pain", "Pain group only"))) {
  d <- if (g[2] == "Overall") pbt_g else pbt_g %>% filter(pain_group_broad == g[2])
  reg_descriptive(g[1], "main", S_R1C2, "response letter, R1 comment 2",
                  sprintf("Median within-person mean pain intensity, voluntary vs momentary, %s", g[3]),
                  value = median(d$mean_pain_voluntary) - median(d$mean_pain_momentary),
                  script = "R/20_stats_manifest.R",
                  es_name = "median difference", units = "points (0-10)",
                  formatted = sprintf("voluntary %.2f vs momentary %.2f (medians of person means, n = %d)",
                                      median(d$mean_pain_voluntary),
                                      median(d$mean_pain_momentary), nrow(d)))
}

# Paired tests on the two restricted samples.
for (g in list(c("VOL_signedrank_min3", "min3", "participants with at least 3 ratings of each type"),
               c("VOL_signedrank_healthy", "Healthy", "Healthy group only"))) {
  d <- if (g[2] == "min3") pbt_g %>% filter(n_momentary >= 3, n_voluntary >= 3)
       else pbt_g %>% filter(pain_group_broad == "Healthy")
  w <- suppressWarnings(wilcox.test(d$mean_pain_momentary, d$mean_pain_voluntary,
                                    paired = TRUE, conf.int = TRUE, exact = FALSE))
  add_row(g[1], "main", S_R1C2, "response letter, R1 comment 2",
          sprintf("Within-person mean pain, momentary minus voluntary, %s", g[3]),
          test = "Wilcoxon signed-rank", script = "R/20_stats_manifest.R",
          n_total = nrow(d), g1_label = "Momentary", g2_label = "Voluntary",
          stat_name = "V", stat_value = unname(w$statistic), p_value = w$p.value,
          es_name = "Hodges-Lehmann median difference", es_value = unname(w$estimate),
          es_ci_low = w$conf.int[1], es_ci_high = w$conf.int[2],
          es_ci_method = "Wilcoxon (paired, exact = FALSE)", es_units = "points (0-10)",
          hl_value = unname(w$estimate),
          hl_ci_low = w$conf.int[1], hl_ci_high = w$conf.int[2],
          formatted = sprintf("V = %s, %s, HL = %s points, %s, n = %d",
                              nf_rank(unname(w$statistic)), fmt_p(w$p.value),
                              nf(unname(w$estimate), 3),
                              ci(w$conf.int[1], w$conf.int[2], 3), nrow(d)))
}

# Distribution overlap, recomputed here from data/p1_pain_bins.csv -- the same
# binned counts the internal pipeline uses -- so the published value and this
# one are the same
# number by construction, and the manifest warns if they ever diverge.
.wsd <- function(m, w) { mu <- sum(w * m) / sum(w); sqrt(sum(w * (m - mu)^2) / sum(w)) }
.wq  <- function(m, w, p) { o <- order(m); m <- m[o]; w <- w[o]
                            m[which(cumsum(w) / sum(w) >= p)[1]] }
.bw  <- function(m, w) {
  N <- sum(w); sdv <- .wsd(m, w); iqr <- .wq(m, w, 0.75) - .wq(m, w, 0.25)
  0.9 * (if (iqr > 0) min(sdv, iqr / 1.349) else sdv) * N^(-1 / 5)
}
.ovl <- function(m1, n1, m2, n2, ng = 1024) {
  rng <- range(c(m1[n1 > 0], m2[n2 > 0]))
  d1 <- density(m1, weights = n1 / sum(n1), bw = .bw(m1, n1),
                from = rng[1], to = rng[2], n = ng)
  d2 <- density(m2, weights = n2 / sum(n2), bw = .bw(m2, n2),
                from = rng[1], to = rng[2], n = ng)
  sum(pmin(d1$y, d2$y)) * (d1$x[2] - d1$x[1])
}
bins <- readr::read_csv(file.path(DATA_DIR, "p1_pain_bins.csv"), show_col_types = FALSE)
ovl_for <- function(grp = NULL) {
  b <- if (is.null(grp)) bins else bins %>% filter(pain_group_broad == grp)
  b <- b %>% group_by(checkin_type, bin_mid) %>%
    summarise(n_ratings = sum(n_ratings), .groups = "drop")
  g0 <- tibble(bin_mid = sort(unique(b$bin_mid)))
  g <- function(ct) g0 %>%
    left_join(b %>% filter(checkin_type == ct), by = "bin_mid") %>%
    mutate(n_ratings = coalesce(n_ratings, 0L))
  m <- g("Momentary"); v <- g("Voluntary")
  .ovl(m$bin_mid, m$n_ratings, v$bin_mid, v$n_ratings)
}
.ovref <- file.path(SUPP, "checkin_type_pain_tests.csv")
.ovpub <- if (file.exists(.ovref))
  readr::read_csv(.ovref, show_col_types = FALSE) %>%
    filter(encoding == "restored", min_ratings_per_type == 1) else NULL
for (g in list(c("VOL_overlap_overall", "Overall"), c("VOL_overlap_pain", "Pain"))) {
  val <- ovl_for(if (g[2] == "Overall") NULL else g[2])
  if (!is.null(.ovpub)) {
    ref <- .ovpub$overlap_coef[.ovpub$group == g[2]]
    if (length(ref) && !is.na(ref[1]) && abs(val - ref[1]) > 1e-4)
      warning(sprintf("%s: from the release %.6f but the internal run reports %.6f",
                      g[1], val, ref[1]), call. = FALSE)
  }
  reg_descriptive(g[1], "main", S_R1C2,
                  "response letter, R1 comment 2; main-text Discussion",
                  sprintf("Overlap of the pain rating distributions, momentary vs voluntary, %s", g[2]),
                  value = val, script = "R/20_stats_manifest.R",
                  es_name = "overlapping coefficient (OVL)",
                  formatted = sprintf("OVL = %.2f (weighted kernel density on 0.1-point binned counts; exact value %.4f)",
                                      val, val))
}

cat("Figure counts ...\n")
we  <- readr::read_csv(file.path(SUPP, "weekly_engagement.csv"), show_col_types = FALSE)
wga <- readr::read_csv(file.path(SUPP, "weekly_group_agg.csv"), show_col_types = FALSE)

fc <- bind_rows(
  # Figure 6E/6F: overall weekly compliance. The momentary denominator is the
  # number of participants for whom the momentary prompt was operational.
  tibble(figure = "Figure 6", panel = "E", metric = "Evening compliance",
         group = "All", week = we$study_week,
         n_at_risk = we$n_at_risk, n_active = we$n_active,
         n_in_estimate = we$n_at_risk),
  tibble(figure = "Figure 6", panel = "F", metric = "Momentary compliance",
         group = "All", week = we$study_week,
         n_at_risk = we$n_at_risk, n_active = we$n_active,
         n_in_estimate = we$n_mom_avail),
  # Supplementary Figure 4 A, C-F: by group
  wga %>% transmute(figure = "S-Figure 4", panel = "A",
                    metric = "Participants at risk and active",
                    group = pain_group_broad, week = study_week,
                    n_at_risk, n_active, n_in_estimate = n_at_risk),
  wga %>% transmute(figure = "S-Figure 4", panel = "C",
                    metric = "Mean check-ins per at-risk user",
                    group = pain_group_broad, week = study_week,
                    n_at_risk, n_active, n_in_estimate = n_at_risk),
  wga %>% transmute(figure = "S-Figure 4", panel = "D",
                    metric = "Mean check-ins per active user",
                    group = pain_group_broad, week = study_week,
                    n_at_risk, n_active, n_in_estimate = n_active),
  wga %>% transmute(figure = "S-Figure 4", panel = "E",
                    metric = "Evening compliance",
                    group = pain_group_broad, week = study_week,
                    n_at_risk, n_active, n_in_estimate = n_at_risk),
  wga %>% transmute(figure = "S-Figure 4", panel = "F",
                    metric = "Momentary compliance",
                    group = pain_group_broad, week = study_week,
                    n_at_risk, n_active, n_in_estimate = n_mom_avail),
  # Supplementary Figure 2C-D: retained and disengaged. The modelling sample is
  # defined by complete baseline data, so these counts need the restricted file.
  if (exists("mlbase"))
    tibble(figure = "S-Figure 2", panel = c("C", "D"),
           metric = "Retained vs disengaged", group = "All", week = NA_integer_,
           n_at_risk = nrow(mlbase), n_active = NA_integer_,
           n_in_estimate = nrow(mlbase)) %>%
      mutate(note = sprintf("retained %d, disengaged %d", nrow(mlr), nrow(mld)))
  else
    tibble(figure = character(), panel = character(), metric = character(),
           group = character(), week = integer(), n_at_risk = integer(),
           n_active = integer(), n_in_estimate = integer(), note = character())
) %>% mutate(note = ifelse(is.na(note), "", note))
readr::write_csv(fc, file.path(RESULTS_DIR, "figure_counts.csv"))
cat(sprintf("  \u2713 results/figure_counts.csv (%d rows)\n", nrow(fc)))

# ══════════════════════════════════════════════════════════════════════════
# WRITE THE MANIFEST
# ══════════════════════════════════════════════════════════════════════════
man <- bind_rows(.rows)
stopifnot("stat_id must be unique" = !any(duplicated(man$stat_id)))
readr::write_csv(man, file.path(RESULTS_DIR, "stats_manifest.csv"))
cat(sprintf("\n  \u2713 results/stats_manifest.csv (%d tests)\n", nrow(man)))

# ── Readable rendering, grouped by document and section ───────────────────
md <- c("# Statistics manifest",
        "",
        sprintf("Generated %s from commit `%s`.", format(Sys.time(), "%Y-%m-%d %H:%M"),
                tryCatch(substr(system("git rev-parse HEAD", intern = TRUE), 1, 8),
                         error = function(e) "unknown")),
        "",
        paste("Every inferential test reported in the manuscript or the Supplementary",
              "Information. Quote from the `formatted` column; do not retype numbers."),
        "",
        sprintf("**%d tests**: %d in the main text, %d in the supplement. %d could not be computed from the public data.",
                nrow(man), sum(man$document == "main"), sum(man$document == "supplement"),
                sum(man$status != "computed")),
        "")
for (doc in c("main", "supplement")) {
  md <- c(md, sprintf("## %s", ifelse(doc == "main", "Main text", "Supplement")), "")
  for (sec in unique(man$section[man$document == doc])) {
    sub <- man %>% filter(document == doc, section == sec)
    md <- c(md, sprintf("### %s", sec), "",
            "| stat_id | Description | n | Full statistics | Appears in |",
            "|---|---|---|---|---|")
    for (i in seq_len(nrow(sub))) {
      r <- sub[i, ]
      nlab <- if (!is.na(r$n_obs)) sprintf("%s obs / %s", format(r$n_obs, big.mark = ","),
                                           format(r$n_total, big.mark = ","))
              else if (!is.na(r$n_g1)) sprintf("%s vs %s", r$n_g1, r$n_g2)
              else if (!is.na(r$n_total)) format(r$n_total, big.mark = ",") else ""
      md <- c(md, sprintf("| `%s` | %s | %s | %s | %s |",
                          r$stat_id, r$description, nlab, r$formatted, r$locations))
    }
    md <- c(md, "")
  }
}
writeLines(md, file.path(RESULTS_DIR, "stats_manifest.md"))
cat(sprintf("  \u2713 results/stats_manifest.md\n"))

# ── Metadata sidecar ──────────────────────────────────────────────────────
# Provenance that is useful to a reader and reveals nothing about the study
# calendar or this machine. Deliberately omitted: a generation timestamp, the
# git commit and dirty flag (they refer to a private history that the public
# repository does not carry), and per-file modification dates. File sizes stay,
# because they let a reader check they downloaded the right Zenodo files.
meta <- list(
  n_tests = nrow(man),
  n_requiring_restricted = sum(man$requires_restricted),
  n_from_open_data_only = sum(!man$requires_restricted),
  restricted_file_present = HAS_RESTRICTED,
  data_files = lapply(
    c("p1_participants.csv", "p1_responses.csv", "p1_paradata.csv",
      "p1_table1_counts.csv", "p1_pain_by_type.csv", "p1_pain_bins.csv",
      "p1_momentary_availability.csv", "p1_consort.csv"),
    function(f) list(file = f,
                     bytes = unname(file.size(file.path(DATA_DIR, f))))),
  monte_carlo_B = MC_B, monte_carlo_seed = 42L,
  r_version = R.version.string,
  packages = lapply(c("lme4", "lmerTest", "survival", "effectsize", "dplyr"),
                    function(p) list(package = p,
                                     version = as.character(packageVersion(p))))
)
write_json(meta, file.path(RESULTS_DIR, "stats_manifest_meta.json"),
           auto_unbox = TRUE, pretty = TRUE)
cat("  \u2713 results/stats_manifest_meta.json\n")

cat("\n", strrep("-", 70), "\n", sep = "")
cat(sprintf("%d tests: %d main text, %d supplement\n", nrow(man),
            sum(man$document == "main"), sum(man$document == "supplement")))
cat(sprintf("  need the restricted file: %d | reproducible from the open files: %d\n",
            sum(man$requires_restricted), sum(!man$requires_restricted)))
if (!HAS_RESTRICTED)
  cat("  NOTE: run without the restricted file, so restricted rows are absent.\n")
print(as.data.frame(man %>% count(test, name = "n")), row.names = FALSE)
if (any(man$status != "computed"))
  cat(sprintf("\nNOT COMPUTED (%d): %s\n", sum(man$status != "computed"),
              paste(man$stat_id[man$status != "computed"], collapse = ", ")))

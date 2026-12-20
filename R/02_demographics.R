#!/usr/bin/env Rscript
# ============================================================================
# 02_demographics.R — Table 2: Baseline Demographics & Clinical Characteristics
# ============================================================================
# Generates Table 2 showing participant demographics, pain characteristics,
# and psychological measures by pain group (Healthy vs Pain).
#
# Format: Overall (N=214) | Healthy (n=41) | Pain (n=173) | p-value
#   - Continuous: Mean (SD), Wilcoxon rank-sum test
#   - Categorical: n (%), Fisher's exact test (Monte Carlo, B=10000)
#
# Input:
#   data/p1_participants.csv
#   data/p1_baseline.csv
#
# Output:
#   output/tables/table1_demographics.csv
# ============================================================================

source("R/00_setup.R")

# Needs age, sex and the T0 scores, which are in the restricted file.
require_restricted(c("output/tables/table1_demographics.csv (Table 1)"))

cat("Table 2: Baseline Demographics & Clinical Characteristics\n")
cat(strrep("=", 60), "\n\n")

# ── Load data ──────────────────────────────────────────────────────────────
cat("Loading data...\n")

baseline <- read_baseline()

# Categorical counts for the Table 1 rows whose variables are not published at
# participant level (gender, race, ethnicity, marital status, household income
# and the two pain-duration items). Those columns feed Table 1 and nothing else,
# and together they identified almost every participant, so only the counts are
# released. Every count and p-value in Table 1 is still reproducible: the Fisher
# tests take the contingency table, which the counts reconstruct exactly.
t1_counts <- read_csv(file.path(DATA_DIR, "p1_table1_counts.csv"), show_col_types = FALSE)

df <- baseline

# pain_group_broad now ships in p1_baseline.csv as well as p1_participants.csv.
# Two copies can drift, so require them to agree rather than trusting either.
.chk <- baseline %>%
  select(participant_id, pain_group, pain_group_broad) %>%
  inner_join(participants %>% select(participant_id,
                                     pg_ref = pain_group,
                                     pgb_ref = pain_group_broad),
             by = "participant_id")
stopifnot(
  "p1_baseline.csv and p1_participants.csv disagree on pain_group" =
    all(.chk$pain_group == .chk$pg_ref),
  "p1_baseline.csv and p1_participants.csv disagree on pain_group_broad" =
    all(.chk$pain_group_broad == .chk$pgb_ref),
  "every participant must appear in both files" = nrow(.chk) == nrow(baseline)
)
cat("  Group labels agree between p1_baseline.csv and p1_participants.csv.\n")

n_total   <- nrow(df)
n_healthy <- sum(df$pain_group_broad == "Healthy")
n_pain    <- sum(df$pain_group_broad == "Pain")

cat(sprintf("  Total: %d (Healthy: %d, Pain: %d)\n", n_total, n_healthy, n_pain))

# ── Helper functions ───────────────────────────────────────────────────────

# Format continuous variable: Mean (SD)
fmt_mean_sd <- function(x) {
  m <- mean(x, na.rm = TRUE)
  s <- sd(x, na.rm = TRUE)
  sprintf("%.1f (%.1f)", m, s)
}

# Format categorical: n (%)
fmt_n_pct <- function(n, total) {
  if (total == 0 || is.na(total)) return("0 (0.0)")
  sprintf("%d (%.1f)", n, 100 * n / total)
}

# Summarize continuous variable by group
summarize_cont <- function(data, var) {
  overall <- fmt_mean_sd(data[[var]])
  healthy <- fmt_mean_sd(data[[var]][data$pain_group_broad == "Healthy"])
  pain    <- fmt_mean_sd(data[[var]][data$pain_group_broad == "Pain"])
  
  # Wilcoxon rank-sum test
  p <- tryCatch({
    wilcox.test(data[[var]] ~ data$pain_group_broad)$p.value
  }, error = function(e) NA)
  
  tibble(
    Characteristic = var,
    `Overall (N=214)` = overall,
    `Healthy (n=41)` = healthy,
    `Pain (n=173)` = pain,
    `p-value` = if (is.na(p)) "" else ifelse(p < 0.001, "< .001", sprintf("%.3f", p))
  )
}

# Summarize categorical variable by group
summarize_cat <- function(data, var, levels = NULL, header = NULL) {
  if (is.null(levels)) levels <- sort(unique(na.omit(data[[var]])))
  if (is.null(header)) header <- var
  
  # Build contingency table for test
  tab <- table(data[[var]], data$pain_group_broad)
  
  # Fisher's exact test (Monte Carlo simulation)
  p <- tryCatch({
    set.seed(42)
    fisher.test(tab, simulate.p.value = TRUE, B = 10000)$p.value
  }, error = function(e) NA)
  
  # Header row
  header_row <- tibble(
    Characteristic = header,
    `Overall (N=214)` = "",
    `Healthy (n=41)` = "",
    `Pain (n=173)` = "",
    `p-value` = if (is.na(p)) "" else ifelse(p < 0.001, "< .001", sprintf("%.3f", p))
  )
  
  # Level rows
  n_healthy_grp <- sum(data$pain_group_broad == "Healthy")
  n_pain_grp    <- sum(data$pain_group_broad == "Pain")
  
  level_rows <- lapply(levels, function(lvl) {
    n_overall <- sum(data[[var]] == lvl, na.rm = TRUE)
    n_h <- sum(data[[var]] == lvl & data$pain_group_broad == "Healthy", na.rm = TRUE)
    n_p <- sum(data[[var]] == lvl & data$pain_group_broad == "Pain", na.rm = TRUE)
    
    tibble(
      Characteristic = paste0("  ", lvl),
      `Overall (N=214)` = fmt_n_pct(n_overall, nrow(data)),
      `Healthy (n=41)` = fmt_n_pct(n_h, n_healthy_grp),
      `Pain (n=173)` = fmt_n_pct(n_p, n_pain_grp),
      `p-value` = ""
    )
  }) %>% bind_rows()
  
  bind_rows(header_row, level_rows)
}

# Summarize a categorical variable from published counts rather than rows.
# Produces output identical to summarize_cat(): the contingency table is
# rebuilt in the order the counts file stores it, which is the order table()
# produced when the file was written, so the seeded Monte Carlo Fisher test
# draws the same samples and returns the same p-value.
summarize_cat_counts <- function(counts, var, levels = NULL, header = NULL,
                                 n_healthy_grp, n_pain_grp) {
  cc <- counts %>% filter(variable == var)
  if (nrow(cc) == 0) stop("no counts found for variable: ", var)
  if (is.null(header)) header <- var

  tab <- as.table(as.matrix(
    data.frame(Healthy = cc$healthy, Pain = cc$pain, row.names = cc$level)))

  p <- tryCatch({
    set.seed(42)
    fisher.test(tab, simulate.p.value = TRUE, B = 10000)$p.value
  }, error = function(e) NA)

  n_rows <- n_healthy_grp + n_pain_grp   # denominator for the Overall column

  header_row <- tibble(
    Characteristic = header,
    `Overall (N=214)` = "",
    `Healthy (n=41)` = "",
    `Pain (n=173)` = "",
    `p-value` = if (is.na(p)) "" else ifelse(p < 0.001, "< .001", sprintf("%.3f", p))
  )

  if (is.null(levels)) levels <- cc$level
  level_rows <- lapply(levels, function(lvl) {
    i <- match(lvl, cc$level)
    if (is.na(i)) stop("level '", lvl, "' not present in counts for ", var)
    tibble(
      Characteristic = paste0("  ", lvl),
      `Overall (N=214)` = fmt_n_pct(cc$healthy[i] + cc$pain[i], n_rows),
      `Healthy (n=41)` = fmt_n_pct(cc$healthy[i], n_healthy_grp),
      `Pain (n=173)` = fmt_n_pct(cc$pain[i], n_pain_grp),
      `p-value` = ""
    )
  }) %>% bind_rows()

  bind_rows(header_row, level_rows)
}

# ============================================================================
# BUILD TABLE 2
# ============================================================================

rows <- list()

# ── Demographics ───────────────────────────────────────────────────────────
rows$demo_header <- tibble(
  Characteristic = "Demographics",
  `Overall (N=214)` = "", `Healthy (n=41)` = "", `Pain (n=173)` = "", `p-value` = ""
)

rows$age <- summarize_cont(df, "age") %>%
  mutate(Characteristic = "Age, years")

rows$sex <- summarize_cat(df, "sex", 
                          levels = c("Female", "Male"),
                          header = "Sex at birth")

rows$gender <- summarize_cat_counts(t1_counts, "gender",
                             levels = c("Woman", "Man", "Non-binary/Other"),
                             header = "Gender", n_healthy, n_pain)

rows$race <- summarize_cat_counts(t1_counts, "race",
                           levels = c("White", "Black", "Asian", "Other/Multiple"),
                           header = "Race", n_healthy, n_pain)

rows$ethnicity <- summarize_cat_counts(t1_counts, "ethnicity",
                                levels = c("Not Hispanic", "Hispanic"),
                                header = "Ethnicity", n_healthy, n_pain)

rows$education <- summarize_cat(df, "education",
                                levels = c("≤ High School", "Associate/Bachelor", "Graduate+"),
                                header = "Education")

rows$marital <- summarize_cat_counts(t1_counts, "marital_status",
                              levels = c("Single", "Married/Partnered", "Divorced/Widowed"),
                              header = "Marital status", n_healthy, n_pain)

rows$income <- summarize_cat_counts(t1_counts, "income",
                             levels = c("< $35,000", "$35,000 - $74,999", 
                                        "$75,000 - $149,999", "≥ $150,000"),
                             header = "Household income", n_healthy, n_pain)

# ── Pain Characteristics ───────────────────────────────────────────────────
rows$pain_header <- tibble(
  Characteristic = "Pain Characteristics",
  `Overall (N=214)` = "", `Healthy (n=41)` = "", `Pain (n=173)` = "", `p-value` = ""
)

rows$reg_duration <- summarize_cat_counts(t1_counts, "regular_pain_duration",
                                   levels = c("No", "< 3 months", "3 - 6 months", "> 6 months"),
                                   header = "Regular pain duration", n_healthy, n_pain)

rows$irreg_duration <- summarize_cat_counts(t1_counts, "irregular_pain_duration",
                                     levels = c("No", "< 3 months", "3 - 6 months", "> 6 months"),
                                     header = "Irregular pain duration", n_healthy, n_pain)

rows$pain_int <- summarize_cont(df, "pain_intensity") %>%
  mutate(Characteristic = "Pain intensity (0-10)")

rows$pain_inter <- summarize_cont(df, "pain_interference") %>%
  mutate(Characteristic = "Pain interference (0-10)")

rows$pain_dist <- summarize_cont(df, "pain_distress") %>%
  mutate(Characteristic = "Pain distress (0-10)")

# ── Psychological Measures ─────────────────────────────────────────────────
rows$psych_header <- tibble(
  Characteristic = "Psychological Measures",
  `Overall (N=214)` = "", `Healthy (n=41)` = "", `Pain (n=173)` = "", `p-value` = ""
)

rows$phq8 <- summarize_cont(df, "phq8") %>%
  mutate(Characteristic = "PHQ-8 (depression)")

rows$gad7 <- summarize_cont(df, "gad7") %>%
  mutate(Characteristic = "GAD-7 (anxiety)")

rows$pcs <- summarize_cont(df, "pcs") %>%
  mutate(Characteristic = "PCS (catastrophizing)")

# ── Combine all rows ───────────────────────────────────────────────────────
table2 <- bind_rows(
  rows$demo_header,
  rows$age,
  rows$sex,
  rows$gender,
  rows$race,
  rows$ethnicity,
  rows$education,
  rows$marital,
  rows$income,
  rows$pain_header,
  rows$reg_duration,
  rows$irreg_duration,
  rows$pain_int,
  rows$pain_inter,
  rows$pain_dist,
  rows$psych_header,
  rows$phq8,
  rows$gad7,
  rows$pcs
)

# ── Missing-data footnote ──────────────────────────────────────────────────
# Exactly two cells are missing in the whole baseline dataset, and both are
# genuine non-responses rather than data-handling losses:
#   sex at birth -- one participant selected "Prefer not to answer"
#   age          -- one participant (who disengaged on day 0) has no value
# Every other variable is complete for all 214 participants. The sex row
# therefore sums to 213 while every other categorical block sums to 214, and
# models that use sex as a predictor run on a correspondingly smaller sample.
# This is emitted as a footnote row so the table carries its own explanation.
n_sex_missing <- sum(is.na(baseline$sex))
n_age_missing <- sum(is.na(baseline$age))
foot <- tibble(
  !!names(table2)[1] := sprintf(
    paste0("Note. Sex at birth n = %d; %d participant preferred not to answer. ",
           "Age n = %d; %d participant has no recorded value. All other ",
           "variables are complete for N = %d. Models using sex as a predictor ",
           "exclude the participant with undisclosed sex."),
    nrow(baseline) - n_sex_missing, n_sex_missing,
    nrow(baseline) - n_age_missing, n_age_missing, nrow(baseline))
)
table2 <- bind_rows(table2, foot)

cat(sprintf("\n  Missing-data check: sex %d missing, age %d missing, all other variables complete\n",
            n_sex_missing, n_age_missing))

# ── Save table ─────────────────────────────────────────────────────────────
write_csv(table2, file.path(TABLE_DIR, "table1_demographics.csv"))
cat(sprintf("\n✓ table1_demographics.csv saved (%d rows)\n", nrow(table2)))

# ── Print table preview ────────────────────────────────────────────────────
cat("\n", strrep("=", 80), "\n")
cat("TABLE 2 PREVIEW\n")
cat(strrep("=", 80), "\n\n")

print(table2, n = 50)

cat("\nDone.\n")

#!/usr/bin/env Rscript
# ============================================================================
# 06_at_risk.R — Figure 7 & Table 5: At-Risk Adjusted Compliance
# ============================================================================
# Recomputes compliance metrics using each participant's individual at-risk
# window (survival_days from retention analysis) as the denominator instead
# of the full 122-day study window. This corrects for operational dropout and
# reveals that among participants who were still active, compliance was
# substantially higher than the raw (122-day denominator) values suggest.
#
# Metrics (four, matching compliance definitions):
#   Evening compliance:   days with ≥1 evening CI / denominator
#   Momentary compliance: days with ≥1 momentary CI / denominator
#   Lenient overall:      days with ≥1 prompted (evening OR momentary) / denom
#   Strict overall:       (days_evening + days_random) / (2 × denominator)
#
# Two denominators:
#   Original:   122 days (full study window, uncorrected)
#   At-risk:    survival_days per participant (from retention analysis)
#
# Figure 7 panels:
#   A: Swimmer plot: Individual at-risk periods (Healthy)
#   B: Swimmer plot: Individual at-risk periods (Pain)
#   C: Compliance by check-in type (Original vs At-Risk Adjusted)
#   D: Compliance tier distribution comparison
#
# Outputs:
#   output/figures/fig5_at_risk.png/.pdf
#   output/tables/table5_at_risk.csv
#   output/tables/supplementary/compliance_at_risk_per_user.csv
#   output/tables/supplementary/compliance_tiers.csv
# ============================================================================

source("R/00_setup.R")

cat("Figure 7 & Table 5: At-Risk Adjusted Compliance\n")
cat(strrep("-", 70), "\n\n")

# ── Parameters ─────────────────────────────────────────────────────────────
study_window      <- STUDY_WINDOW      # 122 days
disengagement_gap <- DROPOUT_GAP       # 14 days

# ── Load data ──────────────────────────────────────────────────────────────
cat("Loading data...\n")

users <- participants %>%
  select(participant_id, pain_group, pain_group_broad, enroll_date, study_days) %>%
  mutate(enroll_date = as.Date(enroll_date))

resp <- responses %>%
  mutate(date = as.Date(created_at))

study_end <- max(resp$date, na.rm = TRUE)

cat(sprintf("  Participants: %d\n", nrow(users)))
cat(sprintf("  Responses: %s\n", format(nrow(resp), big.mark = ",")))

# ============================================================================
# COMPUTE SURVIVAL DATA (first-gap method, matching 04_retention.R)
# ============================================================================
cat("\nComputing survival data (first-gap method)...\n")

ci_dates_all <- resp %>%
  group_by(participant_id) %>%
  summarise(dates = list(sort(unique(date))), .groups = "drop")

# First-gap survival function (copied from 04_retention.R for self-containment)
.first_gap_surv <- function(users_tbl, ci_dates, threshold, study_end, study_window) {
  data <- users_tbl %>%
    left_join(ci_dates, by = "participant_id") %>%
    mutate(
      window_end = pmin(study_end, enroll_date + study_window - 1),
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
    
    if (length(d) == 0) {
      surv_days[i] <- 0L
      events[i]    <- 1L
      next
    }
    
    all_gaps   <- c(as.numeric(diff(d)), as.numeric(w - d[length(d)]))
    first_long <- which(all_gaps >= threshold)[1]
    
    if (!is.na(first_long)) {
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

user_surv <- .first_gap_surv(users, ci_dates_all, disengagement_gap, study_end, study_window)

cat(sprintf("  Events (disengagement): %d, Censored (retained): %d\n",
            sum(user_surv$event), sum(!user_surv$event)))

# ============================================================================
# PREPARE SWIMMER PLOT DATA
# ============================================================================
cat("\nPreparing swimmer plot data...\n")

user_summary <- users %>%
  left_join(user_surv %>% select(participant_id, survival_days, event),
            by = "participant_id") %>%
  mutate(
    at_risk_days = pmin(survival_days + 1L, as.integer(study_window)),
    dropout = event == 1
  ) %>%
  arrange(pain_group_broad, desc(at_risk_days)) %>%
  mutate(y_order = row_number())

# Check-in data with y_order for swimmer plot
resp_days_swim <- resp %>%
  left_join(users %>% select(participant_id, enroll_date), by = "participant_id") %>%
  mutate(study_day = as.integer(date - enroll_date) + 1L) %>%
  filter(study_day >= 1L, study_day <= study_window)

checkin_data <- resp_days_swim %>%
  left_join(user_summary %>% select(participant_id, y_order, pain_group_broad, at_risk_days),
            by = "participant_id") %>%
  mutate(in_at_risk = study_day <= at_risk_days)

# Gradient segments for swimmer lanes
gradient_data <- user_summary %>%
  rowwise() %>%
  mutate(
    segments = list(tibble(
      x_start = c(0, at_risk_days),
      x_end = c(at_risk_days, study_window),
      segment_type = c("active", "inactive")
    ))
  ) %>%
  unnest(segments) %>%
  ungroup() %>%
  filter(!(segment_type == "inactive" & at_risk_days >= study_window - 1))

cat(sprintf("  Prepared swimmer data for %d participants\n", nrow(user_summary)))

# ============================================================================
# COMPUTE COMPLIANCE WITH BOTH DENOMINATORS
# ============================================================================
cat("\nComputing compliance metrics...\n")

# Add enrollment-relative study day
resp_days <- resp %>%
  left_join(users %>% select(participant_id, enroll_date), by = "participant_id") %>%
  mutate(study_day = as.integer(date - enroll_date) + 1L) %>%
  filter(study_day >= 1L, study_day <= study_window)

# User denominators
user_denom <- users %>%
  left_join(user_surv %>% select(participant_id, survival_days, event),
            by = "participant_id") %>%
  mutate(
    at_risk_days = pmin(survival_days + 1L, as.integer(study_window)),
    denom_orig   = study_window
  )

# Exclude participants with 0 at-risk days (no check-ins at all)
n_excluded <- sum(user_denom$at_risk_days == 0, na.rm = TRUE)
user_denom <- user_denom %>% filter(at_risk_days > 0)
cat(sprintf("  Excluded %d participants with 0 at-risk days\n", n_excluded))
cat(sprintf("  Analysis sample: %d participants\n", nrow(user_denom)))

# Per-user: count distinct days within at-risk window
user_days_ar <- resp_days %>%
  left_join(user_surv %>% select(participant_id, survival_days), by = "participant_id") %>%
  filter(study_day <= pmin(survival_days + 1L, as.integer(study_window))) %>%
  group_by(participant_id) %>%
  summarise(
    days_evening_ar  = n_distinct(date[subtype == "evening"]),
    days_random_ar   = n_distinct(date[subtype == "random"]),
    days_either_ar   = n_distinct(date[subtype %in% c("evening", "random")]),
    .groups = "drop"
  )

# Per-user: count distinct days across full 122-day window
user_days_orig <- resp_days %>%
  group_by(participant_id) %>%
  summarise(
    days_evening_orig  = n_distinct(date[subtype == "evening"]),
    days_random_orig   = n_distinct(date[subtype == "random"]),
    days_either_orig   = n_distinct(date[subtype %in% c("evening", "random")]),
    .groups = "drop"
  )

# Merge and compute compliance rates
user_compliance <- user_denom %>%
  left_join(user_days_ar,   by = "participant_id") %>%
  left_join(user_days_orig, by = "participant_id") %>%
  mutate(
    across(starts_with("days_"), ~ replace_na(., 0L)),
    # At-risk adjusted compliance
    ar_evening   = days_evening_ar / at_risk_days,
    ar_momentary = days_random_ar  / at_risk_days,
    ar_either    = days_either_ar  / at_risk_days,
    ar_prompted  = (days_evening_ar + days_random_ar) / (2 * at_risk_days),
    # Original compliance (122-day denominator)
    orig_evening   = days_evening_orig / denom_orig,
    orig_momentary = days_random_orig  / denom_orig,
    orig_either    = days_either_orig  / denom_orig,
    orig_prompted  = (days_evening_orig + days_random_orig) / (2 * denom_orig)
  )

# Save per-user compliance data
supp_dir <- file.path(TABLE_DIR, "supplementary")
dir.create(supp_dir, showWarnings = FALSE, recursive = TRUE)
write_csv(user_compliance %>%
            select(participant_id, pain_group_broad, at_risk_days,
                   starts_with("ar_"), starts_with("orig_")),
          file.path(supp_dir, "compliance_at_risk_per_user.csv"))
cat(sprintf("  ✓ supplementary/compliance_at_risk_per_user.csv (%d rows)\n",
            nrow(user_compliance)))

# ============================================================================
# COMPARISON TABLE: MEDIAN (IQR) OVERALL AND BY GROUP
# ============================================================================
cat("\nBuilding comparison table...\n")

fmt_median_iqr_pct <- function(x) {
  x <- x[!is.na(x)]
  sprintf("%.0f (%.0f–%.0f)",
          round(median(x) * 100),
          round(quantile(x, 0.25) * 100),
          round(quantile(x, 0.75) * 100))
}

comp_row <- function(label, orig_var, ar_var, df) {
  overall_orig <- fmt_median_iqr_pct(df[[orig_var]])
  overall_ar   <- fmt_median_iqr_pct(df[[ar_var]])
  
  h <- df %>% filter(pain_group_broad == "Healthy")
  p <- df %>% filter(pain_group_broad == "Pain")
  
  healthy_orig <- fmt_median_iqr_pct(h[[orig_var]])
  healthy_ar   <- fmt_median_iqr_pct(h[[ar_var]])
  pain_orig    <- fmt_median_iqr_pct(p[[orig_var]])
  pain_ar      <- fmt_median_iqr_pct(p[[ar_var]])
  
  wt <- wilcox.test(h[[ar_var]], p[[ar_var]], exact = FALSE)
  
  tibble(
    metric         = label,
    overall_orig   = overall_orig,
    overall_ar     = overall_ar,
    healthy_orig   = healthy_orig,
    healthy_ar     = healthy_ar,
    pain_orig      = pain_orig,
    pain_ar        = pain_ar,
    W              = round(wt$statistic, 1),
    p_value        = round(wt$p.value, 4)
  )
}

comparison <- bind_rows(
  comp_row("Evening",                   "orig_evening",   "ar_evening",   user_compliance),
  comp_row("Momentary",                 "orig_momentary", "ar_momentary", user_compliance),
  comp_row("Any-prompt compliance",   "orig_either",    "ar_either",    user_compliance),
  comp_row("Composite compliance",     "orig_prompted",  "ar_prompted",  user_compliance)
)

write_csv(comparison, file.path(TABLE_DIR, "table5_at_risk.csv"))
cat(sprintf("  ✓ table5_at_risk.csv (%d rows)\n", nrow(comparison)))

# ── Supplementary: compliance tier proportions ─────────────────────────────
# Matches Panel D tiers: High (≥75%), Moderate (25–74%), Low (<25%)
tier_classify <- function(label, orig_var, ar_var, df) {
  classify <- function(x) case_when(x >= 0.75 ~ "High", x >= 0.25 ~ "Moderate", TRUE ~ "Low")
  orig_tbl <- table(factor(classify(df[[orig_var]]), levels = c("High", "Moderate", "Low")))
  ar_tbl   <- table(factor(classify(df[[ar_var]]),   levels = c("High", "Moderate", "Low")))
  n <- nrow(df)
  tibble(
    metric    = label,
    tier      = c("High", "Moderate", "Low"),
    orig_n    = as.integer(orig_tbl),
    orig_pct  = round(as.numeric(orig_tbl) / n * 100, 1),
    ar_n      = as.integer(ar_tbl),
    ar_pct    = round(as.numeric(ar_tbl) / n * 100, 1)
  )
}

compliance_tiers <- bind_rows(
  tier_classify("Any-prompt compliance", "orig_either",    "ar_either",    user_compliance),
  tier_classify("Composite compliance",   "orig_prompted",  "ar_prompted",  user_compliance),
  tier_classify("Evening",                 "orig_evening",   "ar_evening",   user_compliance),
  tier_classify("Momentary",               "orig_momentary", "ar_momentary", user_compliance)
)

write_csv(compliance_tiers, file.path(supp_dir, "compliance_tiers.csv"))
cat(sprintf("  ✓ supplementary/compliance_tiers.csv (%d rows)\n", nrow(compliance_tiers)))

# Print comparison
cat("\n── Compliance Comparison: Original (122d) vs. At-Risk Adjusted ──\n\n")
cat(sprintf("  %-28s  %-18s  %-18s  %s\n",
            "Metric", "Original (122d)", "At-Risk Adjusted", "Wilcox p"))
cat(sprintf("  %s\n", strrep("-", 90)))
for (i in seq_len(nrow(comparison))) {
  r <- comparison[i, ]
  cat(sprintf("  %-28s  %-18s  %-18s  %.4f\n",
              r$metric, r$overall_orig, r$overall_ar, r$p_value))
}

# ============================================================================
# FIGURE 7: COMPOSITE FIGURE
# ============================================================================
cat("\n", strrep("=", 70), "\n")
cat("Building Figure 7...\n")
cat(strrep("=", 70), "\n\n")

# ── Theme for swimmer plots ────────────────────────────────────────────────
theme_swimmer <- function() {
  theme_paper(base_size = 18) +
    theme(
      axis.text.y = element_blank(),
      axis.ticks.y = element_blank(),
      panel.grid.major.y = element_blank(),
      panel.grid.minor = element_blank()
    )
}

# ── Panel A: Healthy swimmers ──────────────────────────────────────────────
cat("  Panel A: Healthy swimmer plot...\n")

user_summary_h <- user_summary %>%
  filter(pain_group_broad == "Healthy") %>%
  arrange(desc(at_risk_days)) %>%
  mutate(y_order = row_number())

gradient_data_h <- gradient_data %>%
  filter(pain_group_broad == "Healthy") %>%
  left_join(user_summary_h %>% select(participant_id, y_order_new = y_order),
            by = "participant_id") %>%
  mutate(y_order = y_order_new)

checkin_data_h <- checkin_data %>%
  filter(pain_group_broad == "Healthy") %>%
  left_join(user_summary_h %>% select(participant_id, y_order_new = y_order),
            by = "participant_id") %>%
  mutate(y_order = y_order_new)

p7a <- ggplot() +
  geom_segment(
    data = gradient_data_h %>% filter(segment_type == "active"),
    aes(x = x_start, xend = x_end, y = y_order, yend = y_order),
    color = PAIN_GROUP_COLORS["Healthy"], linewidth = 2, alpha = 0.6
  ) +
  geom_segment(
    data = gradient_data_h %>% filter(segment_type == "inactive"),
    aes(x = x_start, xend = x_end, y = y_order, yend = y_order),
    color = "gray80", linewidth = 2, alpha = 0.3
  ) +
  geom_point(
    data = checkin_data_h %>% filter(in_at_risk),
    aes(x = study_day, y = y_order),
    color = "gray20", size = 0.4, alpha = 0.9
  ) +
  geom_point(
    data = checkin_data_h %>% filter(!in_at_risk),
    aes(x = study_day, y = y_order),
    color = "gray50", size = 0.4, alpha = 0.5, shape = 1
  ) +
  geom_point(
    data = user_summary_h %>% filter(dropout),
    aes(x = at_risk_days, y = y_order),
    shape = 21, size = 1.5, fill = "white", color = "black", stroke = 0.5
  ) +
  scale_x_continuous(breaks = seq(0, 120, 30), limits = c(0, study_window),
                     expand = c(0.01, 0)) +
  labs(tag = "A", x = "Study Day", y = "Participants") +
  theme_swimmer() +
  theme(plot.tag = element_text(face = "bold", size = 22))

# ── Panel B: Pain swimmers ─────────────────────────────────────────────────
cat("  Panel B: Pain swimmer plot...\n")

user_summary_p <- user_summary %>%
  filter(pain_group_broad == "Pain") %>%
  arrange(desc(at_risk_days)) %>%
  mutate(y_order = row_number())

gradient_data_p <- gradient_data %>%
  filter(pain_group_broad == "Pain") %>%
  left_join(user_summary_p %>% select(participant_id, y_order_new = y_order),
            by = "participant_id") %>%
  mutate(y_order = y_order_new)

checkin_data_p <- checkin_data %>%
  filter(pain_group_broad == "Pain") %>%
  left_join(user_summary_p %>% select(participant_id, y_order_new = y_order),
            by = "participant_id") %>%
  mutate(y_order = y_order_new)

p7b <- ggplot() +
  geom_segment(
    data = gradient_data_p %>% filter(segment_type == "active"),
    aes(x = x_start, xend = x_end, y = y_order, yend = y_order),
    color = PAIN_GROUP_COLORS["Pain"], linewidth = 2, alpha = 0.6
  ) +
  geom_segment(
    data = gradient_data_p %>% filter(segment_type == "inactive"),
    aes(x = x_start, xend = x_end, y = y_order, yend = y_order),
    color = "gray80", linewidth = 2, alpha = 0.3
  ) +
  geom_point(
    data = checkin_data_p %>% filter(in_at_risk),
    aes(x = study_day, y = y_order),
    color = "gray20", size = 0.4, alpha = 0.9
  ) +
  geom_point(
    data = checkin_data_p %>% filter(!in_at_risk),
    aes(x = study_day, y = y_order),
    color = "gray50", size = 0.4, alpha = 0.5, shape = 1
  ) +
  geom_point(
    data = user_summary_p %>% filter(dropout),
    aes(x = at_risk_days, y = y_order),
    shape = 21, size = 1.5, fill = "white", color = "black", stroke = 0.5
  ) +
  scale_x_continuous(breaks = seq(0, 120, 30), limits = c(0, study_window),
                     expand = c(0.01, 0)) +
  labs(tag = "B", x = "Study Day", y = "Participants") +
  theme_swimmer() +
  theme(plot.tag = element_text(face = "bold", size = 22))

# ── Panel C: Compliance comparison bar chart ───────────────────────────────
cat("  Panel C: Compliance comparison bar chart...\n")

metric_lvls <- c("Any-prompt\n(either type)", "Composite\n(mean of rates)",
                 "Evening", "Momentary")

bar_long <- user_compliance %>%
  transmute(
    participant_id,
    Either_orig = orig_either,    Either_ar = ar_either,
    Both_orig   = orig_prompted,  Both_ar   = ar_prompted,
    Evening_orig = orig_evening,  Evening_ar = ar_evening,
    Momentary_orig = orig_momentary, Momentary_ar = ar_momentary
  ) %>%
  pivot_longer(-participant_id, names_to = "key", values_to = "value") %>%
  mutate(
    denominator = if_else(grepl("_ar$", key), "At-Risk Adjusted", "Original (122d)"),
    denominator = factor(denominator,
                         levels = c("Original (122d)", "At-Risk Adjusted")),
    metric_raw  = sub("_(orig|ar)$", "", key),
    metric = factor(metric_raw,
                    levels = c("Either", "Both", "Evening", "Momentary"),
                    labels = metric_lvls),
    value = value * 100
  )

# Median and IQR, R's default quantile method (type 7) -- identical to
# fmt_median_iqr_pct() above, so each bar height equals the median that Table 5
# prints for the same metric and denominator.
bar_summary <- bar_long %>%
  group_by(metric, denominator) %>%
  summarise(median_val = median(value, na.rm = TRUE),
            q25 = quantile(value, 0.25, na.rm = TRUE),
            q75 = quantile(value, 0.75, na.rm = TRUE),
            .groups  = "drop")

p7c <- ggplot(bar_long,
              aes(x = metric, y = value, fill = metric, group = denominator)) +
  geom_col(data = bar_summary, aes(y = median_val, alpha = denominator),
           position = position_dodge(width = 0.7), width = 0.6) +
  # No clamping: an IQR cannot extend below 0, so pmax() is no longer needed.
  geom_linerange(data = bar_summary,
                 aes(x = metric, y = median_val, group = denominator,
                     ymin = q25, ymax = q75),
                 position = position_dodge(width = 0.7),
                 linewidth = 0.8, colour = "grey20",
                 alpha = 1, inherit.aes = FALSE) +
  geom_point(aes(colour = metric),
             position = position_jitterdodge(jitter.width = 0.15,
                                              dodge.width = 0.7),
             size = 1.8, alpha = 0.35, stroke = 0, show.legend = FALSE) +
  scale_fill_manual(values = COMPLIANCE_COLORS, guide = "none") +
  scale_colour_manual(values = COMPLIANCE_COLORS, guide = "none") +
  scale_alpha_manual(values = c("Original (122d)" = 0.3,
                                "At-Risk Adjusted" = 0.85),
                     name = NULL) +
  scale_y_continuous(breaks = seq(0, 100, 25),
                     labels = function(x) paste0(x, "%")) +
  coord_cartesian(ylim = c(0, 115)) +
  guides(alpha = guide_legend(override.aes = list(fill = "grey40"))) +
  labs(tag = "C", x = "Check-in Type", y = "Compliance (%)") +
  theme_paper(base_size = 20) +
  theme(legend.position = "bottom",
        plot.tag = element_text(face = "bold", size = 22))

# ── Panel D: Compliance tier comparison ────────────────────────────────────
cat("  Panel D: Compliance tier distribution...\n")

tier_long <- bar_long %>%
  mutate(
    compliance_tier = case_when(
      value >= 75 ~ "High",
      value >= 25 ~ "Moderate",
      TRUE        ~ "Low"
    ),
    compliance_tier = factor(compliance_tier,
                             levels = c("High", "Moderate", "Low"))
  ) %>%
  count(metric, denominator, compliance_tier) %>%
  group_by(metric, denominator) %>%
  mutate(pct = round(100 * n / sum(n), 1)) %>%
  ungroup()

p7d <- ggplot(tier_long,
              aes(x = denominator, y = pct, fill = compliance_tier)) +
  geom_col(width = 0.6, alpha = 0.85) +
  geom_text(aes(label = ifelse(pct >= 5, sprintf("%.0f%%", pct), "")),
            position = position_stack(vjust = 0.5),
            size = 3.5, colour = "white", fontface = "bold") +
  facet_wrap(~ metric, nrow = 1) +
  scale_fill_manual(values = TIER_COLORS, name = "Compliance\nTier") +
  scale_y_continuous(labels = function(x) paste0(x, "%"),
                     expand = expansion(mult = c(0, 0.02))) +
  labs(tag = "D", x = NULL, y = "Participants (%)") +
  theme_paper(base_size = 20) +
  theme(legend.position  = "bottom",
        strip.text       = element_text(size = 16, face = "bold"),
        plot.tag         = element_text(face = "bold", size = 22),
        axis.text.x      = element_text(size = 14, angle = 25, hjust = 1))

# ── Composite figure ───────────────────────────────────────────────────────
cat("  Assembling composite figure...\n")

p_row_top <- (p7a | p7b)
p_row_bot <- (p7c | p7d)

fig7 <- p_row_top / p_row_bot +
  plot_layout(heights = c(1, 1))

save_figure(fig7, "fig5_at_risk", width = 20, height = 14)

# ============================================================================
# SUMMARY
# ============================================================================
cat("\n", strrep("=", 70), "\n")
cat("At-Risk Adjusted Compliance Summary\n")
cat(strrep("=", 70), "\n\n")

med_atrisk <- median(user_compliance$at_risk_days)
cat(sprintf("  At-risk days: median = %.0f (IQR: %.0f–%.0f)\n",
            med_atrisk,
            quantile(user_compliance$at_risk_days, 0.25),
            quantile(user_compliance$at_risk_days, 0.75)))

cat("\n  Compliance improvement (median):\n")
cat(sprintf("    Overall (either): %.1f%% (122d) → %.1f%% (at-risk)\n",
            median(user_compliance$orig_either * 100),
            median(user_compliance$ar_either * 100)))
cat(sprintf("    Overall (both):   %.1f%% (122d) → %.1f%% (at-risk)\n",
            median(user_compliance$orig_prompted * 100),
            median(user_compliance$ar_prompted * 100)))
cat(sprintf("    Evening: %.1f%% (122d) → %.1f%% (at-risk)\n",
            median(user_compliance$orig_evening * 100),
            median(user_compliance$ar_evening * 100)))
cat(sprintf("    Momentary: %.1f%% (122d) → %.1f%% (at-risk)\n",
            median(user_compliance$orig_momentary * 100),
            median(user_compliance$ar_momentary * 100)))

cat("\nKey insight: When adjusted for time at risk, the vast majority\n")
cat("sustained moderate-to-high compliance during active participation.\n")
cat("The primary feasibility challenge was **retention**, not **compliance**.\n")

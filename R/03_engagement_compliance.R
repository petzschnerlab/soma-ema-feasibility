#!/usr/bin/env Rscript
# ============================================================================
# 03_engagement_compliance.R — Engagement & Compliance Analysis
# ============================================================================
# Computes engagement and compliance metrics from raw EMA data and generates:
#   - Per-user metrics table (engagement_user.csv)
#   - Table 3: Engagement & Compliance summary (table3_engagement.csv)
#   - Figure 3: Engagement Overview (4-panel)
#   - Figure 4: Compliance (2-panel)
#
# NOTE:
#   Group-level engagement visualization is generated in R/08_group_aggregate.R
#   as the canonical Figure 9.
#
# Inputs (from 00_setup.R):
#   participants  — p1_participants.csv
#   responses     — p1_responses.csv
#
# Outputs:
#   output/tables/supplementary/engagement_user.csv — per-user metrics (214 rows)
#   output/tables/table3_engagement.csv    — Table 3: engagement & compliance summary
#   output/figures/fig2_engagement.png/.pdf
#   output/figures/fig3_compliance.png/.pdf
# ============================================================================

source("R/00_setup.R")

cat("Engagement & Compliance Analysis\n")
cat(strrep("=", 55), "\n\n")

# ============================================================================
# PHASE 1: Compute Per-User Metrics
# ============================================================================
cat("PHASE 1: Computing per-user metrics...\n")

# Prepare responses with date column
resp <- responses %>%
  mutate(date = as.Date(created_at))

# Get pain group info from participants
pg <- participants %>% select(participant_id, pain_group, pain_group_broad, study_days)

# ── Per-user EMA metrics (analog to p1_05_data_yield.R) ────────────────────
engagement <- resp %>%
  group_by(participant_id) %>%
  summarise(
    n_checkins    = n(),
    n_days_active = n_distinct(study_day),
    first_day     = min(study_day, na.rm = TRUE),
    last_day      = max(study_day, na.rm = TRUE),
    span_days     = last_day - first_day + 1L,
    n_evening     = sum(subtype == "evening", na.rm = TRUE),
    n_momentary   = sum(subtype == "random",  na.rm = TRUE),
    n_voluntary   = sum(subtype == "quick",   na.rm = TRUE),
    # Distinct days with ≥1 response per subtype
    days_evening        = n_distinct(study_day[subtype == "evening"]),
    days_momentary      = n_distinct(study_day[subtype == "random"]),
    days_voluntary      = n_distinct(study_day[subtype == "quick"]),
    days_either_prompted = n_distinct(study_day[subtype %in% c("evening", "random")]),
    pct_evening   = round(100 * n_evening   / n_checkins, 1),
    pct_momentary = round(100 * n_momentary / n_checkins, 1),
    pct_voluntary = round(100 * n_voluntary / n_checkins, 1),
    .groups = "drop"
  ) %>%
  left_join(pg, by = "participant_id")

# Median inter-check-in interval (hours) per user
ici <- resp %>%
  arrange(participant_id, created_at) %>%
  group_by(participant_id) %>%
  mutate(ici_hours = as.numeric(difftime(created_at, lag(created_at), units = "hours"))) %>%
  summarise(median_ici_hours = round(median(ici_hours, na.rm = TRUE), 1), .groups = "drop")

# Join additional metrics
engagement <- engagement %>%
  left_join(ici, by = "participant_id") %>%
  mutate(
    # Derived metrics
    temporal_coverage = n_days_active / study_days,
    ci_per_day        = round(n_checkins / n_days_active, 2),
    
    # Compliance (proportion of study days)
    evening_compliance   = days_evening         / study_days,
    momentary_compliance = days_momentary       / study_days,
    # ── Two overall compliance metrics (R2-01) ───────────────────────────
    # NOTE: these are DIFFERENT quantities and must not be used
    # interchangeably. Neither is the proportion of days on which BOTH
    # assessments were completed (that conjunction is 7.0% at this
    # denominator; see revision/REVISION_PLAN.md).
    #
    #   any-prompt = D_either / 122
    #       numerator   = distinct days with >=1 evening OR momentary response
    #       denominator = study days
    #
    #   composite  = (D_evening + D_momentary) / (2 * 122)
    #       the unweighted MEAN of the two single-protocol rates, so each
    #       protocol contributes equally. A mean of two proportions, not a
    #       day-level proportion -- which is why it can exceed either of them.
    anyprompt_compliance = days_either_prompted / study_days,
    composite_compliance = (days_evening + days_momentary) / (2 * study_days),
    
    # Engagement tier
    engagement_tier = case_when(
      temporal_coverage >= 0.75 ~ "High",
      temporal_coverage >= 0.25 ~ "Moderate",
      TRUE                      ~ "Low"
    ),
    engagement_tier = factor(engagement_tier, levels = c("High", "Moderate", "Low"))
  )

cat(sprintf("  ✓ Computed metrics for %d participants\n", nrow(engagement)))

# Quick stats
n_active <- sum(engagement$n_checkins > 0)
cat(sprintf("  Active participants (≥1 check-in): %d\n", n_active))
cat(sprintf("  Median check-ins: %.0f (IQR: %.0f–%.0f)\n",
            median(engagement$n_checkins),
            quantile(engagement$n_checkins, 0.25),
            quantile(engagement$n_checkins, 0.75)))

# ── Validation: Check-in counts by type ────────────────────────────────────
cat("\n  Check-in counts by type (from raw responses):\n")
ci_counts <- resp %>% count(subtype) %>% mutate(pct = round(100 * n / sum(n), 1))
for (i in seq_len(nrow(ci_counts))) {
  cat(sprintf("    %s: %s (%.1f%%)\n", ci_counts$subtype[i],
              format(ci_counts$n[i], big.mark = ","), ci_counts$pct[i]))
}
cat(sprintf("    Total: %s\n", format(sum(ci_counts$n), big.mark = ",")))

# Verify per-user sums match total
user_sums <- sum(engagement$n_evening) + sum(engagement$n_momentary) + sum(engagement$n_voluntary)
stopifnot(user_sums == nrow(resp))
cat(sprintf("  ✓ Per-user sums match total (%s)\n", format(user_sums, big.mark = ",")))

# Pooled vs median per-user percentages (these differ by design)
cat("\n  Pooled %% vs median per-user %%:\n")
cat(sprintf("    Evening:   pooled=%.1f%%, median per-user=%.1f%%\n",
            100 * sum(engagement$n_evening) / nrow(resp),
            median(engagement$pct_evening, na.rm = TRUE)))
cat(sprintf("    Momentary: pooled=%.1f%%, median per-user=%.1f%%\n",
            100 * sum(engagement$n_momentary) / nrow(resp),
            median(engagement$pct_momentary, na.rm = TRUE)))
cat(sprintf("    Voluntary: pooled=%.1f%%, median per-user=%.1f%%\n",
            100 * sum(engagement$n_voluntary) / nrow(resp),
            median(engagement$pct_voluntary, na.rm = TRUE)))

# ============================================================================
# PHASE 2: Save Tables
# ============================================================================
cat("\nPHASE 2: Saving tables...\n")

# ── Per-user metrics table ─────────────────────────────────────────────────
engagement_user <- engagement %>%
  select(
    participant_id, pain_group, pain_group_broad,
    n_checkins, n_evening, n_momentary, n_voluntary,
    n_days_active, days_evening, days_momentary, days_voluntary,
    temporal_coverage, ci_per_day, span_days, median_ici_hours,
    evening_compliance, momentary_compliance, anyprompt_compliance, composite_compliance,
    pct_evening, pct_momentary, pct_voluntary,
    engagement_tier
  )

# Save to supplementary folder
SUPP_DIR <- file.path(TABLE_DIR, "supplementary")
if (!dir.exists(SUPP_DIR)) dir.create(SUPP_DIR, recursive = TRUE)
write_csv(engagement_user, file.path(SUPP_DIR, "engagement_user.csv"))
cat(sprintf("  ✓ supplementary/engagement_user.csv (%d rows × %d cols)\n",
            nrow(engagement_user), ncol(engagement_user)))

# ── Table 3: Engagement & Compliance Summary ───────────────────────────────
active <- engagement %>% filter(n_checkins > 0)
N <- nrow(active)

# Helper: format mean (SD)
fmt_mean_sd <- function(x, digits = 1) {
  sprintf("%.*f (%.*f)", digits, mean(x, na.rm = TRUE), digits, sd(x, na.rm = TRUE))
}

# Helper: count compliance tiers
count_comp_tiers <- function(comp_values, prefix) {
  tiers <- case_when(
    comp_values >= 0.75 ~ "High",
    comp_values >= 0.25 ~ "Moderate",
    TRUE                ~ "Low"
  )
  tibble(
    characteristic = c(
      sprintf("%s: High (≥75%%), n (%%)", prefix),
      sprintf("%s: Moderate (25–74%%), n (%%)", prefix),
      sprintf("%s: Low (<25%%), n (%%)", prefix)
    ),
    value = c(
      fmt_n_pct(sum(tiers == "High"), N),
      fmt_n_pct(sum(tiers == "Moderate"), N),
      fmt_n_pct(sum(tiers == "Low"), N)
    )
  )
}

# ── Engagement section ─────────────────────────────────────────────────────
engagement_rows <- tibble(
  characteristic = c(
    "Engagement",
    "Check-ins per user (median, IQR)",
    "Check-ins per user (mean, SD)",
    "Active days per user (median, IQR) (max=122 days)",
    "Check-ins per active day (median, IQR)",
    "Temporal coverage (median, IQR)",
    "Median inter-CI interval, hours (median, IQR)",
    "% Evening (median)",
    "% Momentary (median)",
    "% Voluntary (median)",
    "Study span, days (median, IQR)",
    "Engagement tier: High (≥75%), n (%)",
    "Engagement tier: Moderate (25–74%), n (%)",
    "Engagement tier: Low (<25%), n (%)"
  ),
  value = c(
    "",
    fmt_median_iqr(active$n_checkins),
    fmt_mean_sd(active$n_checkins),
    fmt_median_iqr(active$n_days_active),
    fmt_median_iqr(active$ci_per_day),
    fmt_median_iqr(active$temporal_coverage),
    fmt_median_iqr(active$median_ici_hours),
    sprintf("%.1f", median(active$pct_evening, na.rm = TRUE)),
    sprintf("%.1f", median(active$pct_momentary, na.rm = TRUE)),
    sprintf("%.1f", median(active$pct_voluntary, na.rm = TRUE)),
    fmt_median_iqr(active$span_days),
    fmt_n_pct(sum(active$engagement_tier == "High"), N),
    fmt_n_pct(sum(active$engagement_tier == "Moderate"), N),
    fmt_n_pct(sum(active$engagement_tier == "Low"), N)
  )
)

# ── Compliance section ─────────────────────────────────────────────────────
compliance_rows <- tibble(
  characteristic = c(
    "Compliance",
    "Evening compliance, % (median, IQR)",
    "Momentary compliance, % (median, IQR)",
    "Composite compliance, % (median, IQR)",
    "Any-prompt compliance, % (median, IQR)"
  ),
  value = c(
    "",
    fmt_median_iqr(active$evening_compliance * 100),
    fmt_median_iqr(active$momentary_compliance * 100),
    fmt_median_iqr(active$composite_compliance * 100),
    fmt_median_iqr(active$anyprompt_compliance * 100)
  )
)

# Compliance tiers for each type
comp_tier_anyprompt <- count_comp_tiers(active$anyprompt_compliance, "Compliance tier – any-prompt")
comp_tier_composite   <- count_comp_tiers(active$composite_compliance, "Compliance tier – composite")
comp_tier_eve    <- count_comp_tiers(active$evening_compliance, "Compliance tier – Evening")
comp_tier_mom    <- count_comp_tiers(active$momentary_compliance, "Compliance tier – Momentary")

# Combine all rows
table3_engagement <- bind_rows(
  engagement_rows,
  compliance_rows,
  comp_tier_anyprompt,
  comp_tier_composite,
  comp_tier_eve,
  comp_tier_mom
)

write_csv(table3_engagement, file.path(TABLE_DIR, "table3_engagement.csv"))
cat(sprintf("  ✓ table3_engagement.csv (%d rows)\n", nrow(table3_engagement)))

# ============================================================================
# PHASE 3: Generate Figures
# ============================================================================
cat("\nPHASE 3: Generating figures...\n")

# ── Panel theme ────────────────────────────────────────────────────────────
panel_theme <- theme_paper(base_size = 16) +
  theme(
    plot.title = element_blank(),
    plot.tag = element_text(size = 22, face = "bold"),
    axis.title = element_text(size = 17),
    axis.text = element_text(size = 14)
  )

# ── Prepare long-format data for plots ─────────────────────────────────────
active_eng <- engagement %>% filter(n_checkins > 0)

# Days by type (long format)
days_long <- active_eng %>%
  select(participant_id, pain_group_broad,
         Total = n_days_active, Evening = days_evening,
         Momentary = days_momentary, Voluntary = days_voluntary) %>%
  pivot_longer(c(Total, Evening, Momentary, Voluntary),
               names_to = "type", values_to = "days") %>%
  mutate(type = factor(type, levels = c("Total", "Evening", "Momentary", "Voluntary")))

# Median and IQR, using R's default quantile method (type 7) -- the same one
# fmt_median_iqr() uses for Table 3 and R/06 uses for Table 5, so a bar height
# here equals the median printed in those tables.
days_summary <- days_long %>%
  group_by(type) %>%
  summarise(median_val = median(days),
            q25 = quantile(days, 0.25), q75 = quantile(days, 0.75),
            .groups = "drop")

# Check-ins by type (long format)
ci_long <- active_eng %>%
  select(participant_id, pain_group_broad,
         Total = n_checkins, Evening = n_evening,
         Momentary = n_momentary, Voluntary = n_voluntary) %>%
  pivot_longer(c(Total, Evening, Momentary, Voluntary),
               names_to = "type", values_to = "count") %>%
  mutate(type = factor(type, levels = c("Total", "Evening", "Momentary", "Voluntary")))

ci_summary <- ci_long %>%
  group_by(type) %>%
  summarise(median_val = median(count),
            q25 = quantile(count, 0.25), q75 = quantile(count, 0.75),
            .groups = "drop")

# Compliance (long format)
# Note: avoid \n in column names before pivot_longer (tidyr 1.3+ rejects non-unique spec names)
comp_long <- active_eng %>%
  select(participant_id, pain_group_broad,
         `Any-prompt (either type)` = anyprompt_compliance,
         `Composite (mean of types)`   = composite_compliance,
         Evening                    = evening_compliance,
         Momentary                  = momentary_compliance) %>%
  mutate(across(-c(participant_id, pain_group_broad), ~ .x * 100)) %>%
  pivot_longer(-c(participant_id, pain_group_broad),
               names_to = "type", values_to = "compliance_pct") %>%
  mutate(
    type = case_when(
      type == "Any-prompt (either type)" ~ "Any-prompt\n(either type)",
      type == "Composite (mean of types)"   ~ "Composite\n(mean of rates)",
      TRUE ~ type
    ),
    type = factor(type, levels = c("Any-prompt\n(either type)", "Composite\n(mean of rates)",
                                   "Evening", "Momentary"))
  )

comp_summary <- comp_long %>%
  group_by(type) %>%
  summarise(median_val = median(compliance_pct),
            q25 = quantile(compliance_pct, 0.25), q75 = quantile(compliance_pct, 0.75),
            .groups = "drop")

# Tier data
tier_overall <- engagement %>%
  count(engagement_tier) %>%
  mutate(pct = round(100 * n / sum(n), 1),
         label = sprintf("%d\n(%.0f%%)", n, pct))

# ════════════════════════════════════════════════════════════════════════════
# FIGURE 3: Engagement Overview (4-panel)
# ════════════════════════════════════════════════════════════════════════════
cat("  Figure 3: Engagement Overview...\n")

# Panel A: Active days by type
p_days <- ggplot(days_long, aes(x = type, y = days)) +
  geom_hline(yintercept = STUDY_WINDOW, linetype = "dashed",
             colour = ACCENT_COLOR, linewidth = 0.6) +
  # hjust = 0 anchors the label at the "Total" tick and runs it rightwards.
  # Centred (hjust = 0.5) on the leftmost category it overflowed the panel and
  # the leading "4" was clipped.
  annotate("text", x = "Total", y = STUDY_WINDOW + 5,
           label = sprintf("4 months (~%d days)", STUDY_WINDOW),
           hjust = 0, size = 5, colour = ACCENT_COLOR) +
  geom_col(data = days_summary, aes(x = type, y = median_val, fill = type),
           width = 0.55, alpha = 0.65) +
  geom_linerange(data = days_summary,
                 aes(x = type, ymin = q25, ymax = q75),
                 inherit.aes = FALSE, linewidth = 0.8, colour = "grey20") +
  geom_jitter(aes(colour = type), width = 0.22, size = 2.2, alpha = 0.55, stroke = 0) +
  scale_fill_manual(values = CHECKIN_TYPE_COLORS, guide = "none") +
  scale_colour_manual(values = CHECKIN_TYPE_COLORS, guide = "none") +
  labs(x = "Check-in Type", y = "Time (in days)") +
  panel_theme

# Panel B: Check-ins by type
p_bytype <- ggplot(ci_long, aes(x = type, y = count)) +
  geom_hline(yintercept = STUDY_WINDOW, linetype = "dashed",
             colour = ACCENT_COLOR, linewidth = 0.6) +
  annotate("text", x = "Momentary", y = STUDY_WINDOW + 14,
           label = sprintf("%d days (1/day ceiling)", STUDY_WINDOW),
           hjust = 0.5, size = 4.5, colour = ACCENT_COLOR) +
  geom_col(data = ci_summary, aes(x = type, y = median_val, fill = type),
           width = 0.55, alpha = 0.65) +
  geom_linerange(data = ci_summary,
                 aes(x = type, ymin = q25, ymax = q75),
                 inherit.aes = FALSE, linewidth = 0.8, colour = "grey20") +
  geom_jitter(aes(colour = type), width = 0.22, size = 2.2, alpha = 0.55, stroke = 0) +
  scale_fill_manual(values = CHECKIN_TYPE_COLORS, guide = "none") +
  scale_colour_manual(values = CHECKIN_TYPE_COLORS, guide = "none") +
  labs(x = "Check-in Type", y = "Number of check-ins per participant") +
  panel_theme

# Panel C: Temporal coverage raincloud
p_rain_all <- ggplot(active_eng, aes(x = "All", y = temporal_coverage * 100)) +
  stat_halfeye(adjust = 0.8, width = 0.5, .width = 0,
               point_colour = NA, side = "right",
               alpha = 0.6, fill = NEUTRAL_BAR_COLOR, colour = NEUTRAL_BAR_COLOR) +
  geom_boxplot(width = 0.12, outlier.shape = NA, fill = "white",
               colour = "grey30", alpha = 0.7) +
  geom_jitter(width = 0.08, height = 0, alpha = 0.4, size = 1.2,
              shape = 16, colour = NEUTRAL_BAR_COLOR) +
  coord_flip() +
  labs(y = "Temporal Coverage (%)", x = NULL) +
  panel_theme

# Panel D: Engagement tier
p_tier_all <- ggplot(tier_overall, aes(x = engagement_tier, y = n, fill = engagement_tier)) +
  geom_col(width = 0.6, alpha = 0.85) +
  geom_text(aes(label = label), vjust = -0.4, size = 4.5, lineheight = 0.85) +
  scale_fill_manual(values = TIER_COLORS, guide = "none") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
  labs(x = "Engagement Tier", y = "Number of participants") +
  panel_theme

# Combine panels
f3A <- p_days     + labs(tag = "A")
f3B <- p_bytype   + labs(tag = "B")
f3C <- p_rain_all + labs(tag = "C")
f3D <- p_tier_all + labs(tag = "D")

fig3 <- (f3A | f3B) / (f3C | f3D)

save_figure(fig3, "fig2_engagement", width = 14, height = 12)

# ════════════════════════════════════════════════════════════════════════════
# FIGURE 4: Compliance (2-panel)
# ════════════════════════════════════════════════════════════════════════════
cat("  Figure 4: Compliance...\n")

# Panel A: Compliance by type
p_compliance <- ggplot(comp_long, aes(x = type, y = compliance_pct)) +
  geom_hline(yintercept = 100, linetype = "dashed",
             colour = ACCENT_COLOR, linewidth = 0.6) +
  annotate("text", x = "Composite\n(mean of rates)", y = 103,
           label = "100% (every scheduled day)", hjust = 0.5, size = 4.5, colour = ACCENT_COLOR) +
  geom_col(data = comp_summary, aes(x = type, y = median_val, fill = type),
           width = 0.55, alpha = 0.65) +
  geom_linerange(data = comp_summary,
                 aes(x = type, ymin = q25, ymax = q75),
                 inherit.aes = FALSE, linewidth = 0.8, colour = "grey20") +
  geom_jitter(aes(colour = type), width = 0.22, size = 2.2, alpha = 0.55, stroke = 0) +
  # Medians and IQRs cannot fall below 0, so nothing is clipped here any more;
  # the limit is only headroom for the jittered points at 100%.
  scale_y_continuous(breaks = seq(0, 100, 25), labels = function(x) paste0(x, "%")) +
  coord_cartesian(ylim = c(0, 115)) +
  scale_fill_manual(values = COMPLIANCE_COLORS, guide = "none") +
  scale_colour_manual(values = COMPLIANCE_COLORS, guide = "none") +
  labs(x = "Check-in Type", y = "Compliance (%)") +
  panel_theme

# Panel B: Compliance tier (stacked bar)
comp_tier_long <- comp_long %>%
  mutate(
    compliance_tier = case_when(
      compliance_pct >= 75 ~ "High",
      compliance_pct >= 25 ~ "Moderate",
      TRUE                 ~ "Low"
    ),
    compliance_tier = factor(compliance_tier, levels = c("High", "Moderate", "Low"))
  ) %>%
  count(type, compliance_tier) %>%
  group_by(type) %>%
  mutate(pct = round(100 * n / sum(n), 1)) %>%
  ungroup()

p_compliance_tier <- ggplot(comp_tier_long, aes(x = type, y = pct, fill = compliance_tier)) +
  geom_col(width = 0.6, alpha = 0.85) +
  geom_text(aes(label = sprintf("%.0f%%", pct)),
            position = position_stack(vjust = 0.5),
            size = 4, colour = "white", fontface = "bold") +
  scale_fill_manual(values = TIER_COLORS, name = "Compliance\nTier") +
  scale_y_continuous(labels = function(x) paste0(x, "%"),
                     expand = expansion(mult = c(0, 0.02))) +
  labs(x = "Check-in Type", y = "Participants (%)") +
  panel_theme +
  theme(axis.text.x = element_text(size = 11, lineheight = 0.85, angle = 35, hjust = 1),
        legend.position = "right")

# Combine panels
f4A <- p_compliance      + labs(tag = "A") +
  theme(axis.text.x = element_text(size = 13, lineheight = 0.85))
f4B <- p_compliance_tier + labs(tag = "B") +
  theme(axis.text.x = element_text(size = 13, lineheight = 0.85, angle = 45, hjust = 1),
        legend.title = element_text(size = 11), legend.text = element_text(size = 10))

fig4 <- f4A | f4B

save_figure(fig4, "fig3_compliance", width = 14, height = 7)

# ════════════════════════════════════════════════════════════════════════════
# FIGURE 9 (handled in R/08_group_aggregate.R)
# ════════════════════════════════════════════════════════════════════════════
if (FALSE) {
cat("  Figure 9: Engagement by group (supplement)...\n")

# By-group summaries
days_grp_summary <- days_long %>%
  group_by(pain_group_broad, type) %>%
  summarise(mean_val = mean(days), sd_val = sd(days), .groups = "drop")

ci_grp_summary <- ci_long %>%
  group_by(pain_group_broad, type) %>%
  summarise(mean_val = mean(count), sd_val = sd(count), .groups = "drop")

comp_grp_summary <- comp_long %>%
  group_by(pain_group_broad, type) %>%
  summarise(mean_val = mean(compliance_pct), sd_val = sd(compliance_pct), .groups = "drop")

tier_grp <- engagement %>%
  group_by(pain_group_broad, engagement_tier) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(pain_group_broad) %>%
  mutate(pct = round(100 * n / sum(n), 1),
         label = sprintf("%d\n(%.0f%%)", n, pct)) %>%
  ungroup()

comp_tier_grp <- comp_long %>%
  mutate(
    compliance_tier = case_when(
      compliance_pct >= 75 ~ "High",
      compliance_pct >= 25 ~ "Moderate",
      TRUE                 ~ "Low"
    ),
    compliance_tier = factor(compliance_tier, levels = c("High", "Moderate", "Low"))
  ) %>%
  count(pain_group_broad, type, compliance_tier) %>%
  group_by(pain_group_broad, type) %>%
  mutate(pct = round(100 * n / sum(n), 1)) %>%
  ungroup()

# Panel A: Days by type & group
p_days_grp <- ggplot(days_long, aes(x = type, y = days)) +
  geom_hline(yintercept = STUDY_WINDOW, linetype = "dashed", colour = ACCENT_COLOR, linewidth = 0.5) +
  geom_col(data = days_grp_summary, aes(x = type, y = mean_val, fill = type),
           width = 0.55, alpha = 0.65) +
  geom_linerange(data = days_grp_summary,
                 aes(x = type, ymin = mean_val - sd_val, ymax = mean_val + sd_val),
                 inherit.aes = FALSE, linewidth = 0.7, colour = "grey20") +
  geom_jitter(aes(colour = type), width = 0.2, size = 1.6, alpha = 0.5, stroke = 0) +
  facet_wrap(~ pain_group_broad) +
  scale_fill_manual(values = CHECKIN_TYPE_COLORS, guide = "none") +
  scale_colour_manual(values = CHECKIN_TYPE_COLORS, guide = "none") +
  labs(x = "Check-in Type", y = "Time (in days)") +
  theme_paper(base_size = 14) +
  theme(axis.text.x = element_text(angle = 35, hjust = 1),
        strip.text = element_text(size = 14, face = "bold"))

# Panel B: Check-ins by type & group
p_bytype_grp <- ggplot(ci_long, aes(x = type, y = count)) +
  geom_col(data = ci_grp_summary, aes(x = type, y = mean_val, fill = type),
           width = 0.55, alpha = 0.65) +
  geom_linerange(data = ci_grp_summary,
                 aes(x = type, ymin = mean_val - sd_val, ymax = mean_val + sd_val),
                 inherit.aes = FALSE, linewidth = 0.7, colour = "grey20") +
  geom_jitter(aes(colour = type), width = 0.2, size = 1.6, alpha = 0.5, stroke = 0) +
  facet_wrap(~ pain_group_broad) +
  scale_fill_manual(values = CHECKIN_TYPE_COLORS, guide = "none") +
  scale_colour_manual(values = CHECKIN_TYPE_COLORS, guide = "none") +
  labs(x = "Check-in Type", y = "Number of check-ins per participant") +
  theme_paper(base_size = 14) +
  theme(axis.text.x = element_text(angle = 35, hjust = 1),
        strip.text = element_text(size = 14, face = "bold"))

# Panel C: Temporal coverage raincloud by group
p_rain_grp <- ggplot(active_eng, aes(x = pain_group_broad, y = temporal_coverage * 100,
                                      fill = pain_group_broad, colour = pain_group_broad)) +
  stat_halfeye(adjust = 0.8, width = 0.5, .width = 0,
               point_colour = NA, side = "right", alpha = 0.6) +
  geom_boxplot(width = 0.12, outlier.shape = NA, fill = "white",
               colour = "grey30", alpha = 0.7) +
  geom_jitter(width = 0.08, height = 0, alpha = 0.4, size = 1.2, shape = 16) +
  scale_fill_manual(values = PAIN_GROUP_COLORS, guide = "none") +
  scale_colour_manual(values = PAIN_GROUP_COLORS, guide = "none") +
  coord_flip() +
  labs(y = "Temporal Coverage (%)", x = NULL) +
  theme_paper()

# Panel D: Engagement tier by group
p_tier_grp <- ggplot(tier_grp, aes(x = engagement_tier, y = n, fill = engagement_tier)) +
  geom_col(width = 0.6, alpha = 0.85) +
  geom_text(aes(label = label), vjust = -0.4, size = 4, lineheight = 0.85) +
  facet_wrap(~ pain_group_broad) +
  scale_fill_manual(values = TIER_COLORS, guide = "none") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.22))) +
  labs(x = "Engagement Tier", y = "Number of participants") +
  theme_paper(base_size = 14) +
  theme(strip.text = element_text(size = 14, face = "bold"))

# Panel E: Compliance by type & group
p_compliance_grp <- ggplot(comp_long, aes(x = type, y = compliance_pct)) +
  geom_hline(yintercept = 100, linetype = "dashed", colour = ACCENT_COLOR, linewidth = 0.6) +
  geom_col(data = comp_grp_summary, aes(x = type, y = mean_val, fill = type),
           width = 0.55, alpha = 0.65) +
  geom_linerange(data = comp_grp_summary,
                 aes(x = type, ymin = mean_val - sd_val, ymax = mean_val + sd_val),
                 inherit.aes = FALSE, linewidth = 0.8, colour = "grey20") +
  geom_jitter(aes(colour = type), width = 0.22, size = 1.8, alpha = 0.55, stroke = 0) +
  facet_wrap(~ pain_group_broad) +
  # Medians and IQRs cannot fall below 0, so nothing is clipped here any more;
  # the limit is only headroom for the jittered points at 100%.
  scale_y_continuous(breaks = seq(0, 100, 25), labels = function(x) paste0(x, "%")) +
  coord_cartesian(ylim = c(0, 115)) +
  scale_fill_manual(values = COMPLIANCE_COLORS, guide = "none") +
  scale_colour_manual(values = COMPLIANCE_COLORS, guide = "none") +
  labs(x = "Check-in Type", y = "Compliance (%)") +
  theme_paper(base_size = 14) +
  theme(strip.text = element_text(size = 14, face = "bold"),
        axis.text.x = element_text(size = 10, lineheight = 0.85, angle = 35, hjust = 1))

# Panel F: Compliance tier by group
p_comp_tier_grp <- ggplot(comp_tier_grp, aes(x = type, y = pct, fill = compliance_tier)) +
  geom_col(width = 0.6, alpha = 0.85) +
  geom_text(aes(label = sprintf("%.0f%%", pct)),
            position = position_stack(vjust = 0.5),
            size = 3.2, colour = "white", fontface = "bold") +
  facet_wrap(~ pain_group_broad) +
  scale_fill_manual(values = TIER_COLORS, name = "Compliance\nTier") +
  scale_y_continuous(labels = function(x) paste0(x, "%"),
                     expand = expansion(mult = c(0, 0.02))) +
  labs(x = "Check-in Type", y = "Participants (%)") +
  theme_paper(base_size = 14) +
  theme(strip.text = element_text(size = 14, face = "bold"),
        axis.text.x = element_text(size = 10, lineheight = 0.85, angle = 35, hjust = 1),
        legend.position = "right")

# Combine 6 panels
f9A <- p_days_grp      + theme(plot.title = element_blank()) + labs(tag = "A")
f9B <- p_bytype_grp    + theme(plot.title = element_blank()) + labs(tag = "B")
f9C <- p_rain_grp      + theme(plot.title = element_blank()) + labs(tag = "C")
f9D <- p_tier_grp      + theme(plot.title = element_blank()) + labs(tag = "D")
f9E <- p_compliance_grp + theme(plot.title = element_blank()) + labs(tag = "E")
f9F <- p_comp_tier_grp  + theme(plot.title = element_blank()) + labs(tag = "F")

fig9 <- (f9A | f9B) / (f9C | f9D) / (f9E | f9F)

save_figure(fig9, "unused_engagement_bygroup", width = 14, height = 21)
}

# ============================================================================
# Summary
# ============================================================================
cat("\n")
cat(strrep("=", 55), "\n")
cat("Engagement & Compliance analysis complete!\n")
cat(strrep("=", 55), "\n\n")

cat("Tables:\n")
cat(sprintf("  ✓ %s/supplementary/engagement_user.csv (%d rows)\n", TABLE_DIR, nrow(engagement_user)))
cat(sprintf("  ✓ %s/table3_engagement.csv (%d rows)\n", TABLE_DIR, nrow(table3_engagement)))

cat("\nFigures:\n")
cat(sprintf("  ✓ %s/fig2_engagement.png/.pdf\n", FIG_DIR))
cat(sprintf("  ✓ %s/fig3_compliance.png/.pdf\n", FIG_DIR))
cat(sprintf("  ✓ Figure 9 generated separately via R/08_group_aggregate.R\n"))

cat("\nKey statistics:\n")
cat(sprintf("  N = %d participants (%d with ≥1 check-in)\n", nrow(engagement), n_active))
cat(sprintf("  Total check-ins: %s\n", format(sum(engagement$n_checkins), big.mark = ",")))
cat(sprintf("  Median temporal coverage: %.0f%% (IQR: %.0f–%.0f%%)\n",
            median(active$temporal_coverage) * 100,
            quantile(active$temporal_coverage, 0.25) * 100,
            quantile(active$temporal_coverage, 0.75) * 100))
cat(sprintf("  Engagement tiers: High=%d, Moderate=%d, Low=%d\n",
            tier_overall$n[tier_overall$engagement_tier == "High"],
            tier_overall$n[tier_overall$engagement_tier == "Moderate"],
            tier_overall$n[tier_overall$engagement_tier == "Low"]))

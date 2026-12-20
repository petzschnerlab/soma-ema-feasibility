#!/usr/bin/env Rscript
# ============================================================================
# 08_group_aggregate.R — Figure 9 & Table 6: Engagement by Pain Group
# ============================================================================
# Computes per-user engagement/compliance metrics and compares Pain vs Healthy.
#
# Figure 9 panels (6-panel composite, 3×2):
#   A: Check-in days by type (mean ± SD + jitter), faceted by group
#   B: Check-in counts by type, faceted by group
#   C: Temporal coverage raincloud by group
#   D: Engagement tier bar chart by group
#   E: Compliance by type, faceted by group
#   F: Compliance tier stacked bars by group
#
# Table 6: Engagement & compliance by pain group with statistical tests
#
# Outputs:
#   output/figures/sfig3_group_engagement.png/.pdf
#   output/tables/supplementary/stable4_engagement_bygroup.csv
#   output/tables/supplementary/per_user_metrics.csv
# ============================================================================

source("R/00_setup.R")

cat("Figure 9 & Table 6: Engagement by Pain Group\n")
cat(strrep("-", 70), "\n\n")

# ── Compute per-user metrics from responses ────────────────────────────────
cat("Computing per-user engagement metrics...\n")

# Add enrollment dates to responses
resp <- responses %>%
  left_join(participants %>% select(participant_id, enroll_date, pain_group_broad),
            by = "participant_id") %>%
  mutate(
    date     = as.Date(created_at),
    datetime = as.POSIXct(created_at)
  )

# Per-user check-in counts and days
user_yield <- resp %>%
  group_by(participant_id, pain_group_broad) %>%
  summarise(
    n_checkins  = n(),
    n_evening   = sum(subtype == "evening", na.rm = TRUE),
    n_momentary = sum(subtype == "random",  na.rm = TRUE),
    n_voluntary = sum(subtype == "quick",   na.rm = TRUE),
    n_days_active = n_distinct(date),
    days_evening   = n_distinct(date[subtype == "evening"]),
    days_momentary = n_distinct(date[subtype == "random"]),
    days_voluntary = n_distinct(date[subtype == "quick"]),
    days_either    = n_distinct(date[subtype %in% c("evening", "random")]),
    days_both      = length(intersect(unique(date[subtype == "evening"]),
                                      unique(date[subtype == "random"]))),
    .groups = "drop"
  ) %>%
  mutate(
    # Temporal coverage and CI per active day
    temporal_coverage = n_days_active / STUDY_WINDOW,
    ci_per_day        = n_checkins / pmax(n_days_active, 1),
    
    # Check-in composition
    pct_evening   = 100 * n_evening / pmax(n_checkins, 1),
    pct_momentary = 100 * n_momentary / pmax(n_checkins, 1),
    pct_voluntary = 100 * n_voluntary / pmax(n_checkins, 1),
    
    # Compliance rates (%)
    compliance_evening   = 100 * days_evening / STUDY_WINDOW,
    compliance_momentary = 100 * days_momentary / STUDY_WINDOW,
    compliance_either    = 100 * days_either / STUDY_WINDOW,
    compliance_prompted  = 100 * (days_evening + days_momentary) / (2 * STUDY_WINDOW),
    
    # Engagement tier
    engagement_tier = case_when(
      temporal_coverage >= 0.75 ~ "High",
      temporal_coverage >= 0.25 ~ "Moderate",
      TRUE                      ~ "Low"
    ),
    engagement_tier = factor(engagement_tier, levels = c("High", "Moderate", "Low"))
  )

# Compute inter-check-in intervals (ICI)
ici_data <- resp %>%
  arrange(participant_id, datetime) %>%
  group_by(participant_id) %>%
  mutate(ici_hours = as.numeric(difftime(datetime, lag(datetime), units = "hours"))) %>%
  filter(!is.na(ici_hours), ici_hours > 0) %>%
  summarise(median_ici_hours = median(ici_hours, na.rm = TRUE), .groups = "drop")

user_yield <- user_yield %>%
  left_join(ici_data, by = "participant_id") %>%
  mutate(median_ici_hours = replace_na(median_ici_hours, NA_real_))

# Save per-user metrics
dir.create(file.path(TABLE_DIR, "supplementary"), showWarnings = FALSE, recursive = TRUE)
write_csv(user_yield, file.path(TABLE_DIR, "supplementary", "per_user_metrics.csv"))
cat(sprintf("  ✓ supplementary/per_user_metrics.csv (%d rows)\n", nrow(user_yield)))

n_healthy <- sum(user_yield$pain_group_broad == "Healthy")
n_pain    <- sum(user_yield$pain_group_broad == "Pain")
cat(sprintf("  Groups: Healthy (n=%d), Pain (n=%d)\n", n_healthy, n_pain))

# ── Prepare long-format data for figures ───────────────────────────────────
# Check-in counts by type
ci_long <- user_yield %>%
  select(participant_id, pain_group_broad,
         Total = n_checkins, Evening = n_evening,
         Momentary = n_momentary, Voluntary = n_voluntary) %>%
  pivot_longer(c(Total, Evening, Momentary, Voluntary),
               names_to = "type", values_to = "count") %>%
  mutate(type = factor(type, levels = c("Total", "Evening", "Momentary", "Voluntary")))

# Check-in days by type
days_long <- user_yield %>%
  select(participant_id, pain_group_broad,
         Total = n_days_active, Evening = days_evening,
         Momentary = days_momentary, Voluntary = days_voluntary) %>%
  pivot_longer(c(Total, Evening, Momentary, Voluntary),
               names_to = "type", values_to = "days") %>%
  mutate(type = factor(type, levels = c("Total", "Evening", "Momentary", "Voluntary")))

# Compliance by type
# Note: avoid \n in column names before pivot_longer (tidyr 1.3+ rejects non-unique spec names)
comp_long <- user_yield %>%
  select(participant_id, pain_group_broad,
         `Any-prompt (either type)` = compliance_either,
         `Composite (mean of types)`   = compliance_prompted,
         Evening                    = compliance_evening,
         Momentary                  = compliance_momentary) %>%
  pivot_longer(c(`Any-prompt (either type)`, `Composite (mean of types)`, Evening, Momentary),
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

# ============================================================================
# Table 6: Group Comparison with Statistical Tests
# ============================================================================
cat("\n", strrep("=", 70), "\n")
cat("Building Table 6...\n")
cat(strrep("=", 70), "\n\n")

# Helper functions
fmt_miq <- function(x) {
  sprintf("%.1f (%.1f–%.1f)", median(x, na.rm = TRUE),
          quantile(x, 0.25, na.rm = TRUE), quantile(x, 0.75, na.rm = TRUE))
}

wilcox_row <- function(label, var, healthy_df, pain_df, mult = 1) {
  x_healthy <- healthy_df[[var]] * mult
  x_pain    <- pain_df[[var]] * mult
  x_healthy <- x_healthy[!is.na(x_healthy)]
  x_pain    <- x_pain[!is.na(x_pain)]
  
  if (length(x_healthy) < 2 || length(x_pain) < 2) {
    return(tibble(Metric = label, 
                  `Healthy (n = 41)` = fmt_miq(x_healthy),
                  `Pain (n = 173)` = fmt_miq(x_pain), 
                  p = "—"))
  }
  
  w_test <- wilcox.test(x_healthy, x_pain, exact = FALSE)
  tibble(
    Metric = label,
    `Healthy (n = 41)` = fmt_miq(x_healthy),
    `Pain (n = 173)` = fmt_miq(x_pain),
    p = sprintf("%.3f", w_test$p.value)
  )
}

healthy <- user_yield %>% filter(pain_group_broad == "Healthy")
pain    <- user_yield %>% filter(pain_group_broad == "Pain")

# Engagement metrics  
table6_engagement <- bind_rows(
  tibble(Metric = "**Engagement**", `Healthy (n = 41)` = "", `Pain (n = 173)` = "", p = ""),
  wilcox_row("Total check-ins",           "n_checkins",         healthy, pain),
  wilcox_row("Active days",               "n_days_active",      healthy, pain),
  wilcox_row("Temporal coverage, %",      "temporal_coverage",  healthy, pain, mult = 100),
  wilcox_row("Check-ins per active day",  "ci_per_day",         healthy, pain),
  wilcox_row("Inter-check-in interval, hours", "median_ici_hours", healthy, pain),
  wilcox_row("Composition: % evening",    "pct_evening",        healthy, pain),
  wilcox_row("Composition: % momentary",  "pct_momentary",      healthy, pain),
  wilcox_row("Composition: % voluntary",  "pct_voluntary",      healthy, pain)
)

# Engagement tier (Fisher's exact)
tier_table <- table(user_yield$engagement_tier, user_yield$pain_group_broad)
fisher_tier <- fisher.test(tier_table)

tier_healthy <- healthy %>% count(engagement_tier) %>% mutate(pct = 100 * n / sum(n))
tier_pain    <- pain    %>% count(engagement_tier) %>% mutate(pct = 100 * n / sum(n))

tier_fmt <- function(tier_df, tier) {
  row <- tier_df %>% filter(engagement_tier == tier)
  if (nrow(row) == 0) return("0 (0.0%)")
  sprintf("%d (%.1f%%)", row$n, row$pct)
}

table6_tiers <- tibble(
  Metric = c("Engagement tier: High", "Engagement tier: Moderate", "Engagement tier: Low"),
  `Healthy (n = 41)` = c(tier_fmt(tier_healthy, "High"), 
                         tier_fmt(tier_healthy, "Moderate"),
                         tier_fmt(tier_healthy, "Low")),
  `Pain (n = 173)` = c(tier_fmt(tier_pain, "High"),
                       tier_fmt(tier_pain, "Moderate"),
                       tier_fmt(tier_pain, "Low")),
  p = c(sprintf("%.3f†", fisher_tier$p.value), "", "")
)

# Compliance metrics
table6_compliance <- bind_rows(
  tibble(Metric = "**Compliance**", `Healthy (n = 41)` = "", `Pain (n = 173)` = "", p = ""),
  wilcox_row("Evening compliance, %",                    "compliance_evening",   healthy, pain),
  wilcox_row("Momentary compliance, %",                  "compliance_momentary", healthy, pain),
  wilcox_row("Any-prompt compliance, %",     "compliance_either",    healthy, pain),
  wilcox_row("Composite compliance, %",       "compliance_prompted",  healthy, pain)
)

# Combine all
table6 <- bind_rows(table6_engagement, table6_tiers, table6_compliance)

# Supplementary Table 4: lives in the supplementary directory with the other
# S-tables, not alongside the main-text tables.
dir.create(file.path(TABLE_DIR, "supplementary"), showWarnings = FALSE, recursive = TRUE)
write_csv(table6, file.path(TABLE_DIR, "supplementary", "stable4_engagement_bygroup.csv"))
cat(sprintf("  ✓ stable4_engagement_bygroup.csv (%d rows)\n", nrow(table6)))

# Print table
cat("\n── Table 6: Engagement by Pain Group ──\n\n")
print(table6, n = Inf)

# ============================================================================
# Figure 9: 6-Panel Composite
# ============================================================================
cat("\n", strrep("=", 70), "\n")
cat("Building Figure 9...\n")
cat(strrep("=", 70), "\n\n")

panel_theme <- theme_paper(base_size = 14) +
  theme(plot.title  = element_blank(),
        plot.tag    = element_text(size = 18, face = "bold"),
        axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1))

# ── Panel A: Check-in days by type, faceted by group ───────────────────────
cat("  Panel A: Check-in days by type...\n")

days_summary <- days_long %>%
  group_by(pain_group_broad, type) %>%
  summarise(median_val = median(days),
            q25 = quantile(days, 0.25), q75 = quantile(days, 0.75),
            .groups = "drop")

p5a <- ggplot(days_long, aes(x = type, y = days)) +
  geom_hline(yintercept = STUDY_WINDOW, linetype = "dashed",
             colour = ACCENT_COLOR, linewidth = 0.5) +
  geom_col(data = days_summary, aes(x = type, y = median_val, fill = type),
           width = 0.55, alpha = 0.65) +
  geom_linerange(data = days_summary,
                 aes(x = type, ymin = q25, ymax = q75),
                 inherit.aes = FALSE, linewidth = 0.7, colour = "grey20") +
  geom_jitter(aes(colour = type), width = 0.2, size = 1.4, alpha = 0.5, stroke = 0) +
  facet_wrap(~ pain_group_broad) +
  scale_fill_manual(values = CHECKIN_TYPE_COLORS, guide = "none") +
  scale_colour_manual(values = CHECKIN_TYPE_COLORS, guide = "none") +
  labs(x = "Check-in Type", y = "Days") +
  theme_paper(base_size = 14) +
  theme(strip.text = element_text(size = 14, face = "bold"))

# ── Panel B: Check-in counts by type, faceted by group ─────────────────────
cat("  Panel B: Check-in counts by type...\n")

ci_summary <- ci_long %>%
  group_by(pain_group_broad, type) %>%
  summarise(median_val = median(count),
            q25 = quantile(count, 0.25), q75 = quantile(count, 0.75),
            .groups = "drop")

p5b <- ggplot(ci_long, aes(x = type, y = count)) +
  geom_col(data = ci_summary, aes(x = type, y = median_val, fill = type),
           width = 0.55, alpha = 0.65) +
  geom_linerange(data = ci_summary,
                 aes(x = type, ymin = q25, ymax = q75),
                 inherit.aes = FALSE, linewidth = 0.7, colour = "grey20") +
  geom_jitter(aes(colour = type), width = 0.2, size = 1.4, alpha = 0.5, stroke = 0) +
  facet_wrap(~ pain_group_broad) +
  scale_fill_manual(values = CHECKIN_TYPE_COLORS, guide = "none") +
  scale_colour_manual(values = CHECKIN_TYPE_COLORS, guide = "none") +
  labs(x = "Check-in Type", y = "Check-ins") +
  theme_paper(base_size = 14) +
  theme(strip.text = element_text(size = 14, face = "bold"))

# ── Panel C: Temporal coverage raincloud by group ──────────────────────────
cat("  Panel C: Temporal coverage raincloud...\n")

panel_c_group_colors <- c(
  "Healthy" = "#59A14F",
  "Pain"    = "#B2182B"
)

p5c <- ggplot(user_yield %>%
                mutate(pain_group_broad = factor(pain_group_broad,
                                                 levels = c("Healthy", "Pain"))),
              aes(x = pain_group_broad, y = temporal_coverage * 100,
                  fill = pain_group_broad, colour = pain_group_broad)) +
  stat_halfeye(adjust = 0.8, width = 0.5, .width = 0,
               point_colour = NA, side = "right", alpha = 0.6) +
  geom_boxplot(aes(fill = pain_group_broad), width = 0.12, outlier.shape = NA,
               colour = "grey30", alpha = 0.25) +
  geom_jitter(width = 0.08, height = 0, alpha = 0.4, size = 1.2, shape = 16) +
  scale_fill_manual(values = panel_c_group_colors, breaks = c("Healthy", "Pain"), guide = "none") +
  scale_colour_manual(values = panel_c_group_colors, breaks = c("Healthy", "Pain"), guide = "none") +
  coord_flip() +
  labs(y = "Temporal Coverage (%)", x = NULL) +
  theme_paper(base_size = 14)

# ── Panel D: Engagement tier bar chart by group ────────────────────────────
cat("  Panel D: Engagement tier distribution...\n")

tier_plot <- user_yield %>%
  group_by(pain_group_broad, engagement_tier) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(pain_group_broad) %>%
  mutate(pct   = round(100 * n / sum(n), 1),
         label = sprintf("%d\n(%.0f%%)", n, pct)) %>%
  ungroup()

p5d <- ggplot(tier_plot, aes(x = engagement_tier, y = n, fill = engagement_tier)) +
  geom_col(width = 0.6, alpha = 0.85) +
  geom_text(aes(label = label), vjust = -0.4, size = 3.5, lineheight = 0.85) +
  facet_wrap(~ pain_group_broad) +
  scale_fill_manual(values = TIER_COLORS, guide = "none") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.22))) +
  labs(x = "Engagement Tier", y = "Participants") +
  theme_paper(base_size = 14) +
  theme(strip.text = element_text(size = 14, face = "bold"))

# ── Panel E: Compliance by type, faceted by group ──────────────────────────
cat("  Panel E: Compliance by type...\n")

comp_summary <- comp_long %>%
  group_by(pain_group_broad, type) %>%
  summarise(median_val = median(compliance_pct, na.rm = TRUE),
            q25 = quantile(compliance_pct, 0.25, na.rm = TRUE),
            q75 = quantile(compliance_pct, 0.75, na.rm = TRUE),
            .groups  = "drop")

p5e <- ggplot(comp_long, aes(x = type, y = compliance_pct)) +
  geom_hline(yintercept = 100, linetype = "dashed",
             colour = ACCENT_COLOR, linewidth = 0.6) +
  geom_col(data = comp_summary, aes(x = type, y = median_val, fill = type),
           width = 0.55, alpha = 0.65) +
  geom_linerange(data = comp_summary,
                 aes(x = type, ymin = q25, ymax = q75),
                 inherit.aes = FALSE, linewidth = 0.8, colour = "grey20") +
  geom_jitter(aes(colour = type), width = 0.22, size = 1.6, alpha = 0.55, stroke = 0) +
  facet_wrap(~ pain_group_broad) +
  scale_y_continuous(breaks = seq(0, 100, 25),
                     labels = function(x) paste0(x, "%")) +
  coord_cartesian(ylim = c(0, 115)) +
  scale_fill_manual(values = COMPLIANCE_COLORS, guide = "none") +
  scale_colour_manual(values = COMPLIANCE_COLORS, guide = "none") +
  labs(x = "Compliance Type", y = "Compliance (%)") +
  theme_paper(base_size = 14) +
  theme(strip.text  = element_text(size = 14, face = "bold"))

# ── Panel F: Compliance tier stacked bars by group ─────────────────────────
cat("  Panel F: Compliance tier distribution...\n")

comp_tier <- comp_long %>%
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

p5f <- ggplot(comp_tier, aes(x = type, y = pct, fill = compliance_tier)) +
  geom_col(width = 0.6, alpha = 0.85) +
  geom_text(aes(label = ifelse(pct >= 5, sprintf("%.0f%%", pct), "")),
            position = position_stack(vjust = 0.5),
            size = 3.2, colour = "white", fontface = "bold") +
  facet_wrap(~ pain_group_broad) +
  scale_fill_manual(values = TIER_COLORS, name = "Compliance\nTier") +
  scale_y_continuous(labels = function(x) paste0(x, "%"),
                     expand = expansion(mult = c(0, 0.02))) +
  labs(x = "Compliance Type", y = "Participants (%)") +
  theme_paper(base_size = 14) +
  theme(strip.text  = element_text(size = 14, face = "bold"),
      legend.position = "right")

# ── Assemble 6-panel composite ─────────────────────────────────────────────
cat("  Assembling composite figure...\n")

fig9 <- (p5a + panel_theme + labs(tag = "A")) + 
        (p5b + panel_theme + labs(tag = "B")) +
        (p5c + panel_theme + labs(tag = "C")) + 
        (p5d + panel_theme + labs(tag = "D")) +
        (p5e + panel_theme + labs(tag = "E")) + 
        (p5f + panel_theme + labs(tag = "F")) +
        plot_layout(ncol = 2)

save_figure(fig9, "sfig3_group_engagement", width = 14, height = 21)

# ── Print summary ──────────────────────────────────────────────────────────
cat("\n", strrep("=", 70), "\n")
cat("Summary\n")
cat(strrep("=", 70), "\n\n")

cat("Engagement metrics (median):\n")
cat(sprintf("  Total check-ins: Healthy=%.0f, Pain=%.0f\n",
            median(healthy$n_checkins), median(pain$n_checkins)))
cat(sprintf("  Active days: Healthy=%.0f, Pain=%.0f\n",
            median(healthy$n_days_active), median(pain$n_days_active)))
cat(sprintf("  Temporal coverage: Healthy=%.1f%%, Pain=%.1f%%\n",
            median(healthy$temporal_coverage) * 100, 
            median(pain$temporal_coverage) * 100))

cat("\nCompliance (median):\n")
cat(sprintf("  Evening: Healthy=%.1f%%, Pain=%.1f%%\n",
            median(healthy$compliance_evening), median(pain$compliance_evening)))
cat(sprintf("  Overall (either): Healthy=%.1f%%, Pain=%.1f%%\n",
            median(healthy$compliance_either), median(pain$compliance_either)))

cat(sprintf("\nFisher's exact test for engagement tier: p = %.4f\n", fisher_tier$p.value))

cat("\n† p-values from Wilcoxon rank-sum tests (continuous) or\n")
cat("  Fisher's exact test (categorical: engagement tier)\n")

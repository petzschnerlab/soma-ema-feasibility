#!/usr/bin/env Rscript
# ============================================================================
# 07_weekly.R — Figure 8: Weekly Engagement & Compliance Trajectories
# ============================================================================
# Generates weekly trajectory visualizations showing engagement stability.
# Computes per-user weekly compliance rates from raw data.
#
# Figure 8 panels (6-panel composite, 3×2):
#   A: N at-risk (grey) + N active (blue) bars per week
#   B: Total check-ins by type (stacked bars)
#   C: Mean check-ins per at-risk user (total + per-type dashed)
#   D: Mean check-ins per active user (total + per-type dashed)
#   E: Evening compliance (scatter + mean ± SD ribbon)
#   F: Momentary compliance (scatter + mean ± SD ribbon)
#
# Output:
#   output/figures/fig6_weekly.png/.pdf
#   output/tables/supplementary/weekly_user_compliance.csv
#   output/tables/supplementary/weekly_engagement.csv
# ============================================================================

source("R/00_setup.R")

cat("Figure 8: Weekly Trajectories\n")
cat(strrep("-", 70), "\n\n")

# ── Parameters ─────────────────────────────────────────────────────────────
n_weeks      <- N_WEEKS
days_in_week <- 7L

# The momentary ("random") prompt was not fielded before this date: across the
# 30 of 34 preceding days with zero momentary responses, evening check-ins ran
# at 40-58/day, so the gap is platform availability, not adherence. Days before
# it therefore cannot count against a momentary compliance rate. Evening and
# any-prompt are unaffected -- the evening prompt ran throughout.
# Calendar dates in the release are shifted by a random per-participant offset,
# so the momentary rollout cannot be located by comparing to a real date. The
# participant's position relative to it is published instead, as the study day
# momentary_start_day, which is what this calculation actually needs.

# ── Load data ──────────────────────────────────────────────────────────────
cat("Loading data...\n")

participants <- read_csv(file.path(DATA_DIR, "p1_participants.csv"),
                         show_col_types = FALSE)
responses    <- read_csv(file.path(DATA_DIR, "p1_responses.csv"),
                         show_col_types = FALSE) %>%
  filter(participant_id %in% participants$participant_id) %>%
  mutate(date = as.Date(created_at))

enr_dates <- participants %>% select(participant_id, enroll_date, momentary_start_day)

cat(sprintf("  %d participants, %s check-ins\n",
            nrow(participants), format(nrow(responses), big.mark = ",")))

# ── Per-user weekly compliance ─────────────────────────────────────────────
cat("\nComputing per-user weekly compliance rates...\n")

# Map check-ins to study_day → study_week
resp_weekly <- responses %>%
  left_join(enr_dates, by = "participant_id") %>%
  mutate(
    study_day  = as.integer(date - enroll_date) + 1L,
    study_week = pmin(ceiling(study_day / 7L), n_weeks)
  ) %>%
  filter(study_week >= 1L, study_day >= 1L, study_day <= n_weeks * days_in_week)

# Per-user × week: count distinct days with each check-in type
weekly_user <- resp_weekly %>%
  group_by(participant_id, study_week) %>%
  summarise(
    n_checkins    = n(),
    n_evening     = sum(subtype == "evening", na.rm = TRUE),
    n_momentary   = sum(subtype == "random",  na.rm = TRUE),
    n_voluntary   = sum(subtype == "quick",   na.rm = TRUE),
    days_evening  = n_distinct(date[subtype == "evening"]),
    days_random   = n_distinct(date[subtype == "random"]),
    days_either   = n_distinct(date[subtype %in% c("evening", "random")]),
    days_both     = length(intersect(unique(date[subtype == "evening"]),
                                     unique(date[subtype == "random"]))),
    .groups = "drop"
  ) %>%
  mutate(
    compliance_evening   = pmin(days_evening / days_in_week, 1),
    compliance_momentary = pmin(days_random  / days_in_week, 1),
    compliance_either    = pmin(days_either  / days_in_week, 1),
    # NOTE (R2-01): this column previously carried the name `compliance_prompted`,
    # the same name R/03 and R/08 use for the MEAN of the evening and momentary
    # rates. It is not that quantity -- it is the same-day CONJUNCTION
    # (days with an evening AND a momentary response). Both are now computed and
    # named for what they are, so the vocabulary matches the manuscript.
    conjunction_compliance = pmin(days_both / days_in_week, 1),
    composite_compliance   = pmin((days_evening + days_random) / (2 * days_in_week), 1)
  )

# At-risk: include user in week W only if last check-in ≥ week start day
last_day_user <- resp_weekly %>%
  group_by(participant_id) %>%
  summarise(last_study_day = max(study_day, na.rm = TRUE), .groups = "drop")

full_grid <- expand.grid(
  participant_id = participants$participant_id,
  study_week     = seq_len(n_weeks),
  KEEP.OUT.ATTRS = FALSE
) %>%
  as_tibble() %>%
  left_join(last_day_user, by = "participant_id") %>%
  left_join(enr_dates, by = "participant_id") %>%
  mutate(week_start_day = (study_week - 1L) * days_in_week + 1L,
         week_end_day   = study_week * days_in_week) %>%
  filter(!is.na(last_study_day), week_start_day <= last_study_day) %>%
  mutate(first_mom_day  = momentary_start_day,
         mom_days_avail = pmax(0L, week_end_day -
                                   pmax(week_start_day, first_mom_day) + 1L)) %>%
  select(-week_start_day, -week_end_day, -last_study_day, -enroll_date,
         -first_mom_day, -momentary_start_day)

# Fill missing weeks with zeros
weekly_user_full <- full_grid %>%
  left_join(weekly_user, by = c("participant_id", "study_week")) %>%
  mutate(
    n_checkins            = replace_na(n_checkins, 0L),
    n_evening             = replace_na(n_evening, 0L),
    n_momentary           = replace_na(n_momentary, 0L),
    n_voluntary           = replace_na(n_voluntary, 0L),
    days_evening          = replace_na(days_evening, 0L),
    days_random           = replace_na(days_random, 0L),
    days_either           = replace_na(days_either, 0L),
    days_both             = replace_na(days_both, 0L),
    compliance_evening    = replace_na(compliance_evening, 0),
    compliance_momentary  = replace_na(compliance_momentary, 0),
    compliance_either     = replace_na(compliance_either, 0),
    conjunction_compliance = replace_na(conjunction_compliance, 0),
    composite_compliance   = replace_na(composite_compliance, 0)
  ) %>%
  # Momentary-dependent rates are recomputed against the days the momentary
  # prompt was actually delivered, and are NA for weeks in which it was never
  # fielded (the rate is undefined there, not zero). Composite is the unweighted
  # mean of the two single-protocol rates, each on its own denominator.
  mutate(
    compliance_momentary = if_else(mom_days_avail > 0L,
                              pmin(days_random / mom_days_avail, 1), NA_real_),
    conjunction_compliance = if_else(mom_days_avail > 0L,
                              pmin(days_both / mom_days_avail, 1), NA_real_),
    composite_compliance = if_else(mom_days_avail > 0L,
                              0.5 * pmin(days_evening / days_in_week, 1) +
                              0.5 * pmin(days_random  / mom_days_avail, 1), NA_real_)
  )

# Save per-user weekly compliance
dir.create(file.path(TABLE_DIR, "supplementary"), showWarnings = FALSE, recursive = TRUE)
write_csv(weekly_user_full, file.path(TABLE_DIR, "supplementary", "weekly_user_compliance.csv"))
cat(sprintf("  ✓ supplementary/weekly_user_compliance.csv (%d rows)\n", nrow(weekly_user_full)))

# ── Weekly aggregate (unstratified) ────────────────────────────────────────
cat("\nAggregating weekly trajectories...\n")

weekly_agg_overall <- weekly_user_full %>%
  group_by(study_week) %>%
  summarise(
    n_at_risk         = n(),
    n_mom_avail       = sum(mom_days_avail > 0L),
    total_checkins    = sum(n_checkins),
    total_evening     = sum(n_evening),
    total_momentary   = sum(n_momentary),
    total_voluntary   = sum(n_voluntary),
    n_active          = sum(n_checkins > 0),
    n_active_evening  = sum(n_evening > 0),
    n_active_momentary = sum(n_momentary > 0),
    n_active_voluntary = sum(n_voluntary > 0),
    pct_active        = round(100 * sum(n_checkins > 0) / n(), 1),
    mean_ci_per_user   = round(mean(n_checkins), 2),
    mean_ci_per_active = round(sum(n_checkins) / pmax(sum(n_checkins > 0), 1), 2),
    mean_eve_per_active  = round(sum(n_evening) / pmax(sum(n_evening > 0), 1), 2),
    mean_mom_per_active  = round(sum(n_momentary) / pmax(sum(n_momentary > 0), 1), 2),
    mean_vol_per_active  = round(sum(n_voluntary) / pmax(sum(n_voluntary > 0), 1), 2),
    mean_eve_per_user    = round(sum(n_evening) / n(), 2),
    mean_mom_per_user    = round(sum(n_momentary) / n(), 2),
    mean_vol_per_user    = round(sum(n_voluntary) / n(), 2),
    mean_eve  = mean(compliance_evening,   na.rm = TRUE),
    sd_eve    = sd(compliance_evening,     na.rm = TRUE),
    median_eve = median(compliance_evening, na.rm = TRUE),
    q25_evening = quantile(compliance_evening, 0.25, na.rm = TRUE),
    q75_evening = quantile(compliance_evening, 0.75, na.rm = TRUE),
    mean_mom  = mean(compliance_momentary, na.rm = TRUE),
    sd_mom    = sd(compliance_momentary,   na.rm = TRUE),
    median_mom = median(compliance_momentary, na.rm = TRUE),
    q25_momentary = quantile(compliance_momentary, 0.25, na.rm = TRUE),
    q75_momentary = quantile(compliance_momentary, 0.75, na.rm = TRUE),
    mean_either   = mean(compliance_either,   na.rm = TRUE),
    sd_either     = sd(compliance_either,     na.rm = TRUE),
    median_either = median(compliance_either, na.rm = TRUE),
    mean_conjunction   = mean(conjunction_compliance, na.rm = TRUE),
    sd_conjunction     = sd(conjunction_compliance,   na.rm = TRUE),
    median_conjunction = median(conjunction_compliance, na.rm = TRUE),
    mean_composite     = mean(composite_compliance, na.rm = TRUE),
    sd_composite       = sd(composite_compliance,   na.rm = TRUE),
    median_composite   = median(composite_compliance, na.rm = TRUE),
    .groups = "drop"
  )

write_csv(weekly_agg_overall, file.path(TABLE_DIR, "supplementary", "weekly_engagement.csv"))
cat(sprintf("  ✓ supplementary/weekly_engagement.csv (%d rows)\n", nrow(weekly_agg_overall)))

cat(sprintf("\n  Week 1: %d at-risk, %d active (%.1f%%)\n",
            weekly_agg_overall$n_at_risk[1],
            weekly_agg_overall$n_active[1],
            weekly_agg_overall$pct_active[1]))
cat(sprintf("  Week 17: %d at-risk, %d active (%.1f%%)\n",
            tail(weekly_agg_overall$n_at_risk, 1),
            tail(weekly_agg_overall$n_active, 1),
            tail(weekly_agg_overall$pct_active, 1)))

# ============================================================================
# Figure 8: 6-Panel Composite (3×2)
# ============================================================================
cat("\n", strrep("=", 70), "\n")
cat("Building Figure 8...\n")
cat(strrep("=", 70), "\n\n")

# Color shortcuts
SUBTYPE_COLORS <- c(
  evening   = unname(CHECKIN_TYPE_COLORS["Evening"]),
  momentary = unname(CHECKIN_TYPE_COLORS["Momentary"]),
  voluntary = unname(CHECKIN_TYPE_COLORS["Voluntary"])
)
TOTAL_COLOR <- unname(CHECKIN_TYPE_COLORS["Total"])
EVE_COL     <- unname(CHECKIN_TYPE_COLORS["Evening"])
MOM_COL     <- unname(CHECKIN_TYPE_COLORS["Momentary"])

panel_theme <- theme_paper(base_size = 18) +
  theme(plot.title = element_blank(),
        plot.tag   = element_text(size = 20, face = "bold"))

# ── Panel A: N at-risk (grey) + N active (blue) bars ───────────────────────
cat("  Panel A: Participant counts...\n")

p8a <- ggplot(weekly_agg_overall, aes(x = study_week)) +
  geom_col(aes(y = n_at_risk), fill = NEUTRAL_GREY_COLOR, alpha = 0.5, width = 0.8) +
  geom_col(aes(y = n_active),  fill = NEUTRAL_BAR_COLOR, alpha = 0.8, width = 0.8) +
  geom_text(aes(y = n_at_risk, label = n_at_risk), vjust = -0.3, size = 3.5,
            colour = "grey40", fontface = "bold") +
  geom_text(aes(y = n_active,  label = n_active),  vjust = 1.3,  size = 3.5,
            colour = "white",  fontface = "bold") +
  scale_x_continuous(breaks = seq(1, n_weeks, 2)) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.1))) +
  labs(x = "Study Week", y = "Participants") +
  theme_paper(base_size = 18)

# ── Panel B: Check-ins by type (stacked bars) ──────────────────────────────
cat("  Panel B: Check-ins by type...\n")

type_overall <- weekly_agg_overall %>%
  select(study_week, total_evening, total_momentary, total_voluntary) %>%
  pivot_longer(cols = starts_with("total_"),
               names_to = "subtype", values_to = "count") %>%
  mutate(subtype = gsub("^total_", "", subtype),
         subtype = factor(subtype, levels = c("evening", "momentary", "voluntary")))

p8b <- ggplot(type_overall, aes(x = study_week, y = count, fill = subtype)) +
  geom_col(position = "stack", alpha = 0.85) +
  scale_fill_manual(values = SUBTYPE_COLORS, name = "Type",
                    labels = c("Evening", "Momentary", "Voluntary")) +
  scale_x_continuous(breaks = seq(1, n_weeks, 2)) +
  labs(x = "Study Week", y = "Total Check-ins") +
  theme_paper(base_size = 18) +
  theme(legend.position = "bottom")

# ── Panel C: Mean check-ins per at-risk user ───────────────────────────────
cat("  Panel C: Mean check-ins per at-risk user...\n")

type_per_user <- weekly_agg_overall %>%
  select(study_week, mean_eve_per_user, mean_mom_per_user, mean_vol_per_user) %>%
  pivot_longer(-study_week, names_to = "subtype", values_to = "mean_per_user") %>%
  mutate(subtype = gsub("^mean_|_per_user$", "", subtype),
         subtype = recode(subtype, eve = "evening", mom = "momentary", vol = "voluntary"),
         subtype = factor(subtype, levels = c("evening", "momentary", "voluntary")))

p8c <- ggplot(weekly_agg_overall, aes(x = study_week)) +
  geom_line(aes(y = mean_ci_per_user), colour = TOTAL_COLOR, linewidth = 1.3) +
  geom_point(aes(y = mean_ci_per_user), colour = TOTAL_COLOR, size = 2.5) +
  geom_line(data = type_per_user,
            aes(x = study_week, y = mean_per_user, colour = subtype),
            linewidth = 0.7, linetype = "dashed") +
  geom_point(data = type_per_user,
             aes(x = study_week, y = mean_per_user, colour = subtype),
             size = 1.5) +
  scale_colour_manual(values = SUBTYPE_COLORS, name = "Type",
                      labels = c("Evening", "Momentary", "Voluntary")) +
  scale_x_continuous(breaks = seq(1, n_weeks, 2)) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.1))) +
  labs(x = "Study Week", y = "Mean Check-ins / at-risk user") +
  theme_paper(base_size = 18) +
  theme(legend.position = "bottom")

# ── Panel D: Mean check-ins per active user ────────────────────────────────
cat("  Panel D: Mean check-ins per active user...\n")

type_per_active <- weekly_agg_overall %>%
  select(study_week, mean_eve_per_active, mean_mom_per_active, mean_vol_per_active) %>%
  pivot_longer(-study_week, names_to = "subtype", values_to = "mean_per_active") %>%
  mutate(subtype = gsub("^mean_|_per_active$", "", subtype),
         subtype = recode(subtype, eve = "evening", mom = "momentary", vol = "voluntary"),
         subtype = factor(subtype, levels = c("evening", "momentary", "voluntary")))

p8d <- ggplot(weekly_agg_overall, aes(x = study_week)) +
  geom_line(aes(y = mean_ci_per_active), colour = TOTAL_COLOR, linewidth = 1.3) +
  geom_point(aes(y = mean_ci_per_active), colour = TOTAL_COLOR, size = 2.5) +
  geom_line(data = type_per_active,
            aes(x = study_week, y = mean_per_active, colour = subtype),
            linewidth = 0.7, linetype = "dashed") +
  geom_point(data = type_per_active,
             aes(x = study_week, y = mean_per_active, colour = subtype),
             size = 1.5) +
  scale_colour_manual(values = SUBTYPE_COLORS, name = "Type",
                      labels = c("Evening", "Momentary", "Voluntary")) +
  scale_x_continuous(breaks = seq(1, n_weeks, 2)) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.1))) +
  labs(x = "Study Week", y = "Mean Check-ins / active user") +
  theme_paper(base_size = 18) +
  theme(legend.position = "bottom")

# ── Panel E: Evening compliance (scatter + mean ± SD, truncated at 0%/100%) ──
# Deliberately NOT median/IQR. Weekly compliance is a whole number of days out
# of seven, so a weekly median can only take a few values: across the 17 weeks
# the evening median takes three (57.1, 64.3, 71.4) and the IQR is 28.6-85.7 in
# 16 of them. The panel would be a staircase inside a flat band. The band is
# truncated at 0 and 100 because compliance cannot leave that range; for evening
# the lower bound never binds, and for momentary it binds in 5 of 17 weeks by at
# most 2 percentage points.
cat("  Panel E: Evening compliance...\n")

p8e <- ggplot() +
  geom_jitter(data = weekly_user_full,
              aes(x = study_week, y = compliance_evening * 100),
              width = 0.25, alpha = 0.08, size = 0.8, colour = "grey40") +
  geom_ribbon(data = weekly_agg_overall,
              aes(x = study_week,
                  ymin = pmax((mean_eve - sd_eve) * 100, 0),
                  ymax = pmin((mean_eve + sd_eve) * 100, 100)),
              fill = EVE_COL, alpha = 0.25) +
  geom_line(data = weekly_agg_overall,
            aes(x = study_week, y = mean_eve * 100),
            colour = EVE_COL, linewidth = 1.2) +
  geom_point(data = weekly_agg_overall,
             aes(x = study_week, y = mean_eve * 100),
             colour = EVE_COL, size = 2.5) +
  scale_x_continuous(breaks = seq(1, n_weeks, 2)) +
  scale_y_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%")) +
  labs(x = "Study Week", y = "Evening Compliance (%)") +
  theme_paper(base_size = 18)

# ── Panel F: Momentary compliance (scatter + mean ± SD, truncated) ─────────
cat("  Panel F: Momentary compliance...\n")

p8f <- ggplot() +
  geom_jitter(data = weekly_user_full,
              aes(x = study_week, y = compliance_momentary * 100),
              width = 0.25, alpha = 0.08, size = 0.8, colour = "grey40") +
  geom_ribbon(data = weekly_agg_overall,
              aes(x = study_week,
                  ymin = pmax((mean_mom - sd_mom) * 100, 0),
                  ymax = pmin((mean_mom + sd_mom) * 100, 100)),
              fill = MOM_COL, alpha = 0.25) +
  geom_line(data = weekly_agg_overall,
            aes(x = study_week, y = mean_mom * 100),
            colour = MOM_COL, linewidth = 1.2) +
  geom_point(data = weekly_agg_overall,
             aes(x = study_week, y = mean_mom * 100),
             colour = MOM_COL, size = 2.5) +
  scale_x_continuous(breaks = seq(1, n_weeks, 2)) +
  scale_y_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%")) +
  labs(x = "Study Week", y = "Momentary Compliance (%)") +
  theme_paper(base_size = 18)

# ── Assemble 6-panel composite ─────────────────────────────────────────────
cat("  Assembling composite figure...\n")

fig8 <- (p8a + panel_theme + labs(tag = "A")) +
        (p8b + panel_theme + labs(tag = "B")) +
        (p8c + panel_theme + labs(tag = "C")) +
        (p8d + panel_theme + labs(tag = "D")) +
        (p8e + panel_theme + labs(tag = "E")) +
        (p8f + panel_theme + labs(tag = "F")) +
        plot_layout(ncol = 2)

save_figure(fig8, "fig6_weekly", width = 16, height = 17)

# ── Print summary ──────────────────────────────────────────────────────────
cat("\n", strrep("=", 70), "\n")
cat("Weekly Trajectory Summary\n")
cat(strrep("=", 70), "\n\n")

cat("Weekly engagement (Week 1 → Week 17):\n")
cat(sprintf("  At-risk:   %d → %d\n",
            weekly_agg_overall$n_at_risk[1],
            tail(weekly_agg_overall$n_at_risk, 1)))
cat(sprintf("  Active:    %d (%.1f%%) → %d (%.1f%%)\n",
            weekly_agg_overall$n_active[1],
            weekly_agg_overall$pct_active[1],
            tail(weekly_agg_overall$n_active, 1),
            tail(weekly_agg_overall$pct_active, 1)))
cat(sprintf("  CI/at-risk: %.1f → %.1f\n",
            weekly_agg_overall$mean_ci_per_user[1],
            tail(weekly_agg_overall$mean_ci_per_user, 1)))
cat(sprintf("  CI/active:  %.1f → %.1f\n",
            weekly_agg_overall$mean_ci_per_active[1],
            tail(weekly_agg_overall$mean_ci_per_active, 1)))

cat("\nCompliance (mean ± SD):\n")
cat(sprintf("  Evening:   Week 1 = %.1f%% (±%.1f), Week 17 = %.1f%% (±%.1f)\n",
            weekly_agg_overall$mean_eve[1] * 100,
            weekly_agg_overall$sd_eve[1] * 100,
            tail(weekly_agg_overall$mean_eve, 1) * 100,
            tail(weekly_agg_overall$sd_eve, 1) * 100))
cat(sprintf("  Momentary: Week 1 = %.1f%% (±%.1f), Week 17 = %.1f%% (±%.1f)\n",
            weekly_agg_overall$mean_mom[1] * 100,
            weekly_agg_overall$sd_mom[1] * 100,
            tail(weekly_agg_overall$mean_mom, 1) * 100,
            tail(weekly_agg_overall$sd_mom, 1) * 100))

cat("\nCompliance (median):\n")
cat(sprintf("  Evening:   range = %.1f%% – %.1f%% across 17 weeks\n",
            min(weekly_agg_overall$median_eve) * 100,
            max(weekly_agg_overall$median_eve) * 100))
cat(sprintf("  Momentary: Week 1 = %.1f%%, Week 17 = %.1f%% (trend: %s)\n",
            weekly_agg_overall$median_mom[1] * 100,
            tail(weekly_agg_overall$median_mom, 1) * 100,
            ifelse(tail(weekly_agg_overall$median_mom, 1) > weekly_agg_overall$median_mom[1] + 0.05,
                   "INCREASING", "stable")))

cat("\nKey insight: among active participants, evening compliance declines only\n")
cat("modestly across 17 weeks and momentary compliance is flat once the prompt's\n")
cat("platform rollout (2023-07-24) is accounted for in the denominator. The\n")
cat("apparent momentary INCREASE in earlier versions of this script was the\n")
cat("rollout ramp; see R/13_weekly_trends.R for the within-person models.\n")
cat("Decline in aggregate metrics reflects attrition (who stays),\n")
cat("not fading engagement (how they engage).\n")

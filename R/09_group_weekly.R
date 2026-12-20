#!/usr/bin/env Rscript
# ============================================================================
# 09_group_weekly.R — Reproduce Paper 1 S3-Group Weekly Trajectories
# ============================================================================
# Recomputes the Healthy vs Pain weekly trajectory analysis directly from the
# public feasibility data in data/ and recreates the 6-panel composite figure
# equivalent to:
#   RAnalysis/output/paper1/figures/paper/p1_s3_trajectories_group_composite.png
#
# Panels:
#   A: At-risk + active users per week (faceted by group)
#   B: Check-ins by type (stacked bars; faceted by group)
#   C: Mean check-ins per at-risk user (lines by group)
#   D: Mean check-ins per active user (lines by group)
#   E: Evening compliance (scatter + mean ± SD)
#   F: Momentary compliance (scatter + mean ± SD)
#
# Outputs:
#   output/figures/sfig4_group_weekly.png/.pdf
#   output/tables/supplementary/weekly_group_compliance.csv
#   output/tables/supplementary/weekly_group_agg.csv
#   output/tables/supplementary/weekly_group_checkins_by_type.csv
# ============================================================================

source("R/00_setup.R")

cat("Reproducing S3-Group weekly trajectories from feasibility/data\n")
cat(strrep("-", 70), "\n\n")

# ── Parameters ─────────────────────────────────────────────────────────────
n_weeks <- N_WEEKS
days_in_week <- 7L

# See R/07_weekly.R: the momentary ("random") prompt was not fielded before this
# date, so days before it cannot count against a momentary compliance rate.
# This matters more here than anywhere else because pre-rollout enrolment is
# strongly confounded with group (Pain 95/173 vs Healthy 1/41).
# Calendar dates in the release are shifted by a random per-participant offset,
# so the momentary rollout cannot be located by comparing to a real date. The
# participant's position relative to it is published instead, as the study day
# momentary_start_day, which is what this calculation actually needs.

participants <- participants %>%
  mutate(
    pain_group_broad = factor(pain_group_broad, levels = c("Healthy", "Pain"))
  )

responses <- responses %>%
  filter(participant_id %in% participants$participant_id) %>%
  mutate(date = as.Date(created_at))

enr_dates <- participants %>%
  select(participant_id, enroll_date, pain_group_broad, momentary_start_day)

cat(sprintf("Participants: %d\n", nrow(participants)))
cat(sprintf("Responses: %s\n\n", format(nrow(responses), big.mark = ",")))

# ── Per-user weekly trajectories from raw data ────────────────────────────
resp_weekly <- responses %>%
  left_join(enr_dates, by = "participant_id") %>%
  mutate(
    study_day = as.integer(date - enroll_date) + 1L,
    study_week = pmin(ceiling(study_day / days_in_week), n_weeks)
  ) %>%
  filter(study_week >= 1L, study_day >= 1L, study_day <= n_weeks * days_in_week)

weekly_user <- resp_weekly %>%
  group_by(participant_id, pain_group_broad, study_week) %>%
  summarise(
    n_checkins = n(),
    n_evening = sum(subtype == "evening", na.rm = TRUE),
    n_momentary = sum(subtype == "random", na.rm = TRUE),
    n_voluntary = sum(subtype == "quick", na.rm = TRUE),
    days_evening = n_distinct(date[subtype == "evening"]),
    days_random = n_distinct(date[subtype == "random"]),
    days_both = length(intersect(unique(date[subtype == "evening"]),
                                 unique(date[subtype == "random"]))),
    .groups = "drop"
  ) %>%
  mutate(
    compliance_evening = pmin(days_evening / days_in_week, 1),
    compliance_momentary = pmin(days_random / days_in_week, 1),
    # See the note in R/07_weekly.R: this is the same-day CONJUNCTION, not the
    # mean composite that R/03 and R/08 call `compliance_prompted`.
    conjunction_compliance = pmin(days_both / days_in_week, 1),
    composite_compliance   = pmin((days_evening + days_random) / (2 * days_in_week), 1)
  )

last_day_user <- resp_weekly %>%
  group_by(participant_id) %>%
  summarise(last_study_day = max(study_day, na.rm = TRUE), .groups = "drop")

full_grid <- expand.grid(
  participant_id = participants$participant_id,
  study_week = seq_len(n_weeks),
  KEEP.OUT.ATTRS = FALSE
) %>%
  as_tibble() %>%
  left_join(participants %>% select(participant_id, pain_group_broad), by = "participant_id") %>%
  left_join(last_day_user, by = "participant_id") %>%
  left_join(participants %>% select(participant_id, enroll_date, momentary_start_day),
            by = "participant_id") %>%
  mutate(week_start_day = (study_week - 1L) * days_in_week + 1L,
         week_end_day   = study_week * days_in_week) %>%
  filter(!is.na(last_study_day), week_start_day <= last_study_day) %>%
  mutate(first_mom_day  = momentary_start_day,
         mom_days_avail = pmax(0L, week_end_day -
                                   pmax(week_start_day, first_mom_day) + 1L)) %>%
  select(-week_start_day, -week_end_day, -last_study_day, -enroll_date,
         -first_mom_day, -momentary_start_day)

weekly_user_full <- full_grid %>%
  left_join(weekly_user,
            by = c("participant_id", "pain_group_broad", "study_week")) %>%
  mutate(
    n_checkins = replace_na(n_checkins, 0L),
    n_evening = replace_na(n_evening, 0L),
    n_momentary = replace_na(n_momentary, 0L),
    n_voluntary = replace_na(n_voluntary, 0L),
    days_evening = replace_na(days_evening, 0L),
    days_random = replace_na(days_random, 0L),
    days_both = replace_na(days_both, 0L),
    compliance_evening = replace_na(compliance_evening, 0),
    compliance_momentary = replace_na(compliance_momentary, 0),
    conjunction_compliance = replace_na(conjunction_compliance, 0),
    composite_compliance   = replace_na(composite_compliance, 0)
  ) %>%
  # Momentary-dependent rates use the days the momentary prompt was actually
  # delivered; NA where it was never fielded that week (undefined, not zero).
  mutate(
    compliance_momentary = if_else(mom_days_avail > 0L,
                              pmin(days_random / mom_days_avail, 1), NA_real_),
    conjunction_compliance = if_else(mom_days_avail > 0L,
                              pmin(days_both / mom_days_avail, 1), NA_real_),
    composite_compliance = if_else(mom_days_avail > 0L,
                              0.5 * pmin(days_evening / days_in_week, 1) +
                              0.5 * pmin(days_random  / mom_days_avail, 1), NA_real_)
  )

dir.create(file.path(TABLE_DIR, "supplementary"), showWarnings = FALSE, recursive = TRUE)
write_csv(weekly_user_full,
          file.path(TABLE_DIR, "supplementary", "weekly_group_compliance.csv"))
cat(sprintf("  ✓ supplementary/weekly_group_compliance.csv (%d rows)\n",
            nrow(weekly_user_full)))

# ── Group-week aggregates used by the S3 group composite ──────────────────
weekly_agg <- weekly_user_full %>%
  group_by(pain_group_broad, study_week) %>%
  summarise(
    n_at_risk = n(),
    n_mom_avail = sum(mom_days_avail > 0L),
    n_active = sum(n_checkins > 0),
    total_checkins = sum(n_checkins),
    total_evening = sum(n_evening),
    total_momentary = sum(n_momentary),
    total_voluntary = sum(n_voluntary),
    mean_ci_per_user = mean(n_checkins),
    mean_ci_per_active = sum(n_checkins) / pmax(sum(n_checkins > 0), 1),
    mean_eve_per_user = sum(n_evening)   / n(),
    mean_mom_per_user = sum(n_momentary) / n(),
    mean_vol_per_user = sum(n_voluntary) / n(),
    mean_eve_per_active = sum(n_evening)   / pmax(sum(n_evening   > 0), 1),
    mean_mom_per_active = sum(n_momentary) / pmax(sum(n_momentary > 0), 1),
    mean_vol_per_active = sum(n_voluntary) / pmax(sum(n_voluntary > 0), 1),
    mean_eve = mean(compliance_evening, na.rm = TRUE),
    sd_eve = sd(compliance_evening, na.rm = TRUE),
    median_eve = median(compliance_evening, na.rm = TRUE),
    q25_eve = quantile(compliance_evening, 0.25, na.rm = TRUE),
    q75_eve = quantile(compliance_evening, 0.75, na.rm = TRUE),
    mean_mom = mean(compliance_momentary, na.rm = TRUE),
    sd_mom = sd(compliance_momentary, na.rm = TRUE),
    median_mom = median(compliance_momentary, na.rm = TRUE),
    q25_mom = quantile(compliance_momentary, 0.25, na.rm = TRUE),
    q75_mom = quantile(compliance_momentary, 0.75, na.rm = TRUE),
    mean_conjunction = mean(conjunction_compliance, na.rm = TRUE),
    sd_conjunction   = sd(conjunction_compliance, na.rm = TRUE),
    mean_composite   = mean(composite_compliance, na.rm = TRUE),
    sd_composite     = sd(composite_compliance, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    pain_group_broad = factor(pain_group_broad, levels = c("Healthy", "Pain"))
  )

write_csv(weekly_agg,
          file.path(TABLE_DIR, "supplementary", "weekly_group_agg.csv"))
cat(sprintf("  ✓ supplementary/weekly_group_agg.csv (%d rows)\n", nrow(weekly_agg)))

type_by_group <- weekly_agg %>%
  select(pain_group_broad, study_week, total_evening, total_momentary, total_voluntary) %>%
  pivot_longer(cols = starts_with("total_"),
               names_to = "subtype", values_to = "count") %>%
  mutate(
    subtype = gsub("^total_", "", subtype),
    subtype = factor(subtype, levels = c("evening", "momentary", "voluntary"))
  )

write_csv(type_by_group,
          file.path(TABLE_DIR, "supplementary", "weekly_group_checkins_by_type.csv"))
cat(sprintf("  ✓ supplementary/weekly_group_checkins_by_type.csv (%d rows)\n",
            nrow(type_by_group)))

# ── Figure styling ────────────────────────────────────────────────────────
SUBTYPE_COLORS <- c(
  evening = unname(CHECKIN_TYPE_COLORS["Evening"]),
  momentary = unname(CHECKIN_TYPE_COLORS["Momentary"]),
  voluntary = unname(CHECKIN_TYPE_COLORS["Voluntary"])
)

# Local override so Healthy is rendered green in panels C–F
GROUP_COLORS <- c(
  "Healthy" = "#59A14F",
  "Pain"    = "#B2182B"
)

panel_theme_comp <- theme_paper(base_size = 18) +
  theme(
    plot.title = element_blank(),
    plot.tag = element_text(size = 20, face = "bold")
  )

# ── Panel A: At-risk + active users per week (faceted by group) ───────────
p10a <- ggplot(weekly_agg, aes(x = study_week)) +
  geom_col(aes(y = n_at_risk), fill = NEUTRAL_GREY_COLOR, alpha = 0.5, width = 0.8) +
  geom_col(aes(y = n_active), fill = NEUTRAL_BAR_COLOR, alpha = 0.8, width = 0.8) +
  # Seventeen weekly bars in a narrow facet cannot carry two labels each: at
  # full density the numbers run into their neighbours and three-digit counts
  # get clipped. Labels are therefore drawn on alternate weeks only, matching
  # the x-axis breaks, which halves the density and leaves both legible. The
  # at-risk count sits above the bar, the active count inside it in white.
  # One label per bar, on alternate weeks. Two labels do not fit: these facets
  # are half the width of the equivalent single panel in Figure 6, and n_active
  # runs so close to n_at_risk that an in-bar label collides with the one above
  # it and clips. The label gives both counts as "at-risk/active"; the grey and
  # blue bar tops show the same two quantities against the axis.
  geom_text(data = ~ dplyr::filter(.x, study_week %% 2 == 1),
            aes(y = n_at_risk, label = paste0(n_at_risk, "/", n_active)),
            vjust = -0.6, size = 2.6, colour = "grey30", fontface = "bold") +
  facet_wrap(~ pain_group_broad, nrow = 1, scales = "free_y") +
  scale_x_continuous(breaks = seq(1, n_weeks, 2)) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.16))) +
  labs(x = "Study Week", y = "Participants (at-risk / active)") +
  theme_paper(base_size = 18)

# ── Panel B: Check-ins by type (stacked bars; faceted by group) ───────────
p10b <- ggplot(type_by_group, aes(x = study_week, y = count, fill = subtype)) +
  geom_col(position = "stack", alpha = 0.85) +
  facet_wrap(~ pain_group_broad, nrow = 1, scales = "free_y") +
  scale_fill_manual(values = SUBTYPE_COLORS, name = "Type",
                    labels = c("Evening", "Momentary", "Voluntary")) +
  scale_x_continuous(breaks = seq(1, n_weeks, 2)) +
  labs(x = "Study Week", y = "Total Check-ins") +
  theme_paper(base_size = 18) +
  theme(legend.position = "bottom")

# ── Panel C: Mean check-ins per at-risk user ──────────────────────────────
type_per_user_long <- weekly_agg %>%
  select(pain_group_broad, study_week,
         mean_eve_per_user, mean_mom_per_user, mean_vol_per_user) %>%
  pivot_longer(cols = starts_with("mean_"),
               names_to = "subtype", values_to = "mean_per_user") %>%
  mutate(subtype = recode(gsub("^mean_|_per_user$", "", subtype),
                          eve = "evening", mom = "momentary", vol = "voluntary"),
         subtype = factor(subtype, levels = c("evening", "momentary", "voluntary")))

p10c <- ggplot(weekly_agg,
               aes(x = study_week, y = mean_ci_per_user,
                   colour = pain_group_broad)) +
  geom_line(data = type_per_user_long,
            aes(x = study_week, y = mean_per_user,
                colour = pain_group_broad, linetype = subtype),
            linewidth = 0.6, alpha = 0.7) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2) +
  scale_colour_manual(values = GROUP_COLORS, name = "Group") +
  scale_linetype_manual(values = c(evening = "dashed", momentary = "dotted",
                                   voluntary = "dotdash"),
                        name = "Type",
                        labels = c("Evening", "Momentary", "Voluntary")) +
  scale_x_continuous(breaks = seq(1, n_weeks, 2)) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.1))) +
  labs(x = "Study Week", y = "Mean Check-ins / at-risk user") +
  theme_paper(base_size = 18) +
  theme(legend.box = "vertical", legend.spacing.y = unit(2, "pt"))

# ── Panel D: Mean check-ins per active user ───────────────────────────────
type_per_active_long <- weekly_agg %>%
  select(pain_group_broad, study_week,
         mean_eve_per_active, mean_mom_per_active, mean_vol_per_active) %>%
  pivot_longer(cols = starts_with("mean_"),
               names_to = "subtype", values_to = "mean_per_active") %>%
  mutate(subtype = recode(gsub("^mean_|_per_active$", "", subtype),
                          eve = "evening", mom = "momentary", vol = "voluntary"),
         subtype = factor(subtype, levels = c("evening", "momentary", "voluntary")))

p10d <- ggplot(weekly_agg,
               aes(x = study_week, y = mean_ci_per_active,
                   colour = pain_group_broad)) +
  geom_line(data = type_per_active_long,
            aes(x = study_week, y = mean_per_active,
                colour = pain_group_broad, linetype = subtype),
            linewidth = 0.6, alpha = 0.7) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2) +
  scale_colour_manual(values = GROUP_COLORS, name = "Group") +
  scale_linetype_manual(values = c(evening = "dashed", momentary = "dotted",
                                   voluntary = "dotdash"),
                        name = "Type",
                        labels = c("Evening", "Momentary", "Voluntary")) +
  scale_x_continuous(breaks = seq(1, n_weeks, 2)) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.1))) +
  labs(x = "Study Week", y = "Mean Check-ins / active user") +
  theme_paper(base_size = 18) +
  theme(legend.box = "vertical", legend.spacing.y = unit(2, "pt"))

# ── Panel E: Evening compliance scatter + mean ± SD ───────────────────────
p10e <- ggplot() +
  geom_jitter(data = weekly_user_full,
              aes(x = study_week, y = compliance_evening * 100),
              width = 0.25, alpha = 0.08, size = 0.8, colour = "grey40") +
  geom_ribbon(data = weekly_agg,
              aes(x = study_week,
                  ymin = pmax((mean_eve - sd_eve) * 100, 0),
                  ymax = pmin((mean_eve + sd_eve) * 100, 100),
                  fill = pain_group_broad),
              alpha = 0.2) +
  geom_line(data = weekly_agg,
            aes(x = study_week, y = mean_eve * 100,
                colour = pain_group_broad),
            linewidth = 1.2) +
  geom_point(data = weekly_agg,
             aes(x = study_week, y = mean_eve * 100,
                 colour = pain_group_broad),
             size = 2) +
  scale_colour_manual(values = GROUP_COLORS, name = "Group") +
  scale_fill_manual(values = GROUP_COLORS, guide = "none") +
  scale_x_continuous(breaks = seq(1, n_weeks, 2)) +
  scale_y_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%")) +
  labs(x = "Study Week", y = "Evening Compliance (%)") +
  theme_paper(base_size = 18)

# ── Panel F: Momentary compliance scatter + mean ± SD ─────────────────────
p10f <- ggplot() +
  geom_jitter(data = weekly_user_full,
              aes(x = study_week, y = compliance_momentary * 100),
              width = 0.25, alpha = 0.08, size = 0.8, colour = "grey40") +
  geom_ribbon(data = weekly_agg,
              aes(x = study_week,
                  ymin = pmax((mean_mom - sd_mom) * 100, 0),
                  ymax = pmin((mean_mom + sd_mom) * 100, 100),
                  fill = pain_group_broad),
              alpha = 0.2) +
  geom_line(data = weekly_agg,
            aes(x = study_week, y = mean_mom * 100,
                colour = pain_group_broad),
            linewidth = 1.2) +
  geom_point(data = weekly_agg,
             aes(x = study_week, y = mean_mom * 100,
                 colour = pain_group_broad),
             size = 2) +
  scale_colour_manual(values = GROUP_COLORS, name = "Group") +
  scale_fill_manual(values = GROUP_COLORS, guide = "none") +
  scale_x_continuous(breaks = seq(1, n_weeks, 2)) +
  scale_y_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%")) +
  labs(x = "Study Week", y = "Momentary Compliance (%)") +
  theme_paper(base_size = 18)

# ── Assemble composite ─────────────────────────────────────────────────────
fig10 <- (p10a + panel_theme_comp + labs(tag = "A")) +
  (p10b + panel_theme_comp + labs(tag = "B")) +
  (p10c + panel_theme_comp + theme(legend.box = "vertical",
                                   legend.spacing.y = unit(2, "pt")) +
     labs(tag = "C")) +
  (p10d + panel_theme_comp + theme(legend.box = "vertical",
                                   legend.spacing.y = unit(2, "pt")) +
     labs(tag = "D")) +
  (p10e + panel_theme_comp + labs(tag = "E")) +
  (p10f + panel_theme_comp + labs(tag = "F")) +
  plot_layout(ncol = 2) &
  theme(legend.position = "bottom")

save_figure(fig10, "sfig4_group_weekly", width = 16, height = 17)

# ── Print summary ──────────────────────────────────────────────────────────
healthy_summary <- weekly_agg %>% filter(pain_group_broad == "Healthy")
pain_summary <- weekly_agg %>% filter(pain_group_broad == "Pain")

cat("\nWeekly Group Trajectory Summary:\n")
cat(sprintf("  Healthy Week 1→17 at-risk: %d → %d\n",
            healthy_summary$n_at_risk[1], tail(healthy_summary$n_at_risk, 1)))
cat(sprintf("  Pain Week 1→17 at-risk: %d → %d\n",
            pain_summary$n_at_risk[1], tail(pain_summary$n_at_risk, 1)))
cat(sprintf("  Healthy evening compliance Week 1→17: %.1f%% → %.1f%%\n",
            healthy_summary$mean_eve[1] * 100, tail(healthy_summary$mean_eve, 1) * 100))
cat(sprintf("  Pain evening compliance Week 1→17: %.1f%% → %.1f%%\n",
            pain_summary$mean_eve[1] * 100, tail(pain_summary$mean_eve, 1) * 100))

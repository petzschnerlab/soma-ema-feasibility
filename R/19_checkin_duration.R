#!/usr/bin/env Rscript
# ============================================================================
# 19_checkin_duration.R — Supplementary Figure 5 and Supplementary Results 5
# ============================================================================
# Check-in duration over the four-month window: does responding get careless?
#
# Outputs:
#   output/figures/sfig5_checkin_duration.png/.pdf     (S-Figure 5)
#   output/tables/supplementary/duration_results.csv   (every S-Results 5 value)
#   output/tables/supplementary/duration_weekly.csv    (the plotted series)
#
# If a number appears in Supplementary Results 5, this script prints it and
# writes it to duration_results.csv, so the supplement has a single
# reproducible source.
#
# DATA
#   Reads data/p1_paradata.csv only. Response times are not in the app's
#   standard export (createdAt == updatedAt in every record); they come from
#   the raw application logs, where each response carries a `timeline` array of
#   screen-load events with their own timestamps. Duration is measured from the
#   first screen load to submission. See data/README.md for the
#   extraction happens inside the internal pipeline and is not part of this
#   repository. See data/README.md for the column definitions.
#
#   pain_reported is a binary flag for whether the conditional pain follow-up
#   items displayed. Per-check-in symptom ratings are not part of this release,
#   so the branching analysis in section 6 uses presence, not severity.
#
# This script runs from a public clone. It is part of run_all_analysis.sh.
# ============================================================================

source("R/00_setup.R")
suppressPackageStartupMessages({ library(lme4); library(lmerTest) })

PARADATA <- file.path(DATA_DIR, "p1_paradata.csv")
SUPP_DIR <- file.path(TABLE_DIR, "supplementary")
dir.create(SUPP_DIR, showWarnings = FALSE, recursive = TRUE)

MAX_PLAUSIBLE_S <- 3600   # above this the application was left open
FAST_THRESHOLD  <- 10     # "implausibly fast" floor used in the supplement
HUE             <- "#2166AC"  # one measure shown at four quantiles

res <- list()
add <- function(quantity, value, detail = "") {
  res[[length(res) + 1]] <<- tibble(quantity = quantity,
                                    value = as.character(value), detail = detail)
}

pd <- readr::read_csv(PARADATA, show_col_types = FALSE)

cat(strrep("=", 70), "\nCHECK-IN DURATION (S-Figure 5, S-Results 5)\n",
    strrep("=", 70), "\n\n", sep = "")

# ── 1. Coverage ───────────────────────────────────────────────────────────
# Every paradata row is a check-in that also appears in p1_responses.csv, so
# coverage is the share of published in-window check-ins carrying a timeline.
inwin <- responses %>% filter(study_day >= 1, study_day <= STUDY_WINDOW)
cat(sprintf("Coverage: %s of %s in-window responses (%.1f%%), %d of %d participants\n",
            format(nrow(pd), big.mark = ","), format(nrow(inwin), big.mark = ","),
            100 * nrow(pd) / nrow(inwin),
            n_distinct(pd$participant_id), n_distinct(inwin$participant_id)))
add("responses covered", nrow(pd), sprintf("of %d in-window", nrow(inwin)))
add("coverage pct", sprintf("%.1f%%", 100 * nrow(pd) / nrow(inwin)))
add("participants covered", n_distinct(pd$participant_id),
    sprintf("of %d", n_distinct(inwin$participant_id)))

if (n_distinct(pd$participant_id) == n_distinct(inwin$participant_id)) {
  cat("\nCoverage selection: none to test -- every participant is covered.\n")
  add("coverage selection", "not applicable", "all participants covered")
} else {
  # Kept so a partial re-export would still be caught: compare enrolment and
  # engagement between covered and uncovered participants.
  cov_ids <- unique(pd$participant_id)
  pcmp <- participants %>%
    mutate(covered = participant_id %in% cov_ids,
           enroll_date = as.Date(enroll_date)) %>%
    group_by(covered) %>%
    summarise(n = n(), median_enroll = median(enroll_date),
              median_checkins = median(n_checkins), .groups = "drop")
  cat("\nIs coverage selected on behaviour? (expect: enrolment date, not engagement)\n")
  print(as.data.frame(pcmp), row.names = FALSE)
  add("median enrolment, covered",   as.character(pcmp$median_enroll[pcmp$covered]))
  add("median enrolment, uncovered", as.character(pcmp$median_enroll[!pcmp$covered]))
}

# ── 2. Analysis sample ────────────────────────────────────────────────────
d <- pd %>%
  inner_join(participants %>% select(participant_id, enroll_date),
             by = "participant_id") %>%
  mutate(study_day = as.integer(as.Date(created_at) - as.Date(enroll_date)) + 1L) %>%
  filter(study_day >= 1, study_day <= N_WEEKS * 7)

# Exclusions are reported BOTH across all check-in types and for the evening
# subset alone. The duration trend analysis uses evening check-ins only, so
# quoting the all-type counts beside an evening-only result overstates how much
# was dropped from the analysed sample.
n_neg  <- sum(d$duration_s < 0)
n_zero <- sum(d$duration_s == 0)
n_long <- sum(d$duration_s > MAX_PLAUSIBLE_S)
.eve_raw  <- d %>% filter(subtype == "evening")
n_neg_eve  <- sum(.eve_raw$duration_s < 0)
n_zero_eve <- sum(.eve_raw$duration_s == 0)
n_long_eve <- sum(.eve_raw$duration_s > MAX_PLAUSIBLE_S)

d <- d %>%
  filter(duration_s > 0, duration_s <= MAX_PLAUSIBLE_S) %>%
  mutate(week = pmin(ceiling(study_day / 7), N_WEEKS),
         participant = factor(participant_id))

cat(sprintf("\nExcluded, all check-in types: %d negative (clock error), %d exactly zero, %d >%ds (left open)\n",
            n_neg, n_zero, n_long, MAX_PLAUSIBLE_S))
cat(sprintf("Excluded, evening only:       %d negative, %d exactly zero, %d >%ds\n",
            n_neg_eve, n_zero_eve, n_long_eve, MAX_PLAUSIBLE_S))
add("excluded negative, all types", n_neg)
add("excluded over 1h, all types", n_long)
add("excluded negative, evening", n_neg_eve, "the duration analysis uses evening check-ins only")
add("excluded over 1h, evening", n_long_eve, "the duration analysis uses evening check-ins only")
if (n_zero > 0)
  add("excluded exactly zero", n_zero, "all types")

cat("\nMedian duration by check-in type (s):\n")
bytype <- d %>% group_by(subtype) %>%
  summarise(n = n(), median_s = round(median(duration_s), 1),
            q25 = round(quantile(duration_s, .25), 1),
            q75 = round(quantile(duration_s, .75), 1), .groups = "drop")
print(as.data.frame(bytype), row.names = FALSE)
for (i in seq_len(nrow(bytype)))
  add(paste0("median duration, ", bytype$subtype[i]), bytype$median_s[i], "seconds")

eve <- d %>% filter(subtype == "evening")
cat(sprintf("\nEvening analysis sample: %s check-ins, %d participants\n",
            format(nrow(eve), big.mark = ","), n_distinct(eve$participant_id)))
add("evening check-ins analysed", nrow(eve))
add("evening participants", n_distinct(eve$participant_id))

# ── 3. Trend, plateau ─────────────────────────────────────────────────────
pct <- function(e) 100 * (exp(e) - 1)
fit <- function(dd, lab, quiet = FALSE) {
  m <- suppressWarnings(lmer(log(duration_s) ~ week + (week | participant), dd,
                             control = lmerControl(calc.derivs = FALSE)))
  s <- summary(m)$coefficients; e <- s["week", "Estimate"]
  if (!quiet) cat(sprintf("  %-38s %+.2f%%/week  p=%-11.3g (n=%d)\n", lab, pct(e),
                          s["week", "Pr(>|t|)"], n_distinct(dd$participant_id)))
  add(lab, sprintf("%+.2f%%/week", pct(e)),
      sprintf("p=%.3g, n=%d participants", s["week", "Pr(>|t|)"],
              n_distinct(dd$participant_id)))
  invisible(m)
}
cat("\nWithin-person trend in log duration:\n")
m_all <- fit(eve, "trend, all weeks")
fit(eve %>% filter(week <= 8), "trend, weeks 1-8")
fit(eve %>% filter(week >= 9), "trend, weeks 9-17")

m_log <- suppressWarnings(lmer(log(duration_s) ~ log(week) + (week | participant), eve,
                               control = lmerControl(calc.derivs = FALSE)))
m_q   <- suppressWarnings(lmer(log(duration_s) ~ week + I(week^2) + (week | participant), eve,
                               control = lmerControl(calc.derivs = FALSE)))
sq <- summary(m_q)$coefficients
cat(sprintf("  AIC linear %.1f vs log(week) %.1f -> %s fits better\n",
            AIC(m_all), AIC(m_log), ifelse(AIC(m_log) < AIC(m_all), "log (plateau)", "linear")))
cat(sprintf("  quadratic term %+.5f p=%.3g (positive = decelerating)\n",
            sq["I(week^2)", "Estimate"], sq["I(week^2)", "Pr(>|t|)"]))
add("AIC linear", round(AIC(m_all), 1)); add("AIC log(week)", round(AIC(m_log), 1))
add("quadratic term", sprintf("%+.5f", sq["I(week^2)", "Estimate"]),
    sprintf("p=%.3g", sq["I(week^2)", "Pr(>|t|)"]))

wk <- eve %>% group_by(week) %>%
  summarise(n = n(), n_ppl = n_distinct(participant_id),
            median_s = round(median(duration_s), 1),
            q25 = round(quantile(duration_s, .25), 1),
            q75 = round(quantile(duration_s, .75), 1),
            p10 = round(quantile(duration_s, .10), 1),
            pct_under_fast = round(100 * mean(duration_s < FAST_THRESHOLD), 2),
            .groups = "drop")
add("median duration week 1", wk$median_s[wk$week == 1], "seconds")
add("median duration week 17", wk$median_s[wk$week == N_WEEKS], "seconds")
add("25th pct week 17", wk$q25[wk$week == N_WEEKS], "seconds")

# ── 4. Composition: is the plateau an artefact of who stays? ──────────────
cat("\nComposition check:\n")
wks <- eve %>% group_by(participant_id) %>%
  summarise(k = n_distinct(week), .groups = "drop")
for (K in c(8, 12, 16))
  fit(eve %>% filter(participant_id %in% wks$participant_id[wks$k >= K]),
      sprintf("trend, present >=%d of 17 weeks", K))
mu <- eve %>% group_by(participant_id) %>% mutate(wbar = mean(week)) %>% ungroup()
mm <- suppressWarnings(lmer(log(duration_s) ~ week + wbar + (week | participant), mu,
                            control = lmerControl(calc.derivs = FALSE)))
sm <- summary(mm)$coefficients
cat(sprintf("  %-38s within %+.2f%%/wk (p=%.3g) | between %+.2f%%/wk (p=%.3g)\n",
            "Mundlak decomposition", pct(sm["week", "Estimate"]), sm["week", "Pr(>|t|)"],
            pct(sm["wbar", "Estimate"]), sm["wbar", "Pr(>|t|)"]))
add("Mundlak within-person", sprintf("%+.2f%%/week", pct(sm["week", "Estimate"])),
    sprintf("p=%.3g", sm["week", "Pr(>|t|)"]))
add("Mundlak between-person", sprintf("%+.2f%%/week", pct(sm["wbar", "Estimate"])),
    sprintf("p=%.3g", sm["wbar", "Pr(>|t|)"]))

bal <- eve %>% filter(participant_id %in% wks$participant_id[wks$k >= 16])
fit(bal %>% filter(week <= 8), "balanced >=16wk, weeks 1-8")
fit(bal %>% filter(week >= 9), "balanced >=16wk, weeks 9-17")
add("balanced median week 1", round(median(bal$duration_s[bal$week == 1])), "seconds")
add("balanced median week 17", round(median(bal$duration_s[bal$week == N_WEEKS])), "seconds")

# ── 5. Speed floor ────────────────────────────────────────────────────────
cat(sprintf("\nSpeed floor:\n  evening check-ins under %ds: %d of %s (max in any week %.2f%%)\n",
            FAST_THRESHOLD, sum(eve$duration_s < FAST_THRESHOLD),
            format(nrow(eve), big.mark = ","), max(wk$pct_under_fast)))
cat(sprintf("  fastest 1%%: %.1f s | single fastest check-in: %.1f s\n",
            quantile(eve$duration_s, .01), min(eve$duration_s)))
add("evening check-ins under 10s", sum(eve$duration_s < FAST_THRESHOLD),
    "across all 17 weeks")
add("fastest 1 pct", sprintf("%.1f", quantile(eve$duration_s, .01)), "seconds")
add("single fastest check-in", sprintf("%.1f", min(eve$duration_s)), "seconds")

# ── 6. Conditional display (branching) ────────────────────────────────────
# The pain follow-up items display only when the rating is above zero, so
# check-ins that report no pain are mechanically shorter. pain_reported marks
# which branch was taken. The effect is estimated with a mixed model, not a
# two-sample test: check-ins are nested within participants.
cat("\nConditional display of the pain follow-up items:\n")
ez <- eve %>% filter(!is.na(pain_reported))
bz <- ez %>% group_by(pain_reported) %>%
  summarise(n = n(), median_s = round(median(duration_s), 1), .groups = "drop")
cat(sprintf("  pain = 0 (items skipped): %.1f s (n=%d) | pain > 0: %.1f s (n=%d)\n",
            bz$median_s[bz$pain_reported == 0], bz$n[bz$pain_reported == 0],
            bz$median_s[bz$pain_reported == 1], bz$n[bz$pain_reported == 1]))
mb <- suppressWarnings(lmer(log(duration_s) ~ week + pain_reported + (week | participant),
                            ez, control = lmerControl(calc.derivs = FALSE)))
sb <- summary(mb)$coefficients
cat(sprintf("  pain>0 adds %+.1f%% (p=%.3g) | trend adjusted for it: %+.2f%%/week (p=%.3g)\n",
            pct(sb["pain_reported", "Estimate"]), sb["pain_reported", "Pr(>|t|)"],
            pct(sb["week", "Estimate"]), sb["week", "Pr(>|t|)"]))
add("median duration, pain = 0", bz$median_s[bz$pain_reported == 0], "seconds")
add("median duration, pain > 0", bz$median_s[bz$pain_reported == 1], "seconds")
add("effect of pain>0 on duration",
    sprintf("%+.1f%%", pct(sb["pain_reported", "Estimate"])),
    sprintf("mixed model, p=%.3g", sb["pain_reported", "Pr(>|t|)"]))
add("trend adjusted for branching", sprintf("%+.2f%%/week", pct(sb["week", "Estimate"])),
    sprintf("p=%.3g", sb["week", "Pr(>|t|)"]))

# ── 7. Supplementary Figure 5 ─────────────────────────────────────────────
cat("\nBuilding Supplementary Figure 5...\n")
cat(sprintf("  %s evening check-ins, %d participants\n",
            format(nrow(eve), big.mark = ","), n_distinct(eve$participant_id)))

# End-of-line labels track the final week's own values so they stay aligned
# whenever the data changes.
l17 <- wk %>% filter(week == N_WEEKS)
end_labs <- tibble::tibble(
  y     = c(l17$q75, l17$median_s, l17$q25, l17$p10),
  label = c("75th pct", "median", "25th pct", "10th pct"),
  face  = c("plain", "bold", "plain", "plain"),
  sz    = c(3.8, 4.1, 3.8, 3.8))

p_dur <- ggplot(wk, aes(week)) +
  annotate("rect", xmin = 0.5, xmax = 18.6, ymin = 0, ymax = FAST_THRESHOLD,
           fill = ACCENT_COLOR, alpha = 0.10) +
  annotate("text", x = 9.5, y = FAST_THRESHOLD / 2,
           label = sprintf("<%d s: no check-in in any week", FAST_THRESHOLD),
           colour = ACCENT_COLOR, size = 3.7, fontface = "bold") +
  geom_ribbon(aes(ymin = q25, ymax = q75), fill = HUE, alpha = 0.18) +
  geom_line(aes(y = q75), colour = HUE, alpha = 0.5, linewidth = 0.5) +
  geom_line(aes(y = q25), colour = HUE, alpha = 0.5, linewidth = 0.5) +
  geom_line(aes(y = p10), colour = HUE, linetype = "22", linewidth = 0.7) +
  geom_line(aes(y = median_s), colour = HUE, linewidth = 1.3) +
  geom_point(aes(y = median_s), colour = HUE, size = 2.5) +
  geom_text(data = end_labs, aes(x = N_WEEKS + 0.35, y = y, label = label),
            hjust = 0, colour = HUE, fontface = end_labs$face, size = end_labs$sz,
            inherit.aes = FALSE) +
  scale_x_continuous(breaks = c(1, 4, 8, 12, 17), limits = c(0.5, 20.6)) +
  scale_y_continuous(breaks = seq(0, 250, 50), limits = c(0, 245),
                     expand = expansion(mult = c(0, 0.02))) +
  labs(x = "Study week", y = "Evening check-in duration (seconds)") +
  theme_paper() +
  theme(legend.position = "none",
        panel.grid.major.y = element_line(colour = "grey92", linewidth = 0.4))

save_figure(p_dur, "sfig5_checkin_duration", width = 9.5, height = 5.9)

# ── Write tables ──────────────────────────────────────────────────────────
out <- bind_rows(res)
readr::write_csv(out, file.path(SUPP_DIR, "duration_results.csv"))
readr::write_csv(wk,  file.path(SUPP_DIR, "duration_weekly.csv"))
cat(sprintf("\n  ✓ supplementary/duration_results.csv (%d quantities)\n", nrow(out)))
cat("  ✓ supplementary/duration_weekly.csv\n")

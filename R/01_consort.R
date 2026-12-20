#!/usr/bin/env Rscript
# ============================================================================
# 01_consort.R — Figure 1: CONSORT Flow Diagram
# ============================================================================
# Generates the CONSORT participant flow diagram showing progression from
# screening through final analytic sample.
#
# Output:
#   output/figures/fig1_consort.png/.pdf
# ============================================================================

source("R/00_setup.R")

cat("Figure 1: CONSORT Flow Diagram\n")
cat(strrep("-", 40), "\n\n")

# ── Prepare flow data ──────────────────────────────────────────────────────
# `kind` separates the three box types the published Figure 1 shows:
#   stage     — a box in the main vertical flow
#   exclusion — an attrition arm branching to the right
#   note      — an annotation on the analytic sample; NOT an exclusion. The 27
#               who formally withdrew during the protocol are retained in the
#               analysis, so subtracting them from 214 would be wrong.
flow <- consort %>%
  mutate(
    y_pos = rev(seq_len(n())),
    is_exclusion = kind == "exclusion",
    is_main = kind == "stage",
    # Clean labels for display
    label = case_when(
      grepl("Screened", stage) ~ "Screened\n(eligibility)",
      grepl("consent", stage, ignore.case = TRUE) ~ "Provided\ninformed consent",
      grepl("Completed T0", stage) ~ "Completed T0\nquestionnaire",
      grepl("Valid T0", stage) ~ "Valid T0 sample",
      grepl("T0 complete \\+ App", stage) ~ "T0 + App enrolled",
      grepl("Shared clean", stage) ~ "Shared clean sample\n(T0 + EMA)",
      grepl("App enrolled", stage) ~ sprintf("App enrolled\n≥%dd", STUDY_WINDOW),
      grepl("analytic sample", stage, ignore.case = TRUE) ~
        sprintf("Analytic sample\n(N=%d)", n),
      TRUE ~ gsub("Excluded: ", "", stage)
    )
  )

main_flow <- flow %>% filter(is_main)
exclusions <- flow %>% filter(is_exclusion)
notes      <- flow %>% filter(kind == "note")

# ── Check the flow adds up ─────────────────────────────────────────────────
# Where an exclusion arm is shown between two stages, the counts must balance:
# stage - exclusions = next stage. A future edit to any count then cannot
# silently produce a diagram that does not add up.
#
# Transitions with no exclusion arm are skipped on purpose. Screening to
# consent is one: 2,514 of the 2,943 screened did not consent, and the
# published figure does not break that out. Notes are annotations, not
# subtractions, so they are excluded from the sum -- the 27 who formally
# withdrew during the protocol are retained in the analytic sample.
.seq    <- flow %>% filter(kind %in% c("stage", "exclusion"))
.stages <- which(.seq$kind == "stage")
.checked <- 0L
for (j in seq_along(.stages)[-1]) {
  prev <- .stages[j - 1]; cur <- .stages[j]
  if (cur - prev < 2) next                      # adjacent stages: no arm shown
  taken <- sum(.seq$n[(prev + 1):(cur - 1)])
  if (.seq$n[prev] - taken != .seq$n[cur])
    stop(sprintf("CONSORT flow does not balance: %s (%d) - %d excluded != %s (%d)",
                 .seq$stage[prev], .seq$n[prev], taken, .seq$stage[cur], .seq$n[cur]))
  .checked <- .checked + 1L
}
cat(sprintf("  Flow balances at all %d stages with an exclusion arm.\n", .checked))

# ── Build CONSORT diagram using ggplot2 ────────────────────────────────────
# Main boxes
box_width <- 0.8
box_height <- 0.6
arrow_x <- 0

p_consort <- ggplot() +
  # Main flow boxes

geom_rect(
    data = main_flow,
    aes(xmin = arrow_x - box_width/2, xmax = arrow_x + box_width/2,
        ymin = y_pos - box_height/2, ymax = y_pos + box_height/2),
    fill = "white", colour = "black", linewidth = 0.8
  ) +
  geom_text(
    data = main_flow,
    aes(x = arrow_x, y = y_pos, 
        label = sprintf("%s\n(n = %s)", label, format(n, big.mark = ","))),
    size = 3.2, lineheight = 0.9
  ) +
  # Arrows between main boxes
  geom_segment(
    data = main_flow %>% filter(y_pos > min(y_pos)),
    aes(x = arrow_x, xend = arrow_x,
        y = y_pos - box_height/2 - 0.05, 
        yend = y_pos - 1 + box_height/2 + 0.05),
    arrow = arrow(length = unit(0.15, "cm"), type = "closed"),
    linewidth = 0.6
  ) +
  # Exclusion boxes (to the right)
  geom_rect(
    data = exclusions,
    aes(xmin = 1.2, xmax = 2.8,
        ymin = y_pos - 0.25, ymax = y_pos + 0.25),
    fill = "#FFF5F5", colour = "#E15759", linewidth = 0.5
  ) +
  geom_text(
    data = exclusions,
    aes(x = 2.0, y = y_pos,
        label = sprintf("%s (n = %d)", label, n)),
    size = 2.8, colour = "#AA3333"
  ) +
  # Arrows to exclusion boxes
  geom_segment(
    data = exclusions,
    aes(x = arrow_x + box_width/2 + 0.05, xend = 1.15,
        y = y_pos, yend = y_pos),
    arrow = arrow(length = unit(0.1, "cm"), type = "closed"),
    linewidth = 0.4, colour = "#999999"
  ) +
  # Annotation box (not an exclusion): retained in the analysis
  geom_rect(
    data = notes,
    aes(xmin = 1.2, xmax = 2.8,
        ymin = y_pos - 0.25, ymax = y_pos + 0.25),
    fill = "#F5F5F5", colour = "#777777", linewidth = 0.5, linetype = "22"
  ) +
  geom_text(
    data = notes,
    aes(x = 2.0, y = y_pos,
        label = sprintf("%s (n = %d)\nincluded in the analysis", label, n)),
    size = 2.6, colour = "#444444", lineheight = 0.9
  ) +
  geom_segment(
    data = notes,
    aes(x = arrow_x + box_width/2 + 0.05, xend = 1.15,
        y = y_pos, yend = y_pos),
    linewidth = 0.4, colour = "#BBBBBB", linetype = "22"
  ) +
  # Theme
  coord_fixed(ratio = 0.8) +
  xlim(-1.5, 3.5) +
  theme_void() +
  theme(
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
    plot.margin = margin(10, 10, 10, 10)
  )

# ── Save figure ────────────────────────────────────────────────────────────
save_figure(p_consort, "fig1_consort", width = 10, height = 12)

# ── Print summary ──────────────────────────────────────────────────────────
cat("\nCONSORT Flow Summary:\n")
for (i in seq_len(nrow(flow))) {
  prefix <- switch(flow$kind[i], exclusion = "  └─ Excluded:",
                   note = "  ·  Note:", "→")
  cat(sprintf("  %s %s: n = %d\n", prefix, flow$stage[i], flow$n[i]))
}

# Final breakdown
final <- flow %>% filter(grepl("analytic", stage, ignore.case = TRUE))
cat(sprintf("\nFinal analytic sample: N = %d\n", final$n))
cat(sprintf("  Breakdown: %s\n", final$breakdown))

#!/usr/bin/env Rscript
# ============================================================================
# 00_setup.R — SOMA EMA Feasibility: Shared Setup
# ============================================================================
# Loads required packages, defines theme and colour palettes, and helper
# functions used across all analysis scripts.
#
# Source this at the top of each analysis script:
#   source("R/00_setup.R")
# ============================================================================

# ── Required Packages ──────────────────────────────────────────────────────
suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(ggdist)
  library(patchwork)
  library(broom)
  library(knitr)
})

# Optional packages (loaded by specific scripts)
# survival, survminer - loaded by 05_retention.R
# glmnet - loaded by 06_prediction.R

cat("SOMA EMA Feasibility — Public Reproduction Scripts\n")
cat(strrep("=", 60), "\n\n")

# ── Paths ──────────────────────────────────────────────────────────────────
DATA_DIR   <- file.path("data", "public")
RESTRICTED_DIR <- file.path("data", "restricted")

# ── The restricted file ────────────────────────────────────────────────────
# p1_baseline.csv carries age, sex, education and the T0 questionnaire scores.
# Those are the fields that make a participant identifiable and the fields that
# would be exposed if one were identified, so they live in a separate Zenodo
# record with access on request rather than in the open release.
#
# Everything that does not need them runs either way. Anything that does calls
# require_restricted(), which skips cleanly and says what was skipped, rather
# than erroring or quietly writing a partial table.
BASELINE_FILE  <- file.path(RESTRICTED_DIR, "p1_baseline.csv")
HAS_RESTRICTED <- file.exists(BASELINE_FILE)

#' Stop the current script unless the restricted file is present.
#' @param outputs character vector of outputs that will not be produced
require_restricted <- function(outputs = character()) {
  if (HAS_RESTRICTED) return(invisible(TRUE))
  cat("\n", strrep("-", 70), "\n", sep = "")
  cat("SKIPPED: this script needs the restricted file and it is not present.\n")
  cat("  expected at: ", BASELINE_FILE, "\n", sep = "")
  if (length(outputs)) {
    cat("  not produced:\n")
    for (o in outputs) cat("   - ", o, "\n", sep = "")
  }
  cat("  p1_baseline.csv holds age, sex, education and the T0 questionnaire\n")
  cat("  scores. It is distributed as a separate Zenodo record with access on\n")
  cat("  request; see data/restricted/README_restricted.md for how to ask.\n")
  cat(strrep("-", 70), "\n\n", sep = "")
  quit(save = "no", status = 0)
}

#' Read the restricted baseline file. Only call after require_restricted().
read_baseline <- function() {
  if (!HAS_RESTRICTED) stop("read_baseline() called without the restricted file")
  readr::read_csv(BASELINE_FILE, show_col_types = FALSE)
}
FIG_DIR    <- "output/figures"
TABLE_DIR  <- "output/tables"

dir.create(FIG_DIR, showWarnings = FALSE, recursive = TRUE)
dir.create(TABLE_DIR, showWarnings = FALSE, recursive = TRUE)

# ── Reproducibility ────────────────────────────────────────────────────────
# Several figures use geom_jitter, whose point positions are drawn at random.
# Without a fixed seed every run produces byte-different figures, which makes it
# impossible to tell a genuine change from jitter noise in version control.
# 00_setup.R is sourced at the top of every analysis script, so setting the seed
# here makes the whole pipeline deterministic.
# NOTE: R/05_prediction.R additionally sets its own MASTER_SEED for the
# cross-validation and bootstrap, which is independent of this one.
GLOBAL_SEED <- 20260816
set.seed(GLOBAL_SEED)

# ── Figure Parameters ──────────────────────────────────────────────────────
FIG_DPI    <- 300
FIG_WIDTH  <- 10
FIG_HEIGHT <- 8

# ── Load Data ──────────────────────────────────────────────────────────────
participants <- read_csv(file.path(DATA_DIR, "p1_participants.csv"),
                         show_col_types = FALSE)
responses    <- read_csv(file.path(DATA_DIR, "p1_responses.csv"),
                         show_col_types = FALSE)
consort      <- read_csv(file.path(DATA_DIR, "p1_consort.csv"),
                         show_col_types = FALSE)

cat(sprintf("Loaded: %d participants, %s responses, %d CONSORT steps\n\n",
            nrow(participants), format(nrow(responses), big.mark = ","),
            nrow(consort)))

# ── Study Parameters ───────────────────────────────────────────────────────
STUDY_WINDOW <- unique(participants$study_days)[1]  # 122 days

# ============================================================================
# THEME & COLOUR PALETTES
# ============================================================================

#' Consistent manuscript theme
#' @param base_size Base font size (default 11)
#' @return ggplot2 theme object
theme_paper <- function(base_size = 12) {
  theme_minimal(base_size = base_size, base_family = "Helvetica") +
    theme(
      panel.grid       = element_blank(),
      axis.line        = element_line(linewidth = 0.7),
      axis.ticks       = element_line(linewidth = 0.5),
      axis.title       = element_text(size = base_size + 2, face = "bold"),
      axis.text        = element_text(size = base_size),
      strip.background = element_rect(fill = "grey95", colour = NA),
      strip.text       = element_text(size = base_size, face = "bold"),
      plot.title       = element_text(face = "bold", size = base_size + 3),
      plot.tag         = element_text(face = "bold", size = base_size + 4),
      plot.margin      = margin(6, 6, 6, 6),
      legend.position  = "bottom",
      legend.text      = element_text(size = base_size - 1)
    )
}

# Pain group colours (colorblind-safe)
PAIN_GROUP_COLORS <- c(
  "Healthy" = "#2166AC",
  "Pain"    = "#B2182B"
)

# Check-in type colours
CHECKIN_TYPE_COLORS <- c(
  "Total"      = "#2E4A6B",
  "Evening"    = "#4E79A7",
  "Momentary"  = "#76B7B2",
  "Voluntary"  = "#2D8B72"
)

# Engagement/compliance tier colours (dark to light)
TIER_COLORS <- c(
  "High"     = "#6B1D2A",
  "Moderate" = "#A3324B",
  "Low"      = "#D4728A"
)

# Compliance type colours (matching labels in plots)
COMPLIANCE_COLORS <- c(
  "Any-prompt\n(either type)" = "#B991C7",
  "Composite\n(mean of rates)"   = "#6B3A7D",
  "Evening"                   = "#4E79A7",
  "Momentary"                 = "#76B7B2"
)

# Accent colour for reference lines
ACCENT_COLOR <- "#C0392B"

# Neutral bar color (matching overall sample)
NEUTRAL_BAR_COLOR  <- "#4E79A7"
NEUTRAL_GREY_COLOR <- "#BAB0AC"

# ============================================================================
# HELPER FUNCTIONS
# ============================================================================

#' Save figure to PNG and PDF
#' @param plot ggplot object
#' @param filename Base filename (without extension)
#' @param width Width in inches
#' @param height Height in inches
save_figure <- function(plot, filename, width = FIG_WIDTH, height = FIG_HEIGHT) {
  png_path <- file.path(FIG_DIR, paste0(filename, ".png"))
  pdf_path <- file.path(FIG_DIR, paste0(filename, ".pdf"))
  

  ggsave(png_path, plot = plot, width = width, height = height, dpi = FIG_DPI)
  ggsave(pdf_path, plot = plot, width = width, height = height, device = "pdf")
  
  cat(sprintf("  ✓ %s.png/.pdf\n", filename))
}

#' Format percentage with 1 decimal
fmt_pct <- function(x) sprintf("%.1f%%", x * 100)

#' Format median (IQR)
fmt_median_iqr <- function(x, digits = 1) {
  q <- quantile(x, probs = c(0.25, 0.5, 0.75), na.rm = TRUE)
  sprintf("%.*f (%.*f–%.*f)", 
          digits, q[2], digits, q[1], digits, q[3])
}

#' Format count (percentage)
fmt_n_pct <- function(n, total) {
  sprintf("%d (%.1f%%)", n, 100 * n / total)
}

#' Wilcoxon rank-sum test with formatted output
wilcox_test <- function(x, g, digits = 3) {
  test <- wilcox.test(x ~ g)
  sprintf("W = %.0f, p = %.*f", test$statistic, digits, test$p.value)
}

#' Fisher's exact test with formatted output
fisher_test <- function(x, g, digits = 3) {
  tab <- table(x, g)
  test <- fisher.test(tab)
  sprintf("p = %.*f", digits, test$p.value)
}

# ============================================================================
# STUDY PARAMETERS
# ============================================================================
# ┌─────────────────────────────────────────────────────────────────────────┐
# │  STUDY WINDOW CONVENTION (STUDY_WINDOW = 122)                           │
# ├─────────────────────────────────────────────────────────────────────────┤
# │  study_day:       1    2    3   ...  121   122                          │
# │  day_offset:      0    1    2   ...  120   121                          │
# │  date:            E   E+1  E+2  ... E+120 E+121                         │
# │                   ↑                        ↑                            │
# │            Enrollment              Last valid day                       │
# ├─────────────────────────────────────────────────────────────────────────┤
# │  Canonical formulas:                                                    │
# │    study_day     = (date - enroll_date) + 1       [1-based]             │
# │    survival_days = date - enroll_date             [0-based offset]      │
# │    window_end    = enroll_date + (STUDY_WINDOW - 1)                     │
# │                                                                         │
# │  Max values:                                                            │
# │    study_day     ≤ 122                                                  │
# │    survival_days ≤ 121  (for censored at last CI on day 122)            │
# └─────────────────────────────────────────────────────────────────────────┘
STUDY_WINDOW   <- 122   # days
N_WEEKS        <- 17    # study weeks
DROPOUT_GAP    <- 14    # days defining disengagement

cat("Study parameters:\n")
cat(sprintf("  Study window: %d days\n", STUDY_WINDOW))
cat(sprintf("  Weeks: %d\n", N_WEEKS))
cat(sprintf("  Disengagement threshold: %d consecutive days\n\n", DROPOUT_GAP))

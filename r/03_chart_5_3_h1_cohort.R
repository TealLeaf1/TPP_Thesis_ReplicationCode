# =============================================================================
# Chart 5.3 — Predicted probability of party support by birth cohort (H1)
# =============================================================================
# Style: grouped bars + 95% CI error-bar caps + value labels inside bars
#        (matches Charts 5.1 / 5.2 visual family + adds inferential CI layer).
#
# IMPORTANT — column structure of pp_h1 (from Stata margins putexcel):
#   `party`     — factor: KMT / DPP / TPP / Neutral
#   `_margin`   — predicted probability (0–1)
#   `_ci_lb` / `_ci_ub` — 95% CI bounds (0–1)
#   `_at1`      — cohort label STRING: "Born before 1985" / "Born 1985 or later"
#                 (NB: there is NO "post1985" column — the predictor value lives
#                 in `_at1` because that is the slot Stata's at() spec used.)
#
# Probabilities are converted to percentages (× 100) for display, so that the
# axis, value labels, and bar heights all read in the same "%" scale used by
# the descriptive Charts 5.1 / 5.2.
#
# Prerequisites — source IN THIS ORDER:
#   source("01_setup_and_data.R")
#   source("02_chart_helpers.R")
# =============================================================================

library(dplyr)


# ---------------------------------------------------------------------------
# 1. Pull cohort labels out of _at1, translate to Georgian, convert to %
# ---------------------------------------------------------------------------

pp_h1_ge <- pp_h1 %>%
  rename(cohort_en = `_at1`) %>%
  mutate(
    cohort_ge = case_when(
      cohort_en == "Born before 1985"   ~ "1985 წლამდე დაბადებული",
      cohort_en == "Born 1985 or later" ~ "1985 წელს და შემდეგ დაბადებული"
    ),
    cohort_ge = factor(
      cohort_ge,
      levels = c("1985 წლამდე დაბადებული",
                 "1985 წელს და შემდეგ დაბადებული")
    ),
    pct       = `_margin` * 100,
    ci_lb_pct = `_ci_lb`  * 100,
    ci_ub_pct = `_ci_ub`  * 100
  )

# Sanity check — every row should have a Georgian cohort label
stopifnot(!any(is.na(pp_h1_ge$cohort_ge)))


# ---------------------------------------------------------------------------
# 2. Build the chart
# ---------------------------------------------------------------------------
# A single dodge_width is shared across geom_col, geom_errorbar, and the two
# geom_text layers so the bars, error caps, and labels stay perfectly aligned.

dodge_width <- 0.85

chart_5_3 <- ggplot(pp_h1_ge,
                    aes(x = cohort_ge, y = pct, fill = party)) +

  # Filled bars
  geom_col(
    position = position_dodge(width = dodge_width),
    width    = 0.8
  ) +

  # 95% CI caps on top of each bar
  geom_errorbar(
    aes(ymin = ci_lb_pct, ymax = ci_ub_pct),
    position  = position_dodge(width = dodge_width),
    width     = 0.18,
    linewidth = 0.5,
    color     = "gray25"
  ) +

  # Labels INSIDE bars (white, bold) when pct >= 5
  geom_text(
    aes(label = ifelse(pct >= 5, sprintf("%.1f", pct), "")),
    position = position_dodge(width = dodge_width),
    vjust    = 1.6,
    size     = 2.7,
    family   = "Sylfaen",
    fontface = "bold",
    color    = "white"
  ) +

  # Labels ABOVE error-bar cap (dark, bold) when pct < 5
  geom_text(
    aes(label = ifelse(pct < 5, sprintf("%.1f", pct), ""),
        y     = ci_ub_pct + 2),
    position = position_dodge(width = dodge_width),
    size     = 2.7,
    family   = "Sylfaen",
    fontface = "bold",
    color    = "gray15"
  ) +

  scale_fill_manual(
    values = party_colors,
    labels = party_labels_ge,
    name   = NULL,
    guide  = guide_legend(ncol = 1)
  ) +

  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, by = 20),
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0, 0.02))
  ) +

  labs(
    title   = "დიაგრამა 5.3. პარტიების მხარდაჭერა თაობების მიხედვით\n(პროგნოზირებული ალბათობა)",
    x       = NULL,
    y       = "პროგნოზირებული ალბათობა (%)",
    caption = "შენიშვნა: შეწონილი მულტინომიური რეგრესია, 95% ნდობის ინტერვალით. N = 1,104.\nწყარო: TEDS 2024."
  ) +

  pp_theme

# Preview
print(chart_5_3)


# ---------------------------------------------------------------------------
# 3. Save
# ---------------------------------------------------------------------------

save_pp(chart_5_3, "chart_5_3_h1_cohort")

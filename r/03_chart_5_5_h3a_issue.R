# =============================================================================
# Chart 5.5 — Predicted probability of party support by issue priority (H3a)
# =============================================================================
# Style: grouped bars + 95% CI error-bar caps + value labels inside bars
#        (matches Charts 5.3 / 5.4 visual family).
#
# Column structure of pp_issue (from Stata margins putexcel):
#   `party`     — factor: KMT / DPP / TPP / Neutral
#   `_margin`   — predicted probability (0–1)
#   `_ci_lb` / `_ci_ub` — 95% CI bounds (0–1)
#   `_at9`      — issue label STRING: "External / Cross-Strait" etc.
#
# Prerequisites — source IN THIS ORDER:
#   source("01_setup_and_data.R")
#   source("02_chart_helpers.R")
# =============================================================================

library(dplyr)


# ---------------------------------------------------------------------------
# 1. Pull issue labels out of _at9, translate to Georgian, convert to %
# ---------------------------------------------------------------------------

pp_issue_ge <- pp_issue %>%
  rename(issue_en = `_at9`) %>%
  mutate(
    issue_ge = case_when(
      issue_en == "External / Cross-Strait"         ~ "საგარეო / სრუტისგაღმა",
      issue_en == "Social & economic / Welfare"     ~ "სოციო-ეკონომიკური",
      issue_en == "Internal political / Governance" ~ "შიდაპოლიტიკური",
      issue_en == "None /DK / Refuse"               ~ "არცერთი / არ ვიცი"
    ),
    issue_ge = factor(
      issue_ge,
      levels = c("საგარეო / სრუტისგაღმა",
                 "სოციო-ეკონომიკური",
                 "შიდაპოლიტიკური",
                 "არცერთი / არ ვიცი")
    ),
    pct       = `_margin` * 100,
    ci_lb_pct = `_ci_lb`  * 100,
    ci_ub_pct = `_ci_ub`  * 100
  )

stopifnot(!any(is.na(pp_issue_ge$issue_ge)))


# ---------------------------------------------------------------------------
# 2. Build the chart
# ---------------------------------------------------------------------------

dodge_width <- 0.85

chart_5_5 <- ggplot(pp_issue_ge,
                    aes(x = issue_ge, y = pct, fill = party)) +
  geom_col(
    position = position_dodge(width = dodge_width),
    width    = 0.8
  ) +
  geom_errorbar(
    aes(ymin = ci_lb_pct, ymax = ci_ub_pct),
    position  = position_dodge(width = dodge_width),
    width     = 0.18,
    linewidth = 0.5,
    color     = "gray25"
  ) +
  geom_text(
    aes(label = ifelse(pct >= 5, sprintf("%.1f", pct), "")),
    position = position_dodge(width = dodge_width),
    vjust    = 1.6,
    size     = 2.5,
    family   = "Sylfaen",
    fontface = "bold",
    color    = "white"
  ) +
  geom_text(
    aes(label = ifelse(pct < 5, sprintf("%.1f", pct), ""),
        y     = ci_ub_pct + 2),
    position = position_dodge(width = dodge_width),
    size     = 2.5,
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
    title   = "დიაგრამა 5.5. პარტიების მხარდაჭერა საკითხის პრიორიტეტის მიხედვით\n(პროგნოზირებული ალბათობა)",
    x       = NULL,
    y       = "პროგნოზირებული ალბათობა (%)",
    caption = "შენიშვნა: შეწონილი მულტინომიური რეგრესია, 95% ნდობის ინტერვალით. N = 1,104.\nწყარო: TEDS 2024."
  ) +
  pp_theme

print(chart_5_5)


# ---------------------------------------------------------------------------
# 3. Save
# ---------------------------------------------------------------------------

save_pp(chart_5_5, "chart_5_5_h3a_issue")

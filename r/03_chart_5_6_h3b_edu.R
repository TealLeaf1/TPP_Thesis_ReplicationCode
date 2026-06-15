# =============================================================================
# Chart 5.6 — Predicted probability of party support by education (H3b)
# =============================================================================
# Style: grouped bars + 95% CI error-bar caps + value labels inside bars.
#
# Column structure of pp_edu (from Stata margins putexcel):
#   `party`     — factor: KMT / DPP / TPP / Neutral
#   `_margin`   — predicted probability (0–1)
#   `_ci_lb` / `_ci_ub` — 95% CI bounds (0–1)
#   `_at2`      — edu label STRING: "High school or below" etc.
#
# Prerequisites — source IN THIS ORDER:
#   source("01_setup_and_data.R")
#   source("02_chart_helpers.R")
# =============================================================================

library(dplyr)


# ---------------------------------------------------------------------------
# 1. Pull edu labels out of _at2, translate to Georgian, convert to %
# ---------------------------------------------------------------------------

pp_edu_ge <- pp_edu %>%
  rename(edu_en = `_at2`) %>%
  mutate(
    edu_ge = case_when(
      edu_en == "High school or below"   ~ "საშუალო ან დაბალი",
      edu_en == "Some/Technical college" ~ "ნაწილობრივი / ტექნიკური კოლეჯი",
      edu_en == "University or higher"   ~ "უნივერსიტეტი ან მაღალი"
    ),
    edu_ge = factor(
      edu_ge,
      levels = c("საშუალო ან დაბალი",
                 "ნაწილობრივი / ტექნიკური კოლეჯი",
                 "უნივერსიტეტი ან მაღალი")
    ),
    pct       = `_margin` * 100,
    ci_lb_pct = `_ci_lb`  * 100,
    ci_ub_pct = `_ci_ub`  * 100
  )

stopifnot(!any(is.na(pp_edu_ge$edu_ge)))


# ---------------------------------------------------------------------------
# 2. Build the chart
# ---------------------------------------------------------------------------

dodge_width <- 0.85

chart_5_6 <- ggplot(pp_edu_ge,
                    aes(x = edu_ge, y = pct, fill = party)) +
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
    size     = 2.7,
    family   = "Sylfaen",
    fontface = "bold",
    color    = "white"
  ) +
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
    title   = "დიაგრამა 5.6. პარტიების მხარდაჭერა განათლების მიხედვით\n(პროგნოზირებული ალბათობა)",
    x       = NULL,
    y       = "პროგნოზირებული ალბათობა (%)",
    caption = "შენიშვნა: შეწონილი მულტინომიური რეგრესია, 95% ნდობის ინტერვალით. N = 1,104.\nწყარო: TEDS 2024."
  ) +
  pp_theme

print(chart_5_6)


# ---------------------------------------------------------------------------
# 3. Save
# ---------------------------------------------------------------------------

save_pp(chart_5_6, "chart_5_6_h3b_edu")

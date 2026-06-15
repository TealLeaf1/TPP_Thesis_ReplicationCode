# =============================================================================
# Chart 5.8 — Predicted probability of party support by cross-strait stance
# (H3c, tondu axis)
# =============================================================================
# Style: grouped bars + 95 % CI error-bar caps + value labels inside bars
#        (matches Charts 5.3, 5.5, 5.6, 5.7 visual family).
#
# Column structure of pp_tondu (from Stata margins putexcel):
#   `party`     — factor: KMT / DPP / TPP / Neutral
#   `_margin`   — predicted probability (0–1)
#   `_ci_lb` / `_ci_ub` — 95 % CI bounds (0–1)
#   `_at8`      — cross-strait stance STRING:
#                  "Unification" / "Status quo" / "Independence"
#
# Prerequisites — source IN THIS ORDER:
#   source("01_setup_and_data.R")
#   source("02_chart_helpers.R")
# =============================================================================

library(dplyr)


# ---------------------------------------------------------------------------
# 1. Pull tondu labels out of _at8, translate to Georgian, convert to %
# ---------------------------------------------------------------------------

pp_tondu_ge <- pp_tondu %>%
  rename(tondu_en = `_at8`) %>%
  mutate(
    tondu_ge = case_when(
      tondu_en == "Unification"  ~ "გაერთიანება",
      tondu_en == "Status quo"   ~ "სტატუს-კვო",
      tondu_en == "Independence" ~ "დამოუკიდებლობა"
    ),
    tondu_ge = factor(
      tondu_ge,
      levels = c("გაერთიანება", "სტატუს-კვო", "დამოუკიდებლობა")
    ),
    pct       = `_margin` * 100,
    ci_lb_pct = `_ci_lb`  * 100,
    ci_ub_pct = `_ci_ub`  * 100
  )

stopifnot(!any(is.na(pp_tondu_ge$tondu_ge)))


# ---------------------------------------------------------------------------
# 2. Build the chart
# ---------------------------------------------------------------------------

dodge_width <- 0.85

chart_5_8 <- ggplot(pp_tondu_ge,
                    aes(x = tondu_ge, y = pct, fill = party)) +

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
    title   = "დიაგრამა 5.8. პარტიების მხარდაჭერა საგარეო პოლიტიკური გეზის\nმიხედვით (პროგნოზირებული ალბათობა)",
    x       = NULL,
    y       = "პროგნოზირებული ალბათობა (%)",
    caption = "შენიშვნა: შეწონილი მულტინომიური რეგრესია, 95% ნდობის ინტერვალით. N = 1,104.\nწყარო: TEDS 2024."
  ) +

  pp_theme

# Preview
print(chart_5_8)


# ---------------------------------------------------------------------------
# 3. Save
# ---------------------------------------------------------------------------

save_pp(chart_5_8, "chart_5_8_h3c_tondu")

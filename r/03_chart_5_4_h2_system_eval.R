# =============================================================================
# Chart 5.4 — Predicted probability of party support by political-system
# evaluation: combined three-panel chart (H2)
# =============================================================================
# Style: VERTICALLY STACKED panels (ncol = 1), one panel per H2 indicator.
#   - Panel 1: სამართლიანობის აღქმის ინდექსი (fairness, 1–5)
#   - Panel 2: სახელმწიფო ინსტიტუტებისადმი ნდობის ინდექსი (trust, 1–5)
#   - Panel 3: დემოკრატიის ფუნქციონირების აღქმა (dem_perception, 0–10)
#
# The vertical stack gives each panel the full chart width, so the long
# Georgian indicator labels (matching Table 5.4 exactly) fit in the strip
# headers without truncation or overlap.
#
# Replaces both the earlier fairness-only chart 5.4 and what would have been
# Charts 5.5 (trust) and 5.6 (dem).
#
# Prerequisites — source IN THIS ORDER:
#   source("01_setup_and_data.R")
#   source("02_chart_helpers.R")
# =============================================================================

library(dplyr)
library(tidyr)


# ---------------------------------------------------------------------------
# 1. Standardise each H2 dataframe, then stack into one long-format dataframe
#    with an `indicator` factor that controls panel order.
# ---------------------------------------------------------------------------

prep_h2 <- function(df, indicator_name, at_col) {
  df %>%
    rename(value = !!at_col) %>%
    mutate(
      indicator = indicator_name,
      pct       = `_margin` * 100,
      ci_lb_pct = `_ci_lb`  * 100,
      ci_ub_pct = `_ci_ub`  * 100
    ) %>%
    select(party, indicator, value, pct, ci_lb_pct, ci_ub_pct)
}

h2_combined <- bind_rows(
  prep_h2(pp_fair,  "fairness",       "_at4"),
  prep_h2(pp_trust, "trust_index",    "_at5"),
  prep_h2(pp_dem,   "dem_perception", "_at6")
) %>%
  mutate(
    indicator_ge = case_when(
      indicator == "fairness"       ~ "სამართლიანობის აღქმის ინდექსი",
      indicator == "trust_index"    ~ "სახელმწიფო ინსტიტუტებისადმი ნდობის ინდექსი",
      indicator == "dem_perception" ~ "დემოკრატიის ფუნქციონირების აღქმა"
    ),
    indicator_ge = factor(
      indicator_ge,
      levels = c(
        "სამართლიანობის აღქმის ინდექსი",
        "სახელმწიფო ინსტიტუტებისადმი ნდობის ინდექსი",
        "დემოკრატიის ფუნქციონირების აღქმა"
      )
    )
  )

stopifnot(!any(is.na(h2_combined$indicator_ge)))


# ---------------------------------------------------------------------------
# 2. Build the chart
# ---------------------------------------------------------------------------

chart_5_4 <- ggplot(h2_combined,
                    aes(x = value, y = pct,
                        color = party, fill = party)) +

  geom_ribbon(
    aes(ymin = ci_lb_pct, ymax = ci_ub_pct),
    alpha = 0.18,
    color = NA
  ) +

  geom_line(linewidth = 0.7) +

  # ncol = 1 → vertical stack. Each panel gets full chart width, so the
  # long Georgian strip labels never truncate or overlap.
  # scales = "free_x" because dem_perception runs 0–10 while the other two
  # run 1–5.
  facet_wrap(~ indicator_ge, ncol = 1, scales = "free_x") +

  scale_color_manual(
    values = party_colors,
    labels = party_labels_ge,
    name   = NULL,
    guide  = guide_legend(ncol = 1)
  ) +
  scale_fill_manual(values = party_colors, guide = "none") +

  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, by = 20),
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0, 0.02))
  ) +

  labs(
    title   = "დიაგრამა 5.4. პარტიების მხარდაჭერა პოლიტიკური სისტემის შეფასების\nმიხედვით (პროგნოზირებული ალბათობა)",
    x       = NULL,
    y       = "პროგნოზირებული ალბათობა (%)",
    caption = "შენიშვნა: შეწონილი მულტინომიური რეგრესია, 95% ნდობის ინტერვალით. N = 1,104.\nსამივე ინდექსში მაღალი მნიშვნელობა = უფრო დადებითი შეფასება.\nწყარო: TEDS 2024."
  ) +

  pp_theme +
  theme(
    # Strip headers: bold Sylfaen, left-aligned, with margin so they don't
    # crowd the panel below.
    strip.text       = element_text(size = 9.5, face = "bold",
                                    family = "Sylfaen",
                                    hjust = 0,
                                    margin = margin(t = 4, b = 4)),
    strip.background = element_blank(),
    # Generous vertical breathing room between stacked panels prevents the
    # x-axis of one panel from touching the strip header of the next.
    panel.spacing.y  = unit(0.6, "cm")
  )

# Preview
print(chart_5_4)


# ---------------------------------------------------------------------------
# 3. Save
# ---------------------------------------------------------------------------
# Standard 16 cm width (same as all other Chapter 5 charts) and a tall
# canvas (19 cm) so the three stacked panels each get ~5 cm of vertical
# space plus room for the title, caption, and legend.

save_pp(chart_5_4, "chart_5_4_h2_system_eval", width = 16, height = 19)

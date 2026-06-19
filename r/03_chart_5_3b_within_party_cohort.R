# =============================================================================
# Chart 5.3ბ - Within-party generational composition (H1 supplementary)
# =============================================================================
# Direct visualization of H1a and H1b: of each party's supporters, what share
# is post-1985 vs. pre-1985? Companion to Chart 5.3 (predicted probabilities
# by cohort). Where Chart 5.3 shows P(party | cohort), this chart shows
# P(cohort | party) - the conditioning H1 actually asks about.
#
# Style: matches Charts 5.1 / 5.2 grouped-bar family.
#   - 4 parties on x-axis
#   - 2 grouped bars per party (pre-1985 / post-1985)
#   - bar value labels inside bars in bold white (>= 5%)
#   - Sylfaen font, title left-aligned to plot rectangle
#
# Prerequisite: run 01_setup_and_data.R first so xt_party_cohort is loaded.
# =============================================================================

library(svglite)


# ---------------------------------------------------------------------------
# 1. Long-format data with WITHIN-PARTY (column-wise) percentages
# ---------------------------------------------------------------------------
# This is the key difference from Chart 5.1, which groups by cohort (rows).
# Here we group by party (columns) so each party's bars sum to 100%.

party_cohort_pct <- xt_party_cohort %>%
  rename(cohort = `Cohort \\ Party`) %>%
  pivot_longer(
    cols = c(KMT, DPP, TPP, Neutral),
    names_to = "party",
    values_to = "count"
  ) %>%
  group_by(party) %>%
  mutate(pct = 100 * count / sum(count)) %>%
  ungroup()


# ---------------------------------------------------------------------------
# 2. Georgian labels + factor ordering
# ---------------------------------------------------------------------------

# NOTE: do NOT name this vector `party_labels_ge` — that name is already
# defined in 03_pp_helpers.R / 02_chart_helpers.R with the full Georgian
# party names, and is used by Charts 5.4–5.8. Naming this vector the same
# would silently overwrite the helper's value when this script runs first.
party_short_labels <- c(
  KMT     = "KMT",
  DPP     = "DPP",
  TPP     = "TPP",
  Neutral = "ნეიტრალური"
)

party_cohort_pct <- party_cohort_pct %>%
  mutate(
    party = factor(party, levels = c("KMT", "DPP", "TPP", "Neutral"),
                   labels = party_short_labels),
    cohort_ge = case_when(
      cohort == "Born before 1985"   ~ "1985 წლამდე დაბადებული",
      cohort == "Born 1985 or later" ~ "1985 წელს ან მის შემდეგ დაბადებული"
    ),
    cohort_ge = factor(
      cohort_ge,
      levels = c(
        "1985 წლამდე დაბადებული",
        "1985 წელს ან მის შემდეგ დაბადებული"
      )
    )
  )


# ---------------------------------------------------------------------------
# 3. Party x cohort colour palette
# ---------------------------------------------------------------------------
# Each party keeps its signature colour (matches Charts 5.1 / 5.2). The
# darker shade marks the pre-1985 cohort, the lighter shade marks the
# post-1985 cohort. Eight colours total, indexed by `interaction(party,
# cohort_ge)`.

party_cohort_colors <- c(
  # KMT - dark blue / light blue
  "KMT.1985 წლამდე დაბადებული"             = "#000095",
  "KMT.1985 წელს ან მის შემდეგ დაბადებული"  = "#8080E0",
  # DPP - dark green / light green
  "DPP.1985 წლამდე დაბადებული"             = "#0F6822",
  "DPP.1985 წელს ან მის შემდეგ დაბადებული"  = "#80D090",
  # TPP - dark cyan / light cyan
  "TPP.1985 წლამდე დაბადებული"             = "#0A8888",
  "TPP.1985 წელს ან მის შემდეგ დაბადებული"  = "#7AE0E0",
  # Neutral - dark grey / light grey
  "ნეიტრალური.1985 წლამდე დაბადებული"           = "#404040",
  "ნეიტრალური.1985 წელს ან მის შემდეგ დაბადებული" = "#B0B0B0"
)


# ---------------------------------------------------------------------------
# 4. Build the chart
# ---------------------------------------------------------------------------

chart_5_3b <- ggplot(party_cohort_pct,
                    aes(x = party, y = pct,
                        fill = interaction(party, cohort_ge))) +
  geom_col(
    position = position_dodge(width = 0.85),
    width    = 0.8
  ) +
  # Labels INSIDE bar (white) for values >= 5%
  geom_text(
    aes(label = ifelse(pct >= 5, sprintf("%.1f", pct), "")),
    position = position_dodge(width = 0.85),
    vjust = 1.6,
    size = 2.7,
    family = "Sylfaen",
    fontface = "bold",
    color = "white"
  ) +
  # Labels ABOVE bar (dark) for tiny values < 5%
  geom_text(
    aes(label = ifelse(pct < 5, sprintf("%.1f", pct), "")),
    position = position_dodge(width = 0.85),
    vjust = -0.4,
    size = 2.7,
    family = "Sylfaen",
    fontface = "bold",
    color = "gray15"
  ) +
  scale_fill_manual(
    values = party_cohort_colors,
    guide  = "none"   # 8-entry auto-legend would be messy; explained via subtitle
  ) +
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, by = 20),
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0, 0.02))
  ) +
  labs(
    title    = "დიაგრამა 5.3ბ. პარტიების მხარდაჭერები თაობების მიხედვით",
    subtitle = paste0("მუქი ფერი - 1985 წლამდე დაბადებული; ",
                      "ღია ფერი - 1985 წელს ან მის შემდეგ დაბადებული"),
    x        = NULL,
    y        = "მხარდამჭერების წილი პარტიის შიგნით (%)",
    caption  = paste0("შენიშვნა: შეწონილი პროცენტული წილები. ",
                      "N = 1,186.\nწყარო: TEDS 2024.")
  ) +
  theme_minimal(base_size = 10, base_family = "Sylfaen") +
  theme(
    plot.title         = element_text(face = "bold", size = 10,
                                      hjust = 0,
                                      lineheight = 1.25,
                                      margin = margin(b = 4)),
    plot.title.position = "plot",
    plot.subtitle      = element_text(size = 8, color = "gray30",
                                      hjust = 0,
                                      lineheight = 1.25,
                                      margin = margin(b = 10)),
    plot.caption       = element_text(size = 7.5, color = "gray35",
                                      hjust = 0,
                                      lineheight = 1.4,
                                      margin = margin(t = 10)),
    plot.caption.position = "plot",
    axis.title.y       = element_text(margin = margin(r = 6)),
    # Short labels (KMT/DPP/TPP/ნეიტრალური). Latin party codes never overlap.
    axis.text.x        = element_text(color = "gray20", size = 9),
    axis.text.y        = element_text(color = "gray20"),
    legend.position    = "none",
    panel.grid.major.x = element_blank(),
    panel.grid.minor   = element_blank(),
    panel.grid.major.y = element_line(color = "gray85", linewidth = 0.3)
  )

# Preview in RStudio viewer
print(chart_5_3b)


# ---------------------------------------------------------------------------
# 5. Save (PNG for Word, SVG for archival)
# ---------------------------------------------------------------------------

# Path relative to the `r/` folder: charts go to repo_root/Charts/
out_dir <- "../Charts"
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

## --- 5a. PNG (raster, 300 DPI) - recommended for Word
ggsave(
  filename = file.path(out_dir, "chart_5_3b_within_party_cohort.png"),
  plot     = chart_5_3b,
  device   = "png",
  type     = "cairo",
  dpi      = 300,
  width    = 16,
  height   = 11,
  units    = "cm"
)

## --- 5b. SVG (vector) - for archival / future editing
ggsave(
  filename = file.path(out_dir, "chart_5_3b_within_party_cohort.svg"),
  plot     = chart_5_3b,
  device   = svglite,
  width    = 16,
  height   = 11,
  units    = "cm",
  fix_text_size = FALSE
)

cat("\nSaved:\n",
    "  ", file.path(out_dir, "chart_5_3b_within_party_cohort.png"), "\n",
    "  ", file.path(out_dir, "chart_5_3b_within_party_cohort.svg"), "\n", sep = "")


# ---------------------------------------------------------------------------
# 6. Print the within-party percentages to console - useful for body-text
#    references (e.g., "TPP-ის მხარდამჭერთა X% შედგება ახალგაზრდა თაობისგან").
# ---------------------------------------------------------------------------

cat("\nWithin-party cohort composition (% of each party's supporters):\n")
party_cohort_pct %>%
  select(party, cohort_ge, pct) %>%
  mutate(pct = sprintf("%.1f%%", pct)) %>%
  tidyr::pivot_wider(names_from = cohort_ge, values_from = pct) %>%
  print()

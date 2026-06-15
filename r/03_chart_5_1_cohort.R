# =============================================================================
# Chart 5.1: Party support by birth cohort (grouped bar, Georgian labels)
# =============================================================================
# Output: SVG, 15 cm × 9 cm — fits within Ilia State thesis text column
# (text width = 16.5 cm after standard margins: 2 cm right, 2.5 cm left).
#
# Prerequisite: run 01_setup_and_data.R first so xt_party_cohort is loaded.
# =============================================================================

# install.packages("svglite")   # run once if not yet installed
library(svglite)                # high-quality SVG device

# ---------------------------------------------------------------------------
# 1. Long-format data with row percentages
# ---------------------------------------------------------------------------

cohort_pct <- xt_party_cohort %>%
  rename(cohort = `Cohort \\ Party`) %>%
  pivot_longer(
    cols = c(KMT, DPP, TPP, Neutral),
    names_to = "party",
    values_to = "count"
  ) %>%
  group_by(cohort) %>%
  mutate(pct = 100 * count / sum(count)) %>%
  ungroup()


# ---------------------------------------------------------------------------
# 2. Georgian labels + factor ordering
# ---------------------------------------------------------------------------

cohort_pct <- cohort_pct %>%
  mutate(
    party = factor(party, levels = c("KMT", "DPP", "TPP", "Neutral")),
    cohort_ge = case_when(
      cohort == "Born before 1985"   ~ "1985 წლამდე დაბადებული",
      cohort == "Born 1985 or later" ~ "1985 წელს და შემდეგ დაბადებული"
    ),
    cohort_ge = factor(
      cohort_ge,
      levels = c(
        "1985 წლამდე დაბადებული",
        "1985 წელს და შემდეგ დაბადებული"
      )
    )
  )


# ---------------------------------------------------------------------------
# 3. Party colour palette
# ---------------------------------------------------------------------------
# Standard party colours used in Taiwanese political coverage:
#   KMT     = blue
#   DPP     = green
#   TPP     = teal / cyan
#   Neutral = grey

party_colors <- c(
  KMT     = "#000095",
  DPP     = "#1B9431",
  TPP     = "#28C8C8",
  Neutral = "#7F7F7F"
)


# ---------------------------------------------------------------------------
# 4. Build the chart
# ---------------------------------------------------------------------------

chart_5_1 <- ggplot(cohort_pct,
                    aes(x = cohort_ge, y = pct, fill = party)) +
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
    values = party_colors,
    labels = c(
      KMT     = "კუომინგტანგი",
      DPP     = "დემოკრატიული პროგრესული პარტია",
      TPP     = "თაივანის სახალხო პარტია",
      Neutral = "ნეიტრალური/არ ვიცი/უარი პასუხზე"
    ),
    name = NULL,
    guide = guide_legend(ncol = 1)
  ) +
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, by = 20),
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0, 0.02))
  ) +
  labs(
    title    = "დიაგრამა 5.1. პარტიების მხარდაჭერა თაობების მიხედვით",
    x        = NULL,
    y        = "მხარდამჭერების წილი (%)",
    caption  = "შენიშვნა: შეწონილი პროცენტული წილები. N = 1,186.\nწყარო: TEDS 2024."
  ) +
  theme_minimal(base_size = 10, base_family = "Sylfaen") +
  theme(
    plot.title         = element_text(face = "bold", size = 10,
                                      hjust = 0,
                                      lineheight = 1.25,
                                      margin = margin(b = 10)),
    plot.title.position = "plot",
    plot.caption       = element_text(size = 7.5, color = "gray35",
                                      hjust = 0,
                                      lineheight = 1.4,
                                      margin = margin(t = 10)),
    plot.caption.position = "plot",
    axis.title.y       = element_text(margin = margin(r = 6)),
    axis.text          = element_text(color = "gray20"),
    legend.position    = "top",
    legend.justification = "left",
    legend.margin      = margin(b = 8),
    legend.key.size    = unit(10, "pt"),
    legend.text        = element_text(size = 8.5),
    legend.spacing.x   = unit(8, "pt"),
    legend.spacing.y   = unit(2, "pt"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor   = element_blank(),
    panel.grid.major.y = element_line(color = "gray85", linewidth = 0.3)
  )

# Preview in RStudio viewer
print(chart_5_1)


# ---------------------------------------------------------------------------
# 5. Save as SVG (vector, no resolution loss at any zoom level)
# ---------------------------------------------------------------------------

# Path relative to the `r/` folder: charts go to repo_root/Charts/
out_dir <- "../Charts"
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

## --- 5a. PNG (raster, 300 DPI) — recommended for Word
# PNG is the most reliable format for embedding in Word. Word renders it
# exactly as R produced it, with no font lookup or text reflow.
ggsave(
  filename = file.path(out_dir, "chart_5_1_party_by_cohort.png"),
  plot     = chart_5_1,
  device   = "png",
  type     = "cairo",           # Cairo renderer for crisp anti-aliased text
  dpi      = 300,
  width    = 16,
  height   = 11,
  units    = "cm"
)

## --- 5b. SVG (vector) — for archival / future editing
ggsave(
  filename = file.path(out_dir, "chart_5_1_party_by_cohort.svg"),
  plot     = chart_5_1,
  device   = svglite,
  width    = 16,
  height   = 11,
  units    = "cm",
  fix_text_size = FALSE
)

cat("\nSaved:\n",
    "  ", file.path(out_dir, "chart_5_1_party_by_cohort.png"), "\n",
    "  ", file.path(out_dir, "chart_5_1_party_by_cohort.svg"), "\n", sep = "")

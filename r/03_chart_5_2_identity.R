# =============================================================================
# Chart 5.2: Party support by national identity (grouped bar, Georgian labels)
# =============================================================================
# Output: PNG (300 DPI, Cairo) and SVG, 15 cm × 11 cm
# Same conventions as Chart 5.1:
#   - Georgian labels in the legend (single column at the top)
#   - Y-axis 0–100% with % suffix
#   - Bar value labels inside the bars in bold white, one decimal place
#   - Title left-aligned, anchored to the full plot rectangle
#   - Sylfaen font throughout (matches the thesis body text)
#
# Prerequisite: run 01_setup_and_data.R first so xt_party_identity is loaded.
# =============================================================================

library(svglite)


# ---------------------------------------------------------------------------
# 1. Long-format data with row percentages
# ---------------------------------------------------------------------------

identity_pct <- xt_party_identity %>%
  rename(identity = `Identity \\ Party`) %>%
  pivot_longer(
    cols = c(KMT, DPP, TPP, Neutral),
    names_to = "party",
    values_to = "count"
  ) %>%
  group_by(identity) %>%
  mutate(pct = 100 * count / sum(count)) %>%
  ungroup()


# ---------------------------------------------------------------------------
# 2. Georgian labels + factor ordering
# ---------------------------------------------------------------------------

identity_pct <- identity_pct %>%
  mutate(
    party = factor(party, levels = c("KMT", "DPP", "TPP", "Neutral")),
    identity_ge = case_when(
      identity == "Taiwanese" ~ "თაივანელი",
      identity == "Both"      ~ "ორივე",
      identity == "Chinese"   ~ "ჩინელი"
    ),
    identity_ge = factor(
      identity_ge,
      levels = c("თაივანელი", "ორივე", "ჩინელი")
    )
  )


# ---------------------------------------------------------------------------
# 3. Party colour palette (same as Chart 5.1)
# ---------------------------------------------------------------------------

party_colors <- c(
  KMT     = "#000095",
  DPP     = "#1B9431",
  TPP     = "#28C8C8",
  Neutral = "#7F7F7F"
)


# ---------------------------------------------------------------------------
# 4. Build the chart
# ---------------------------------------------------------------------------

chart_5_2 <- ggplot(identity_pct,
                    aes(x = identity_ge, y = pct, fill = party)) +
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
    title    = "დიაგრამა 5.2. პარტიების მხარდაჭერა ეროვნული იდენტობის მიხედვით",
    x        = NULL,
    y        = "მხარდამჭერების წილი (%)",
    caption  = "შენიშვნა: შეწონილი პროცენტული წილები. N = 1,168.\nწყარო: TEDS 2024."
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

# Preview in RStudio
print(chart_5_2)


# ---------------------------------------------------------------------------
# 5. Save (PNG for Word, SVG for archival)
# ---------------------------------------------------------------------------

# Path relative to the `r/` folder: charts go to repo_root/Charts/
out_dir <- "../Charts"
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

## --- 5a. PNG (raster, 300 DPI) — recommended for Word
ggsave(
  filename = file.path(out_dir, "chart_5_2_party_by_identity.png"),
  plot     = chart_5_2,
  device   = "png",
  type     = "cairo",
  dpi      = 300,
  width    = 16,
  height   = 11,
  units    = "cm"
)

## --- 5b. SVG (vector) — for archival / future editing
ggsave(
  filename = file.path(out_dir, "chart_5_2_party_by_identity.svg"),
  plot     = chart_5_2,
  device   = svglite,
  width    = 16,
  height   = 11,
  units    = "cm",
  fix_text_size = FALSE
)

cat("\nSaved:\n",
    "  ", file.path(out_dir, "chart_5_2_party_by_identity.png"), "\n",
    "  ", file.path(out_dir, "chart_5_2_party_by_identity.svg"), "\n", sep = "")

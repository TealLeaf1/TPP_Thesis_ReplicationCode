# =============================================================================
# Section 5.3 — Predicted-probability charts: shared helpers
# =============================================================================
# Theme, palette, Georgian party legend, save helper, and predictor-column
# auto-detector. Source this file after 01_setup_and_data.R and before any
# individual chart script.
# =============================================================================

library(ggplot2)
library(svglite)

# ---------------------------------------------------------------------------
# Party palette — identical to Charts 5.1 / 5.2 for visual continuity
# ---------------------------------------------------------------------------

party_colors <- c(
  KMT     = "#000095",
  DPP     = "#1B9431",
  TPP     = "#28C8C8",
  Neutral = "#7F7F7F"
)


# ---------------------------------------------------------------------------
# Georgian legend labels — same wording used in Charts 5.1 / 5.2
# ---------------------------------------------------------------------------

party_labels_ge <- c(
  KMT     = "კუომინგტანგი",
  DPP     = "დემოკრატიული პროგრესული პარტია",
  TPP     = "თაივანის სახალხო პარტია",
  Neutral = "ნეიტრალური/არ ვიცი/უარი პასუხზე"
)


# ---------------------------------------------------------------------------
# Shared theme — matches Charts 5.1 / 5.2 exactly so all Chapter 5 figures
# look like one coherent set in the printed thesis.
# ---------------------------------------------------------------------------

pp_theme <- theme_minimal(base_size = 10, base_family = "Sylfaen") +
  theme(
    plot.title           = element_text(face = "bold", size = 10,
                                        hjust = 0,
                                        lineheight = 1.25,
                                        margin = margin(b = 10)),
    plot.title.position  = "plot",
    plot.caption         = element_text(size = 7.5, color = "gray35",
                                        hjust = 0,
                                        lineheight = 1.4,
                                        margin = margin(t = 10)),
    plot.caption.position = "plot",
    axis.title.x         = element_text(margin = margin(t = 6),
                                        lineheight = 1.2),
    axis.title.y         = element_text(margin = margin(r = 6)),
    axis.text            = element_text(color = "gray20"),
    legend.position      = "top",
    legend.justification = "left",
    legend.margin        = margin(b = 8),
    legend.key.size      = unit(10, "pt"),
    legend.text          = element_text(size = 8.5),
    legend.spacing.x     = unit(8, "pt"),
    legend.spacing.y     = unit(2, "pt"),
    panel.grid.major.x   = element_blank(),
    panel.grid.minor     = element_blank(),
    panel.grid.major.y   = element_line(color = "gray85", linewidth = 0.3)
  )


# ---------------------------------------------------------------------------
# Auto-detect the predictor column in a Stata `margins` Excel export
# ---------------------------------------------------------------------------
# Stata's `margins, at(<var> = (...))` exports the predictor values into one
# of the `_at1` ... `_at10` columns; the rest are filled with ".o" or NA.
# This helper finds the right one by skipping placeholder columns.

find_predictor_col <- function(df) {
  at_cols <- grep("^_at[0-9]+$", names(df), value = TRUE)
  for (col in at_cols) {
    vals <- df[[col]]
    if (all(is.na(vals))) next
    # Skip ".o" placeholder columns
    if (is.character(vals) && all(vals == ".o" | is.na(vals))) next
    return(col)
  }
  stop("Could not find predictor column among _at1.._at10. ",
       "Inspect names(df) and glimpse(df) manually.")
}


# ---------------------------------------------------------------------------
# Output folder + save helper
# ---------------------------------------------------------------------------

# Path relative to the `r/` folder of the cloned repo: charts go to repo_root/Charts/
out_dir <- "../Charts"
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

save_pp <- function(plot_obj, basename, width = 16, height = 11) {
  png_path <- file.path(out_dir, paste0(basename, ".png"))
  svg_path <- file.path(out_dir, paste0(basename, ".svg"))

  # PNG (300 DPI Cairo) — recommended for Word
  ggsave(filename = png_path, plot = plot_obj,
         device = "png", type = "cairo", dpi = 300,
         width = width, height = height, units = "cm")

  # SVG (vector) — for archival / future editing
  ggsave(filename = svg_path, plot = plot_obj,
         device = svglite::svglite,
         width = width, height = height, units = "cm",
         fix_text_size = FALSE)

  cat("\nSaved:\n  ", png_path, "\n  ", svg_path, "\n", sep = "")
}


cat("pp helpers loaded: party_colors, party_labels_ge, pp_theme, save_pp, find_predictor_col\n")

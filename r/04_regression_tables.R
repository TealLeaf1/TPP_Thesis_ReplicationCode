# =============================================================================
# Section 5.2: Regression tables in Georgian (flextable → .docx)
# =============================================================================
# Reads the Excel files exported by Stata's v3 .do file and produces three
# publication-ready Word tables, fully translated to Georgian:
#
#   ცხრილი 5.1 — მულტინომიური ლოგისტიკური რეგრესია, KMT საბაზო
#   ცხრილი 5.2 — მულტინომიური ლოგისტიკური რეგრესია, DPP საბაზო
#   ცხრილი 5.3 — ვალდის ერთობლივი ტესტები
#
# Tables 5.1 and 5.2 are organized by hypothesis with section headers, sub-
# headers for categorical variables (showing the base category), and indented
# levels under each categorical variable. Row order follows the Section 5.3
# narrative: H1 → H2 → H3a → H3b → H3c → controls → constant → model fit.
#
# Party abbreviations (KMT, DPP, TPP) stay in Latin per thesis convention.
# Predictor names, column headers, model-fit labels, and footnotes are
# translated to Georgian.
#
# Each table is saved as a separate .docx file in the Charts folder.
#
# Prerequisite: run 01_setup_and_data.R first so reg_kmt, reg_dpp, wald are
# loaded.
# =============================================================================

# install.packages(c("flextable", "officer"))
library(flextable)
library(officer)
library(dplyr)
library(stringr)


# ---------------------------------------------------------------------------
# Display structure: defines row order, grouping, and Georgian labels.
# Each entry has:
#   type   = "section" (bold header) | "subheader" (italic header, e.g. base
#            category label) | "row" (single predictor) | "indent" (level of
#            a categorical, shown indented)
#   key    = Stata coefficient name (only for type %in% c("row", "indent"))
#   label  = Georgian text displayed in the "predictor" column
# ---------------------------------------------------------------------------

display_structure <- list(
  # ---------- H1 ----------
  list(type = "section", label = "H1: თაობა"),
  list(type = "row", key = "post1985",
       label = "1985 წელს ან მის შემდეგ დაბადებული"),

  # ---------- H2 ----------
  list(type = "section", label = "H2: პოლიტიკური სისტემის შეფასება"),
  list(type = "row", key = "fairness",
       label = "სამართლიანობის აღქმის ინდექსი"),
  list(type = "row", key = "trust_index",
       label = "ინსტიტუტებისადმი ნდობის ინდექსი"),
  list(type = "row", key = "dem_perception",
       label = "დემოკრატიის ფუნქციონირების აღქმა"),

  # ---------- H3a ----------
  list(type = "section",   label = "H3a: ყველაზე მნიშვნელოვანი პრობლემა ქვეყანაში"),
  list(type = "subheader", label = "საბაზო: საგარეო/თაივანის სრუტის საკითხი"),
  list(type = "indent", key = "2.issue_cat",
       label = "სოციალურ-ეკონომიკური"),
  list(type = "indent", key = "3.issue_cat",
       label = "შიდაპოლიტიკური"),
  list(type = "indent", key = "4.issue_cat",
       label = "არცერთი/არ ვიცი"),

  # ---------- H3b ----------
  list(type = "section",   label = "H3b: განათლების დონე"),
  list(type = "subheader", label = "საბაზო: საშუალო ან დაბალი"),
  list(type = "indent", key = "2.edu3",
       label = "არასრული/ტექნიკური კოლეჯი"),
  list(type = "indent", key = "3.edu3",
       label = "უნივერსიტეტი ან მაღალი"),

  # ---------- H3c ----------
  list(type = "section",   label = "H3c: ეროვნული იდენტობა და თუნგტუ"),
  list(type = "subheader", label = "ეროვნული იდენტობა (საბაზო: თაივანელი)"),
  list(type = "indent", key = "2.identity3",
       label = "ორივე (თაივანელი და ჩინელი)"),
  list(type = "indent", key = "3.identity3",
       label = "ჩინელი"),
  list(type = "subheader", label = "თუნგტუ (საბაზო: გაერთიანება)"),
  list(type = "indent", key = "2.tondu3_clean",
       label = "სტატუს-კვო"),
  list(type = "indent", key = "3.tondu3_clean",
       label = "დამოუკიდებლობა"),

  # ---------- Controls ----------
  list(type = "section", label = "საკონტროლო ცვლადები"),
  list(type = "subheader", label = "დასაქმება (საბაზო: დაუსაქმებელი)"),
  list(type = "indent", key = "1.employment",
       label = "დასაქმებული"),
  list(type = "subheader", label = "შინამეურნეობის შემოსავალი (საბაზო: დაბალი)"),
  list(type = "indent", key = "2.income4",
       label = "საშუალო"),
  list(type = "indent", key = "3.income4",
       label = "მაღალი"),
  list(type = "indent", key = "4.income4",
       label = "არ ვიცი/უარი"),

  # ---------- Constant ----------
  list(type = "row", key = "_cons",
       label = "მუდმივი (_cons)")
)


# ---------------------------------------------------------------------------
# Helper: format RRR cell as "RRR\n(SE)" with significance stars
# ---------------------------------------------------------------------------

format_cell <- function(rrr, se, p) {
  if (is.na(rrr)) return("")
  stars <- case_when(
    p < .001 ~ "***",
    p < .01  ~ "**",
    p < .05  ~ "*",
    p < .10  ~ "+",
    TRUE     ~ ""
  )
  # Single-line format: RRR*** (SE)  — keeps the cell to one row instead of
  # two, which roughly halves the table height. Both values are preserved.
  sprintf("%.2f%s (%.2f)", rrr, stars, se)
}


# ---------------------------------------------------------------------------
# Process the regression Excel file into a tidy wide table KEYED BY STATA
# coefficient name (NOT Georgian label). Georgian labels are applied later
# inside build_structured_table().
# ---------------------------------------------------------------------------

process_reg <- function(reg_df) {

  # Stata's `putexcel matrix(M), names` splits composite row names
  # ("DPP:post1985") into TWO unnamed columns:
  #   column 1 = equation prefix ("DPP", "TPP", "Neutral_Nonresponse")
  #   column 2 = predictor name ("post1985", "1.edu3", "2.edu3", ...)
  # Base categories (e.g. "1b.identity3") have b = 1 and se = 0; we filter
  # them out below.

  reg_long <- reg_df %>%
    rename(
      equation  = 1,
      predictor = 2,
      rrr  = b,
      se   = se,
      pval = pvalue
    ) %>%
    filter(
      !is.na(rrr),
      !is.na(predictor),
      predictor != "",
      !is.na(se),
      se > 0          # drops base categories (se = 0)
    ) %>%
    mutate(cell = mapply(format_cell, rrr, se, pval)) %>%
    select(equation, predictor, cell)

  reg_wide <- reg_long %>%
    tidyr::pivot_wider(names_from = equation, values_from = cell)

  return(reg_wide)
}


# ---------------------------------------------------------------------------
# Build a structured display table from a wide regression table and the
# display_structure definition. Adds section/subheader rows, indents level
# rows, and reorders to follow the H1 → H2 → H3a → H3b → H3c → controls
# narrative order.
#
# Returns a list with two elements:
#   $df       — the data frame for flextable
#   $row_meta — a character vector parallel to rows: "section" / "subheader"
#               / "row" / "indent" — used downstream to apply per-row styling.
# ---------------------------------------------------------------------------

build_structured_table <- function(tbl_wide, structure_def) {

  # Equation column names (everything except "predictor")
  eq_cols <- setdiff(names(tbl_wide), "predictor")
  n_eq    <- length(eq_cols)
  empty_cells <- rep("", n_eq)

  rows     <- list()
  row_meta <- character(0)

  for (entry in structure_def) {
    if (entry$type == "section") {
      row <- c(entry$label, empty_cells)
    } else if (entry$type == "subheader") {
      row <- c(entry$label, empty_cells)
    } else if (entry$type %in% c("row", "indent")) {
      match_idx <- which(tbl_wide$predictor == entry$key)
      if (length(match_idx) == 1) {
        cell_vals <- as.character(unlist(tbl_wide[match_idx, eq_cols]))
        cell_vals[is.na(cell_vals)] <- ""
      } else {
        cell_vals <- rep("—", n_eq)
      }
      # Indent level labels by prefixing with non-breaking spaces (U+00A0).
      # flextable will render padding too, but the prefix guarantees visible
      # indentation even if cell padding is reset by a Word style.
      label <- if (entry$type == "indent")
        paste0("   ", entry$label) else entry$label
      row <- c(label, cell_vals)
    }
    rows[[length(rows) + 1]] <- row
    row_meta <- c(row_meta, entry$type)
  }

  df <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
  colnames(df) <- c("predictor", eq_cols)

  list(df = df, row_meta = row_meta)
}


# Process both base specifications and build structured tables
tbl_kmt <- process_reg(reg_kmt)
tbl_dpp <- process_reg(reg_dpp)

struct_kmt <- build_structured_table(tbl_kmt, display_structure)
struct_dpp <- build_structured_table(tbl_dpp, display_structure)


# ---------------------------------------------------------------------------
# Model-fit rows (appended at the bottom of each table after a blank divider)
# ---------------------------------------------------------------------------

model_fit_rows <- function(eq_cols) {
  fit_df <- data.frame(
    predictor = c("მოდელის ფიტი",
                  "დაკვირვებების რაოდენობა (N)",
                  "ლოგ-ფსევდო-ალბათობა",
                  "ვალდის χ² (df = 51)",
                  "მაკფადენის Pseudo-R²"),
    stringsAsFactors = FALSE
  )
  # First column for first equation gets values; others empty
  for (i in seq_along(eq_cols)) {
    if (i == 1) {
      fit_df[[eq_cols[i]]] <- c("", "1,104", "−1039.65", "2859.67 ***", "0.305")
    } else {
      fit_df[[eq_cols[i]]] <- c("", "", "", "", "")
    }
  }
  list(df = fit_df,
       row_meta = c("section", "row", "row", "row", "row"))
}

fit_kmt <- model_fit_rows(setdiff(names(tbl_kmt), "predictor"))
fit_dpp <- model_fit_rows(setdiff(names(tbl_dpp), "predictor"))

# Combine substantive structured table with model-fit rows
full_kmt_df       <- bind_rows(struct_kmt$df, fit_kmt$df)
full_kmt_meta     <- c(struct_kmt$row_meta, fit_kmt$row_meta)

full_dpp_df       <- bind_rows(struct_dpp$df, fit_dpp$df)
full_dpp_meta     <- c(struct_dpp$row_meta, fit_dpp$row_meta)


# ---------------------------------------------------------------------------
# Common Georgian footer note
# ---------------------------------------------------------------------------

reg_note_ge <- paste0(
  "შენიშვნა: უჯრედებში წარმოდგენილია ფარდობითი რისკის თანაფარდობები (RRR), ",
  "ფრჩხილებში — სტანდარტული შეცდომები. *** p < .001, ** p < .01, ",
  "* p < .05, + p < .10. სტანდარტული შეცდომები მყარია ",
  "(ხაზოვანი ტეილორის რიგი) და ასახავს პოსტ-სტრატიფიკაციის წონების გავლენას."
)


# ---------------------------------------------------------------------------
# Helper: apply common formatting + per-row styling to a flextable
# ---------------------------------------------------------------------------

style_regression_ft <- function(df, row_meta, header_labels, note) {

  section_idx   <- which(row_meta == "section")
  subheader_idx <- which(row_meta == "subheader")

  ft <- flextable(df) %>%
    set_header_labels(values = header_labels) %>%
    align(j = 1, align = "left", part = "all") %>%
    align(j = 2:ncol(df), align = "center", part = "all") %>%
    font(fontname = "Sylfaen", part = "all") %>%
    # Compact body: 8 pt, header 9 pt; reduces overall table height by ~10%.
    fontsize(size = 8, part = "body") %>%
    fontsize(size = 9, part = "header") %>%
    bold(part = "header") %>%
    border_inner_h(border = fp_border(color = "gray60", width = 0.4)) %>%
    border_outer(border = fp_border(color = "black",  width = 1)) %>%
    set_table_properties(layout = "autofit", width = 1) %>%
    # Reduce vertical cell padding (default ~3 pt → 1 pt).
    padding(padding.top = 1, padding.bottom = 1, part = "body") %>%
    padding(padding.top = 2, padding.bottom = 2, part = "header") %>%
    # Single-line row height target — flextable autosizes around this.
    line_spacing(space = 1.0, part = "all")

  # Section header rows: bold, light grey background
  if (length(section_idx) > 0) {
    ft <- ft %>%
      bold(i = section_idx, part = "body") %>%
      bg(i = section_idx, bg = "#E8E8E8", part = "body") %>%
      padding(i = section_idx, padding.top = 1, padding.bottom = 1,
              part = "body")
  }

  # Subheader rows: italic, slightly lighter grey
  if (length(subheader_idx) > 0) {
    ft <- ft %>%
      italic(i = subheader_idx, j = 1, part = "body") %>%
      bg(i = subheader_idx, bg = "#F5F5F5", part = "body") %>%
      padding(i = subheader_idx, padding.top = 1, padding.bottom = 1,
              part = "body")
  }

  # Footer
  ft <- ft %>%
    add_footer_lines(note) %>%
    fontsize(size = 7, part = "footer") %>%
    italic(part = "footer") %>%
    padding(padding.top = 1, padding.bottom = 1, part = "footer")

  return(ft)
}


# ---------------------------------------------------------------------------
# Build flextables 5.1 (KMT base) and 5.2 (DPP base)
# ---------------------------------------------------------------------------

# KMT-base column labels
header_labels_kmt <- list(
  predictor           = "პრედიქტორი",
  DPP                 = "DPP vs KMT",
  TPP                 = "TPP vs KMT",
  Neutral_Nonresponse = "ნეიტრალური vs KMT"
)

# DPP-base column labels
header_labels_dpp <- list(
  predictor           = "პრედიქტორი",
  KMT                 = "KMT vs DPP",
  TPP                 = "TPP vs DPP",
  Neutral_Nonresponse = "ნეიტრალური vs DPP"
)

ft_5_1 <- style_regression_ft(full_kmt_df, full_kmt_meta,
                              header_labels_kmt, reg_note_ge)
ft_5_2 <- style_regression_ft(full_dpp_df, full_dpp_meta,
                              header_labels_dpp, reg_note_ge)


# ---------------------------------------------------------------------------
# Table 5.3 — Wald joint tests (unchanged structure, just translated)
# ---------------------------------------------------------------------------

wald_label_ge <- c(
  "edu3"          = "განათლება",
  "identity3"     = "ეროვნული იდენტობა",
  "tondu3_clean"  = "თუნგტუ პოზიცია",
  "issue_cat"     = "საკითხის პრიორიტეტი",
  "income4"       = "ოჯახის შემოსავალი"
)

wald_clean <- wald %>%
  filter(!is.na(.[[1]])) %>%
  rename(
    Predictor = 1,
    `χ²`      = 2,
    df        = 3,
    `p-value` = 4
  ) %>%
  mutate(
    Predictor = ifelse(
      Predictor %in% names(wald_label_ge),
      wald_label_ge[Predictor],
      Predictor
    ),
    `χ²`      = sprintf("%.2f", as.numeric(`χ²`)),
    `p-value` = sprintf("%.3f", as.numeric(`p-value`))
  )

ft_5_3 <- flextable(wald_clean) %>%
  set_header_labels(
    Predictor = "პრედიქტორი",
    `χ²`      = "χ²",
    df        = "df",
    `p-value` = "p-მნიშვნელობა"
  ) %>%
  align(j = 1, align = "left",   part = "all") %>%
  align(j = 2:4, align = "center", part = "all") %>%
  font(fontname = "Sylfaen", part = "all") %>%
  fontsize(size = 10, part = "body") %>%
  fontsize(size = 10, part = "header") %>%
  bold(part = "header") %>%
  border_inner_h(border = fp_border(color = "gray60", width = 0.4)) %>%
  border_outer(border = fp_border(color = "black",  width = 1)) %>%
  set_table_properties(layout = "autofit", width = 1) %>%
  add_footer_lines(paste0(
    "შენიშვნა: ვალდის ტესტი აფასებს თითოეული მრავალკატეგორიული პრედიქტორის ",
    "ერთობლივ მნიშვნელოვნებას სამივე განტოლებაში."
  )) %>%
  fontsize(size = 8, part = "footer") %>%
  italic(part = "footer")


# ---------------------------------------------------------------------------
# Save as Word documents
# ---------------------------------------------------------------------------

# Path relative to the `r/` folder: tables go to repo_root/Charts/
out_dir <- "../Charts"
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

save_as_docx(ft_5_1, path = file.path(out_dir, "table_5_1_regression_KMTbase.docx"))
save_as_docx(ft_5_2, path = file.path(out_dir, "table_5_2_regression_DPPbase.docx"))
save_as_docx(ft_5_3, path = file.path(out_dir, "table_5_3_wald_tests.docx"))

cat("\nSaved:\n",
    "  ", file.path(out_dir, "table_5_1_regression_KMTbase.docx"), "\n",
    "  ", file.path(out_dir, "table_5_2_regression_DPPbase.docx"), "\n",
    "  ", file.path(out_dir, "table_5_3_wald_tests.docx"), "\n", sep = "")

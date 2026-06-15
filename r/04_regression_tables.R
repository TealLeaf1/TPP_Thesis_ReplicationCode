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
# Georgian predictor labels (Stata coefficient name → Georgian description)
# ---------------------------------------------------------------------------

predictor_labels_ge <- c(
  # H1
  "post1985"        = "1985 წელს ან მის შემდეგ დაბადებული",
  # H3b — edu3 (base = ჰიგ. სკოლა ან დაბალი)
  "2.edu3"          = "ნაწილობრივი/ტექნიკური კოლეჯი",
  "3.edu3"          = "უნივერსიტეტი ან მაღალი",
  # Control
  "1.employment"    = "დასაქმებული",
  # H2
  "fairness"        = "სამართლიანობის ინდექსი",
  "trust_index"     = "ნდობის ინდექსი",
  "dem_perception"  = "დემოკრატიის ფუნქციონირება",
  # H3c — identity3 (base = თაივანელი)
  "2.identity3"     = "ორივე (თაივანელი და ჩინელი)",
  "3.identity3"     = "ჩინელი",
  # H3c — tondu3_clean (base = გაერთიანება)
  "2.tondu3_clean"  = "სტატუს კვო",
  "3.tondu3_clean"  = "დამოუკიდებლობა",
  # H3a — issue_cat (base = საგარეო/სრუტისგაღმა)
  "2.issue_cat"     = "სოციო-ეკონომიკური",
  "3.issue_cat"     = "შიდაპოლიტიკური",
  "4.issue_cat"     = "არცერთი/არ ვიცი/უარი",
  # Control — income4 (base = დაბალი)
  "2.income4"       = "საშუალო (56K–108K NTD)",
  "3.income4"       = "მაღალი (108K NTD-ზე მეტი)",
  "4.income4"       = "არ ვიცი/უარი/გაუგებარი",
  # Constant
  "_cons"           = "მუდმივი"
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
  sprintf("%.2f%s\n(%.2f)", rrr, stars, se)
}


# ---------------------------------------------------------------------------
# Process the regression Excel file into a tidy long table
# ---------------------------------------------------------------------------
# The Stata output has rows like "DPP:post1985", "DPP:1.edu3", ..., "TPP:...",
# "Neutral_Nonresponse:...". We split each row's name into Equation + Predictor,
# format each cell, then pivot wider so equations become columns.

process_reg <- function(reg_df) {

  # Stata's `putexcel matrix(M), names` splits composite row names
  # ("DPP:post1985") into TWO unnamed columns:
  #   column 1 = equation prefix ("DPP", "TPP", "Neutral_Nonresponse")
  #   column 2 = predictor name ("post1985", "1.edu3", "2.edu3", ...)
  # The remaining columns are: b, se, t (or z), pvalue, ll, ul, df, crit, eform.
  # Base categories (e.g. "1b.identity3") have b = 1 and se = 0 in r(table);
  # we filter them out below.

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
    mutate(
      # Translate predictor names to Georgian; keep original if no match
      predictor_ge = ifelse(
        predictor %in% names(predictor_labels_ge),
        predictor_labels_ge[predictor],
        predictor
      ),
      cell = mapply(format_cell, rrr, se, pval)
    ) %>%
    select(equation, predictor_ge, cell)

  # Pivot to wide format: predictor × equation
  reg_wide <- reg_long %>%
    tidyr::pivot_wider(names_from = equation, values_from = cell) %>%
    rename(predictor = predictor_ge)

  return(reg_wide)
}

# Process both base specifications
tbl_kmt <- process_reg(reg_kmt)
tbl_dpp <- process_reg(reg_dpp)


# ---------------------------------------------------------------------------
# Build flextables
# ---------------------------------------------------------------------------

# Model-fit rows in Georgian (appended at the bottom of each table)
model_fit_kmt <- data.frame(
  predictor = c("დაკვირვებების რაოდენობა (N)",
                "ლოგ-ფსევდო-ალბათობა",
                "ვალდის χ² (df = 51)",
                "მაკფადენის Pseudo-R²"),
  DPP       = c("1,104", "−1039.65", "2859.67 ***", "0.305"),
  TPP       = c("",      "",         "",            ""),
  Neutral_Nonresponse = c("", "", "", ""),
  stringsAsFactors = FALSE
)

# Make sure column names match between data and model fit
names(model_fit_kmt) <- names(tbl_kmt)
tbl_kmt_full <- bind_rows(tbl_kmt, model_fit_kmt)

# Common Georgian footer note for the regression tables
reg_note_ge <- paste0(
  "შენიშვნა: უჯრედებში წარმოდგენილია ფარდობითი რისკის თანაფარდობები (RRR), ",
  "ფრჩხილებში — სტანდარტული შეცდომები. *** p < .001, ** p < .01, ",
  "* p < .05, + p < .10. სტანდარტული შეცდომები მყარია ",
  "(ხაზოვანი ტეილორის რიგი) და ასახავს პოსტ-სტრატიფიკაციის წონების გავლენას."
)

# Build the KMT-base flextable
ft_5_1 <- flextable(tbl_kmt_full) %>%
  set_header_labels(
    predictor           = "პრედიქტორი",
    DPP                 = "DPP vs KMT",
    TPP                 = "TPP vs KMT",
    Neutral_Nonresponse = "ნეიტრალური vs KMT"
  ) %>%
  align(j = 1, align = "left", part = "all") %>%
  align(j = 2:4, align = "center", part = "all") %>%
  font(fontname = "Sylfaen", part = "all") %>%
  fontsize(size = 9, part = "body") %>%
  fontsize(size = 10, part = "header") %>%
  bold(part = "header") %>%
  border_inner_h(border = fp_border(color = "gray60", width = 0.4)) %>%
  border_outer(border = fp_border(color = "black",  width = 1)) %>%
  set_table_properties(layout = "autofit", width = 1) %>%
  add_footer_lines(reg_note_ge) %>%
  fontsize(size = 8, part = "footer") %>%
  italic(part = "footer")

# Build the DPP-base flextable
model_fit_dpp <- data.frame(
  predictor = c("დაკვირვებების რაოდენობა (N)",
                "ლოგ-ფსევდო-ალბათობა",
                "ვალდის χ² (df = 51)",
                "მაკფადენის Pseudo-R²"),
  KMT       = c("1,104", "−1039.65", "2859.65 ***", "0.305"),
  TPP       = c("",      "",         "",            ""),
  Neutral_Nonresponse = c("", "", "", ""),
  stringsAsFactors = FALSE
)
names(model_fit_dpp) <- names(tbl_dpp)
tbl_dpp_full <- bind_rows(tbl_dpp, model_fit_dpp)

ft_5_2 <- flextable(tbl_dpp_full) %>%
  set_header_labels(
    predictor           = "პრედიქტორი",
    KMT                 = "KMT vs DPP",
    TPP                 = "TPP vs DPP",
    Neutral_Nonresponse = "ნეიტრალური vs DPP"
  ) %>%
  align(j = 1, align = "left", part = "all") %>%
  align(j = 2:4, align = "center", part = "all") %>%
  font(fontname = "Sylfaen", part = "all") %>%
  fontsize(size = 9, part = "body") %>%
  fontsize(size = 10, part = "header") %>%
  bold(part = "header") %>%
  border_inner_h(border = fp_border(color = "gray60", width = 0.4)) %>%
  border_outer(border = fp_border(color = "black",  width = 1)) %>%
  set_table_properties(layout = "autofit", width = 1) %>%
  add_footer_lines(reg_note_ge) %>%
  fontsize(size = 8, part = "footer") %>%
  italic(part = "footer")

# Wald tests table — translate predictor names to Georgian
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

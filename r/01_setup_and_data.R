# =============================================================================
# Chapter 5 charts — R setup and data import
# =============================================================================
# This script:
#   1. Loads the libraries used throughout the chart pipeline
#   2. Sets the data directory
#   3. Reads every Excel file produced by TPP_analysis_Main_v3.do
#   4. Performs minimal common cleaning (factor ordering for party labels)
#   5. Prints a structure summary so you can verify everything loaded
#
# Run this script first. After it finishes, the R session will hold all
# the objects needed by the chart scripts (02_charts_5_1.R, etc.).
# =============================================================================


# ---------------------------------------------------------------------------
# 1. Libraries
# ---------------------------------------------------------------------------
# If any of these are not yet installed, run the install.packages line below
# once and then comment it out.

# install.packages(c("readxl", "dplyr", "tidyr", "ggplot2",
#                    "scales", "forcats", "stringr"))

library(readxl)    # read Excel files
library(dplyr)     # data manipulation (mutate, filter, etc.)
library(tidyr)     # reshape long/wide (pivot_longer, pivot_wider)
library(ggplot2)   # charts
library(scales)    # axis formatting (percent, comma, etc.)
library(forcats)   # factor reordering for chart legends
library(stringr)   # string utilities


# ---------------------------------------------------------------------------
# 2. Paths
# ---------------------------------------------------------------------------
# This path is relative to the `r/` folder of the cloned repo.
# Stata's 01_analysis.do writes the Excel files to repo_root/Data/, so from
# the r/ folder we go one level up.

data_dir <- "../Data"

# Helper to compose a full path
fp <- function(file) file.path(data_dir, file)

# Sanity check: list the Excel files Stata wrote
cat("Files in", data_dir, ":\n")
print(list.files(data_dir, pattern = "\\.xlsx$"))


# ---------------------------------------------------------------------------
# 3. Descriptive workbook (multiple sheets)
# ---------------------------------------------------------------------------
# ch5_descriptives.xlsx contains one sheet per variable plus the continuous
# summary, two cross-tabs, and the H2 correlation matrix. Each variable sheet
# has the structure: row 1 = title, row 3 = column headers, rows 4+ = data.

desc_path <- fp("ch5_descriptives.xlsx")

# Inspect what's there
desc_sheets <- excel_sheets(desc_path)
cat("\nSheets in ch5_descriptives.xlsx:\n")
print(desc_sheets)

# Read each per-variable frequency sheet (Code | Label | Frequency | Percent)
read_freq <- function(sheet) {
  read_excel(desc_path, sheet = sheet, skip = 2) %>%
    rename(code = Code, label = Label, freq = Frequency, pct = Percent)
}

dv         <- read_freq("DV")
post1985   <- read_freq("post1985")
edu3       <- read_freq("edu3")
employment <- read_freq("employment")
identity3  <- read_freq("identity3")
tondu3     <- read_freq("tondu3")
issue_cat  <- read_freq("issue_cat")
income4    <- read_freq("income4")

# Continuous summary (fairness, trust, dem_perception) — different structure
continuous <- read_excel(desc_path, sheet = "continuous", skip = 2)

# Two cross-tabs used for Chapter 5.1 descriptive charts
xt_party_cohort   <- read_excel(desc_path, sheet = "xt_party_cohort",   skip = 2)
xt_party_identity <- read_excel(desc_path, sheet = "xt_party_identity", skip = 2)

# H2 correlations
h2_corr <- read_excel(desc_path, sheet = "h2_corr", skip = 2)


# ---------------------------------------------------------------------------
# 4. Regression output
# ---------------------------------------------------------------------------

reg_kmt <- read_excel(fp("ch5_regression_KMTbase.xlsx"), skip = 2)
reg_dpp <- read_excel(fp("ch5_regression_DPPbase.xlsx"), skip = 2)
wald    <- read_excel(fp("ch5_wald_tests.xlsx"),         skip = 2)


# ---------------------------------------------------------------------------
# 5. Predicted-probability files (one per hypothesis)
# ---------------------------------------------------------------------------
# Each file has at minimum: party (string), the focal predictor value,
# _margin, _se, _ci_lb, _ci_ub. Categorical files also have a *_label column.

pp_h1       <- read_excel(fp("pp_h1_cohort.xlsx"))     # H1
pp_fair     <- read_excel(fp("pp_h2_fairness.xlsx"))   # H2
pp_trust    <- read_excel(fp("pp_h2_trust.xlsx"))      # H2
pp_dem      <- read_excel(fp("pp_h2_dem.xlsx"))        # H2
pp_issue    <- read_excel(fp("pp_h3a_issue.xlsx"))     # H3a
pp_edu      <- read_excel(fp("pp_h3b_edu.xlsx"))       # H3b
pp_identity <- read_excel(fp("pp_h3c_identity.xlsx"))  # H3c (identity)
pp_tondu    <- read_excel(fp("pp_h3c_tondu.xlsx"))     # H3c (tondu)


# ---------------------------------------------------------------------------
# 6. Common factor ordering (party labels)
# ---------------------------------------------------------------------------
# Force a consistent KMT - DPP - TPP - Neutral order on every chart's legend.

party_levels <- c("KMT", "DPP", "TPP", "Neutral")

# Apply to every pp data frame that has a 'party' column
pp_h1       <- pp_h1       %>% mutate(party = factor(party, levels = party_levels))
pp_fair     <- pp_fair     %>% mutate(party = factor(party, levels = party_levels))
pp_trust    <- pp_trust    %>% mutate(party = factor(party, levels = party_levels))
pp_dem      <- pp_dem      %>% mutate(party = factor(party, levels = party_levels))
pp_issue    <- pp_issue    %>% mutate(party = factor(party, levels = party_levels))
pp_edu      <- pp_edu      %>% mutate(party = factor(party, levels = party_levels))
pp_identity <- pp_identity %>% mutate(party = factor(party, levels = party_levels))
pp_tondu    <- pp_tondu    %>% mutate(party = factor(party, levels = party_levels))


# ---------------------------------------------------------------------------
# 7. Inspection — verify the structure of each object
# ---------------------------------------------------------------------------

cat("\n========== DESCRIPTIVE FREQUENCY TABLES ==========\n")
cat("\n--- DV (PARTY_4cat) ---\n");          print(dv)
cat("\n--- post1985 ---\n");                 print(post1985)
cat("\n--- identity3 ---\n");                print(identity3)
cat("\n--- issue_cat ---\n");                print(issue_cat)
cat("\n--- continuous (H2 indicators) ---\n"); print(continuous)
cat("\n--- xt_party_cohort ---\n");          print(xt_party_cohort)
cat("\n--- xt_party_identity ---\n");        print(xt_party_identity)
cat("\n--- h2_corr ---\n");                  print(h2_corr)

cat("\n========== PREDICTED-PROBABILITY OBJECTS ==========\n")
cat("\n--- pp_h1 (cohort) ---\n");           glimpse(pp_h1)
cat("\n--- pp_fair ---\n");                  glimpse(pp_fair)
cat("\n--- pp_issue ---\n");                 glimpse(pp_issue)
cat("\n--- pp_identity ---\n");              glimpse(pp_identity)

cat("\n\nSetup complete. Objects loaded:\n")
ls()

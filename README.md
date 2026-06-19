# TPP Thesis — Replication Code

Replication code for the MA thesis **"The Disruption of the Two-Party System in Taiwan: Who Are the Supporters of the Taiwan People's Party?"**, based on the **Taiwan's Election and Democratization Study (TEDS) 2024**.

Author: Teimuraz Kobakhidze
Institution: Ilia State University, MA in Political Science and International Relations
Year: 2026

---

## What the thesis does

The thesis characterizes TPP's supporter base and identifies the factors that distinguish TPP supporters from KMT and DPP supporters. Three dimensions are tested with a weighted multinomial logistic regression on the TEDS 2024 Independence sample (N = 1,104):

1. **Generation** (the post-1985 cohort)
2. **Political-system evaluation** (fairness, institutional trust, democratic functioning)
3. **Position on the established China cleavage** (national identity, the tongtu unification–independence question, and issue-priority alternatives)

---

## Pipeline

```
TEDS 2024 raw data (.dta — not in this repo, see below)
              │
              ▼
   stata/01_analysis.do
   (recodes every variable + runs MNL regressions + exports
    coefficient tables and Wald tests to Excel)
              │
              ▼
   r/01_setup_and_data.R
   (reads the Excel outputs from Stata)
              │
              ▼
   r/02_chart_helpers.R
   (predicted-probability helper functions used by chart scripts)
              │
              ▼
   r/03_chart_5_1 … 5_8.R         r/04_regression_tables.R
   (nine ggplot chart scripts,    (flextable scripts for
    incl. 5.3ბ)                    Tables 5.1, 5.2, 5.3)
```

A single orchestrator script — `r/00_run_all.R` — sources every R script in the correct order and prints a summary of successes / failures at the end. See *Reproducing the analysis* below.

---

## File index

### Stata

| File | Purpose |
|---|---|
| `stata/01_analysis.do` | Recodes raw TEDS 2024 variables (PARTY_4cat, post1985, edu3, fairness, trust_index, dem_perception, identity3, tondu3_clean, issue_cat, income4), runs weighted multinomial logistic regressions with KMT base and DPP base, runs joint Wald tests, exports results to Excel. |

### R

| File | Purpose |
|---|---|
| `r/00_run_all.R` | **Orchestrator.** Sources every script below in the correct order, collects errors and warnings without aborting on a single failure, and prints a pipeline summary at the end. The one-step way to regenerate every chart and table. |
| `r/01_setup_and_data.R` | Loads the Excel files exported by Stata into R as `reg_kmt`, `reg_dpp`, `wald`. |
| `r/02_chart_helpers.R` | Helper functions used by the chart scripts (predicted probabilities, theme, palettes, party labels). |
| `r/03_chart_5_1_cohort.R` | Chart 5.1 — Party support by birth-year cohort (descriptive). |
| `r/03_chart_5_2_identity.R` | Chart 5.2 — Party support by national identity (descriptive). |
| `r/03_chart_5_3_h1_cohort.R` | Chart 5.3 — Predicted probability of party support by cohort (H1). |
| `r/03_chart_5_3b_within_party_cohort.R` | Chart 5.3ბ — Within-party generational composition (descriptive supplement to Chart 5.3, showing what share of each party's supporters belongs to each cohort). |
| `r/03_chart_5_4_h2_system_eval.R` | Chart 5.4 — Predicted probability across the three system-evaluation indicators (H2). |
| `r/03_chart_5_5_h3a_issue.R` | Chart 5.5 — Predicted probability by most-important-issue category (H3a). |
| `r/03_chart_5_6_h3b_edu.R` | Chart 5.6 — Predicted probability by education category (H3b). |
| `r/03_chart_5_7_h3c_identity.R` | Chart 5.7 — Predicted probability by national identity (H3c). |
| `r/03_chart_5_8_h3c_tondu.R` | Chart 5.8 — Predicted probability by tongtu position (H3c). |
| `r/04_regression_tables.R` | Generates Tables 5.1 (KMT-base RRR), 5.2 (DPP-base RRR), and 5.3 (joint Wald tests) as `.docx`. |

---

## Reproducing the analysis

### 1. Obtain the TEDS 2024 data

The data is **not redistributed in this repository**. Download it from the TEDS official website:

http://teds.nccu.edu.tw/

The file used is the **Independence sample**:
`TEDS2024E_indQ.dta`

### 2. Set the data path

You only need to edit **one** line. In `stata/01_analysis.do` near the top:

```stata
global teds_data "TEDS2024E_indQ.dta"   // <-- EDIT: full path to the .dta file
```

Change the value to the full local path of `TEDS2024E_indQ.dta` on your machine.

All other paths in the repo are **relative** and will work as long as you run scripts from the folder they live in:
- Run `stata/01_analysis.do` with Stata's working directory set to `stata/`. It writes Excel outputs to `../Data/` (i.e. the `Data/` folder at the repo root, created automatically).
- Run the R scripts with R's working directory set to `r/`. They read from `../Data/` and write charts and tables to `../Charts/` (also created automatically).

In RStudio, the easiest way: open the script you want to run, then **Session → Set Working Directory → To Source File Location**.

### 3. Run in order

1. **Stata:** run `stata/01_analysis.do`. This produces three Excel files:
   - `ch5_regression_KMTbase.xlsx`
   - `ch5_regression_DPPbase.xlsx`
   - `ch5_wald_tests.xlsx`

2. **R (one-shot):** open `r/00_run_all.R`, set R's working directory to `r/` (in RStudio: *Session → Set Working Directory → To Source File Location*), and `source("00_run_all.R")`. The orchestrator sources every chart and table script in the correct order, catches errors so a single failure does not stop the rest, and prints a summary of successes / failures at the end. Charts go to `../Charts/` as both `.png` and `.svg`; tables go to `../Charts/` as `.docx`.

   **R (manual alternative):** if you prefer to run scripts one at a time, run `r/01_setup_and_data.R` first to load the Excel files into memory, then any chart script (`03_chart_5_*.R`) to produce the corresponding chart, then `r/04_regression_tables.R` for Tables 5.1, 5.2, and 5.3.

---

## Software requirements

- **Stata** (tested in Stata 18; should work in any version ≥ 15 with `mlogit`, `putexcel`, `test`)
- **R** ≥ 4.2
- R packages:
  - `readxl`, `dplyr`, `tidyr`, `stringr` — data handling
  - `ggplot2`, `scales` — charts
  - `flextable`, `officer` — tables to `.docx`
- A Georgian-script font (e.g., Sylfaen) installed for the chart titles and axis labels to render correctly.

---

## Citation

If you use this code or build on the thesis, please cite:

> Kobakhidze, T. (2026). *The Disruption of the Two-Party System in Taiwan: Who Are the Supporters of the Taiwan People's Party?* MA thesis, Ilia State University, Tbilisi.

---

## License

See `LICENSE`.

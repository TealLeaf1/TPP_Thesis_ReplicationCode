clear all
set more off
capture log close

* =============================================================================
* PATHS — edit only the line below before running.
* Set `teds_data` to the full path of your local copy of TEDS2024E_indQ.dta.
* Download the file from http://teds.nccu.edu.tw/ (Independence sample).
*
* All other paths are relative: this script assumes Stata's working directory
* is the `stata/` folder of the cloned repo. Outputs go to ../Data/.
* =============================================================================

global teds_data "TEDS2024E_indQ.dta"   // <-- EDIT: full path to the .dta file


use ///
    PARTY AGE Q1a /// DV
	SEX EDU Q4a Q7a /// Controls
    D1 D2 D4 D5 /// Fairness
    D11a D11b D11c /// Institute Trust Index
    D18 D19 D20 D21 D22 /// Effective Governance Perception Index
    G3 /// Functioning of Democracy Index
    N1a TONDU3 /// Identity/Foreign Policy Position
    J1a Q16 /// Social-economic Issue/Social Economic State
	W /// Weight
    using "${teds_data}", clear

* ===============================================================================
* დამოკიდებული ცვლადი PARTY
* ==============================================================================

* ===============================================================================
* PARTY_4cat === ხუთკადეგორიიანი, ნეიტრალური ხალხი რომ არ დავდროპოთ ეგეთი ალტერნატივა
* ===============================================================================

recode PARTY ///
    (1 2 3 4 = 1) ///                              /// KMT (any intensity)
    (5 6 7 8 = 2) ///                              /// DPP (any intensity)
    (25 26 27 28 = 3) ///                          /// TPP (any intensity)
    (9/24 30 = .) ///                              /// Other parties (NP, PFP, TSU, NPP)
    (29 = 4) ///                                   /// Neutral / nonresponse
    , generate(PARTY_4cat)

label define p4_lbl 1 "KMT" 2 "DPP" 3 "TPP" 4 "Neutral/Nonresponse"
label values PARTY_4cat p4_lbl
label variable PARTY_4cat "Party identification (4-category nominal)"

* ===============================================================================
/// AGE/YEAR of Birth
* ===============================================================================

* Precise Gregorian year
gen year = Q1a + 1911 if Q1a != 95 & !missing(Q1a)
label variable year "Year of birth (Gregorian)"

* === Post-1985 (under 40 in 2024) ===
gen post1985 = .
replace post1985 = 1 if Q1a >= 74 & Q1a < 95   // ROC 74 = 1985
replace post1985 = 0 if Q1a < 74 & Q1a != .
label define post1985_lbl 0 "Born before 1985" 1 "Born 1985 or later"
label values post1985 post1985_lbl
label variable post1985 "Under-40 (post-master-cleavage) cohort"
tab post1985, m

* Regular Age Continious
generate age_regular = 113 - Q1a
replace age_regular = . if age_regular < 20
label variable age_regular "Age Regular continuous"
summarize age_regular


* ===============================================================================
/// Education (Q4a) — 3 categories
* ===============================================================================

recode Q4a ///
    (1/8 = 1) ///                                /// ≤ High school graduate
    (9 10 = 2) ///                               /// Some / Technical college
    (11 12 13 = 3) ///                           /// University or higher
    (90 95 = .) ///                              /// Other / Refuse → missing
    , generate(edu3)

label variable edu3 "Education (3-category)"
label define edu3_lbl ///
    1 "High school or below" ///
    2 "Some/Technical college" ///
    3 "University or higher"
label values edu3 edu3_lbl

tab edu3, missing

* ===============================================================================
/// employed/unemployed from Q7a
* ===============================================================================

recode Q7a ///
    (1 2 3 = 1) ///                  /// Employed (full-time, part-time, marginal)
    (4 5 6 7 8 9 = 0) ///            /// Unemployed (anyone not currently working)
    (95 = .) ///                     /// Refuse → missing
    , generate(employment)

label variable employment "Employed (1=Yes, 0=Unemployed)"
label define employment_lbl 0 "Unemployed" 1 "Employed"
label values employment employment_lbl

tab employment, missing

* ===============================================================================
//// პოლიტიკური სისტემის სამართლიანობის აღქმის ინდექსი
* ===============================================================================

* D1, D2, D4, D5 — 5-category ordinal with ambivalent middle

* D1, D2, D5 — მაღალი რიცხვი == უფრო დადებითი აღქმა
recode D1 (1=1) (2=2) (96 97 98 = 3) (3=4) (4=5) (95 = .), generate(d1_5cat)
recode D2 (1=1) (2=2) (96 97 98 = 3) (3=4) (4=5) (95 = .), generate(d2_5cat)
recode D5 (1=1) (2=2) (96 97 98 = 3) (3=4) (4=5) (95 = .), generate(d5_5cat)
* D4 — შემოსატრიალებელია
recode D4 (4=1) (3=2) (96 97 98 = 3) (2=4) (1=5) (95 = .), generate(d4_5cat)

* === ინდექსი === *
egen fairness = rowmean(d1_5cat d2_5cat d4_5cat d5_5cat)

label define fair5_lbl ///
    1 "Strongly negative view" ///
    2 "Negative view" ///
    3 "Ambivalent/No Clear position" ///
    4 "Positive view" ///
    5 "Strongly positive view"

label values d1_5cat d2_5cat d4_5cat d5_5cat fair5_lbl
label variable d1_5cat "D1 — 5-cat (higher = more positive)"
label variable d2_5cat "D2 — 5-cat (higher = more positive)"
label variable d4_5cat "D4 — 5-cat (higher = more positive)"
label variable d5_5cat "D5 — 5-cat (higher = more positive)"
label variable fairness "System fairness perception (mean of D1, D2, D4-rev, D5; higher = more positive)"

* === Reliability check ===
alpha d1_5cat d2_5cat d4_5cat d5_5cat

* === Verify ===
summarize fairness, detail

* ===============================================================================
* /// ინსტიტუტების ნდობის ინდექსი - D11a, D11b, D11c — შემოსატრიალებელია (მაღალი რიცხვი == უფრო მაღალი ნდობა)
* ===============================================================================

recode D11a (4=1) (3=2) (96 97 98 = 3) (2=4) (1=5) (95 = .), generate(d11a_5cat)
recode D11b (4=1) (3=2) (96 97 98 = 3) (2=4) (1=5) (95 = .), generate(d11b_5cat)
recode D11c (4=1) (3=2) (96 97 98 = 3) (2=4) (1=5) (95 = .), generate(d11c_5cat)

* === Create institutional trust index ===
egen trust_index = rowmean(d11a_5cat d11b_5cat d11c_5cat)

label define trust5_lbl ///
    1 "Do not trust it at all" ///
    2 "Do not trust it very much" ///
    3 "Ambivalent/No clear position" ///
    4 "Trust it somewhat" ///
    5 "Trust it completely"
label values d11a_5cat d11b_5cat d11c_5cat trust5_lbl

label variable d11a_5cat "Trust in Parliament — 5-cat (higher = more trust)"
label variable d11b_5cat "Trust in Government — 5-cat (higher = more trust)"
label variable d11c_5cat "Trust in Judiciary — 5-cat (higher = more trust)"
label variable trust_index "Institutional trust index (mean of D11a, D11b, D11c; higher = more trust)"

* === Reliability check ===
alpha d11a_5cat d11b_5cat d11c_5cat

* === Verify ===
summarize trust_index, detail

* ===============================================================================
* G3 — დემოკრატიის აღქმა (0-10 continuous)
* ===============================================================================

* 0 = Taiwan is not at all democratic; 10 = Taiwan is completely democratic
* Drop all non-substantive responses (95-98) as missing
recode G3 (95 96 97 98 = .), generate(dem_perception)

label variable dem_perception "Perceived democratic functioning (0=not at all, 10=fully democratic)"

* === Verify ===
summarize dem_perception, detail
tab dem_perception, missing

* ===============================================================================
* IDENTITY (Taiwanese / Both / Chinese)
* ===============================================================================
* N1a
* Treat as 3-category nominal
recode N1a (1=1) (2=2) (3=3) (95 98 = .), generate(identity3)

label define identity3lbl ///
    1 "Taiwanese" ///
    2 "Both" ///
    3 "Chinese"
label values identity3 identity3lbl
label variable identity3 "Identity (3-category nominal)"
tab identity3, m

* ===============================================================================
* TONDU3 cleanup: set nonresponse to missing
* ===============================================================================

recode TONDU3 (9 = .), generate(tondu3_clean)

label define tondu3_lbl ///
    1 "Unification" ///
    2 "Status quo" ///
    3 "Independence"
label values tondu3_clean tondu3_lbl
label variable tondu3_clean "Cross-Strait preference (3-category)"
tab tondu3_clean, m

* ===============================================================================
* J1a → issue_cat (4-category:)
* ===============================================================================

* Cat 1 = External / Cross-Strait
* Cat 2 = Social & economic / Welfare
* Cat 3 = Internal political / Governance
* Cat 4 = None / DK / Refuse

recode J1a ///
    (2 3 6 17 18 24 28 35 45 68 69 70 74 75 77 79 = 1) /// External / Cross-Strait
    (1 8 9 10 11 12 13 14 15 16 19 22 23 27 31 32 33 34 36 37 38 39 43 53 55 57 59 61 62 64 66 67 73 80 81 82 83 84 85 87 88 90 92 97 99 100 = 2) /// Social & economic
    (4 5 7 20 21 25 26 29 30 40 41 42 44 46 47 48 49 51 52 54 58 60 63 65 71 72 76 78 86 89 91 93 94 95 96 98 = 3) /// Internal political
    (992 = 4) /// None (substantive: respondent says no important issue)
    (995 998 = 4), /// DK / Refuse
    generate(issue_cat)

label define issue_cat_lbl ///
    1 "External / Cross-Strait" ///
    2 "Social & economic / Welfare" ///
    3 "Internal political / Governance" ///
    4 "None /DK / Refuse"
label values issue_cat issue_cat_lbl
label variable issue_cat "J1a — Most important issue (4-cat coding)"
tab issue_cat, m


* ===============================================================================
* === Q16 → income4 (4-category) ===
* ===============================================================================


* Cat 1 = Low (under NTD 56K) — categories 1-3
* Cat 2 = Middle (NTD 56K-108K) — categories 4-7
* Cat 3 = High (over NTD 108K) — categories 8-10
* Cat 4 = Nonresponse / Uncertain — DK / Refuse / Hard to say grouped

recode Q16 ///
    (1 2 3 = 1) /// Low
    (4 5 6 7 = 2) /// Middle
    (8 9 10 = 3) /// High
    (95 96 98 = 4), ///(DK, Refuse, Hard to say)
    generate(income4)

label define income4_lbl ///
    1 "Low (under NTD 56K)" ///
    2 "Middle (NTD 56K–108K)" ///
    3 "High (over NTD 108K)" ///
    4 "DK / Refuse / Uncertain"
label values income4 income4_lbl
label variable income4 "Monthly household income (4-cat coding)"
tab income4, m


* ===================================================
* New Variables index/list
* ===================================================

* PARTY_8_main PARTY_4cat
* age_regular year_binary
* edu3 edu4 employment
* fairness
* trust_index
* dem_perception
* identity3 tondu3_clean
* issue_cat income4

* ====================================================
* Regression Models (initial — no Excel output)
* ====================================================

*====
mlogit PARTY_4cat post1985 i.edu3  b0.employment fairness trust_index dem_perception b1.identity3 b1.tondu3_clean b1.issue_cat b1.income4 [pweight=W] , base(1)
*====
*===
mlogit PARTY_4cat post1985 i.edu3  b0.employment fairness trust_index dem_perception b1.identity3 b1.tondu3_clean b1.issue_cat b1.income4 [pweight=W] , base(2)
*===




* ============================================================================
* ============================================================================
* CHAPTER 5 OUTPUTS — Excel with value labels (v3)
* Charts produced in R; this script only exports the data tables.
* ============================================================================
* ============================================================================

* --- Send all Chapter 5 Excel outputs to the Data subfolder ---
* (path is relative to the `stata/` folder — outputs go to repo_root/Data/)
capture mkdir "../Data"
cd "../Data"


* ====================================================
* 5.1 Descriptive statistics → Excel with value labels
* ====================================================
* Each sheet has three columns: Code | Label | Frequency
* The label is pulled from the value-label name attached to the variable.

* --- Helper program to write a labeled frequency table to a sheet ---
capture program drop wlabtab
program define wlabtab
    args var sheet title
    putexcel set "ch5_descriptives.xlsx", modify sheet("`sheet'")
    tab `var' [aweight=W], matcell(M) matrow(R)
    local lblname : value label `var'
    local nrows = rowsof(R)
    * Compute weighted total for percentage calculation
    local total = 0
    forvalues i = 1/`nrows' {
        local total = `total' + el(M, `i', 1)
    }
    putexcel A1 = "`title'"
    putexcel A3 = "Code" B3 = "Label" C3 = "Frequency" D3 = "Percent"
    forvalues i = 1/`nrows' {
        local code = el(R, `i', 1)
        if "`lblname'" != "" {
            local lbl : label `lblname' `code'
        }
        else {
            local lbl ""
        }
        local freq = el(M, `i', 1)
        local pct = 100 * `freq' / `total'
        local r = `i' + 3
        putexcel A`r' = `code'
        putexcel B`r' = "`lbl'"
        putexcel C`r' = `freq'
        putexcel D`r' = `pct'
    }
end

* Initialise the workbook
putexcel set "ch5_descriptives.xlsx", replace sheet("DV")

* --- Run for each categorical variable ---
wlabtab PARTY_4cat    "DV"          "DV: PARTY_4cat (weighted)"
wlabtab post1985      "post1985"    "H1: post1985 (weighted)"
wlabtab edu3          "edu3"        "H3b: edu3 (weighted)"
wlabtab employment    "employment"  "Control: employment (weighted)"
wlabtab identity3     "identity3"   "H3c: identity3 (weighted)"
wlabtab tondu3_clean  "tondu3"      "H3c: tondu3_clean (weighted)"
wlabtab issue_cat     "issue_cat"   "H3a: issue_cat (weighted)"
wlabtab income4       "income4"     "Control: income4 (weighted)"

* --- Continuous predictors: weighted descriptive stats ---
putexcel set "ch5_descriptives.xlsx", modify sheet("continuous")
quietly tabstat fairness trust_index dem_perception [aweight=W], ///
    statistics(N mean sd min p25 p50 p75 max) save
mat C = r(StatTotal)'
putexcel A1 = "H2 continuous predictors (weighted)"
putexcel A3 = matrix(C), names

* --- Cross-tab: party support by cohort (with labels) ---
putexcel set "ch5_descriptives.xlsx", modify sheet("xt_party_cohort")
tab post1985 PARTY_4cat [aweight=W], matcell(M)
putexcel A1 = "Party support by cohort (weighted cell counts)"
putexcel A3 = "Cohort \ Party"
putexcel B3 = "KMT" C3 = "DPP" D3 = "TPP" E3 = "Neutral"
putexcel A4 = "Born before 1985"
putexcel A5 = "Born 1985 or later"
putexcel B4 = matrix(M)

* --- Cross-tab: party support by identity (with labels) ---
putexcel set "ch5_descriptives.xlsx", modify sheet("xt_party_identity")
tab identity3 PARTY_4cat [aweight=W], matcell(M)
putexcel A1 = "Party support by identity (weighted cell counts)"
putexcel A3 = "Identity \ Party"
putexcel B3 = "KMT" C3 = "DPP" D3 = "TPP" E3 = "Neutral"
putexcel A4 = "Taiwanese"
putexcel A5 = "Both"
putexcel A6 = "Chinese"
putexcel B4 = matrix(M)

* --- Pearson correlations among H2 indicators ---
putexcel set "ch5_descriptives.xlsx", modify sheet("h2_corr")
pwcorr fairness trust_index dem_perception, sig
matrix C = r(C)
matrix Sig = r(sig)
putexcel A1 = "H2 continuous indicators: Pearson correlations"
putexcel A3 = "Correlations"
putexcel A4 = matrix(C), names
putexcel A12 = "P-values"
putexcel A13 = matrix(Sig), names


* ====================================================
* 5.2 Regression → Excel with RRR + Wald tests + VIF
* ====================================================

mlogit PARTY_4cat post1985 i.edu3 b0.employment fairness trust_index dem_perception ///
    b1.identity3 b1.tondu3_clean b1.issue_cat b1.income4 [pweight=W], base(1) rrr
mat M_kmt = r(table)'
estimates store m_kmt_base

putexcel set "ch5_regression_KMTbase.xlsx", replace
putexcel A1 = "Multinomial logit, KMT (cat. 1) as reference, RRR"
putexcel A3 = matrix(M_kmt), names

mlogit PARTY_4cat post1985 i.edu3 b0.employment fairness trust_index dem_perception ///
    b1.identity3 b1.tondu3_clean b1.issue_cat b1.income4 [pweight=W], base(2) rrr
mat M_dpp = r(table)'
estimates store m_dpp_base

putexcel set "ch5_regression_DPPbase.xlsx", replace
putexcel A1 = "Multinomial logit, DPP (cat. 2) as reference, RRR"
putexcel A3 = matrix(M_dpp), names

* --- Joint Wald tests for multi-category predictors (KMT base) ---
estimates restore m_kmt_base

quietly testparm i.edu3
local p_edu3 = r(p)
local chi2_edu3 = r(chi2)
local df_edu3 = r(df)

quietly testparm i.identity3
local p_id = r(p)
local chi2_id = r(chi2)
local df_id = r(df)

quietly testparm i.tondu3_clean
local p_td = r(p)
local chi2_td = r(chi2)
local df_td = r(df)

quietly testparm i.issue_cat
local p_iss = r(p)
local chi2_iss = r(chi2)
local df_iss = r(df)

quietly testparm i.income4
local p_inc = r(p)
local chi2_inc = r(chi2)
local df_inc = r(df)

putexcel set "ch5_wald_tests.xlsx", replace
putexcel A1 = "Joint Wald tests for multi-category predictors (KMT base)"
putexcel A3 = "Predictor" B3 = "chi2" C3 = "df" D3 = "p-value"
putexcel A4 = "edu3"           B4 = `chi2_edu3'  C4 = `df_edu3'  D4 = `p_edu3'
putexcel A5 = "identity3"      B5 = `chi2_id'    C5 = `df_id'    D5 = `p_id'
putexcel A6 = "tondu3_clean"   B6 = `chi2_td'    C6 = `df_td'    D6 = `p_td'
putexcel A7 = "issue_cat"      B7 = `chi2_iss'   C7 = `df_iss'   D7 = `p_iss'
putexcel A8 = "income4"        B8 = `chi2_inc'   C8 = `df_inc'   D8 = `p_inc'

* --- VIF (Stata window only; copy-paste manually) ---
quietly regress PARTY_4cat post1985 i.edu3 i.employment fairness trust_index dem_perception ///
    i.identity3 i.tondu3_clean i.issue_cat i.income4 [aweight=W]
estat vif


* ====================================================
* 5.3 Predicted probabilities → Excel with party labels
* ====================================================
* Each .xlsx has a "party" column derived from _predict (1=KMT, 2=DPP, 3=TPP,
* 4=Neutral) so R can plot directly without remapping.

quietly mlogit PARTY_4cat post1985 i.edu3 b0.employment fairness trust_index dem_perception ///
    b1.identity3 b1.tondu3_clean b1.issue_cat b1.income4 [pweight=W], base(1)

* --- Helper programs: convert _predict to party name + optional focal label ---
* For CONTINUOUS focal predictors (fairness, trust_index, dem_perception),
* use pp_export_cont. The focal value column already has the actual numeric
* value, no label needed.
* For CATEGORICAL focal predictors (post1985, issue_cat, edu3, identity3,
* tondu3_clean), use pp_export_cat. The program adds a "<var>_label" string
* column with the value-label string (e.g. "Born 1985 or later").

capture program drop pp_export_cont
program define pp_export_cont
    args dtafile xlsxfile
    use "`dtafile'", clear
    gen party = ""
    replace party = "KMT"     if _predict == 1
    replace party = "DPP"     if _predict == 2
    replace party = "TPP"     if _predict == 3
    replace party = "Neutral" if _predict == 4
    order party
    export excel using "`xlsxfile'", firstrow(variables) replace
end

capture program drop pp_export_cat
program define pp_export_cat
    args dtafile xlsxfile focalvar
    use "`dtafile'", clear
    gen party = ""
    replace party = "KMT"     if _predict == 1
    replace party = "DPP"     if _predict == 2
    replace party = "TPP"     if _predict == 3
    replace party = "Neutral" if _predict == 4
    * Decode focal predictor into a labelled string column
    capture decode `focalvar', generate(`focalvar'_label)
    capture order party `focalvar' `focalvar'_label
    export excel using "`xlsxfile'", firstrow(variables) replace
end

* --- H1: cohort (categorical) ---
margins, at(post1985=(0 1)) ///
    predict(outcome(1)) predict(outcome(2)) predict(outcome(3)) predict(outcome(4)) ///
    saving("pp_h1_cohort.dta", replace)
preserve
pp_export_cat "pp_h1_cohort.dta" "pp_h1_cohort.xlsx" post1985
restore

* --- H2: fairness (continuous) ---
margins, at(fairness=(1(0.5)5)) ///
    predict(outcome(1)) predict(outcome(2)) predict(outcome(3)) predict(outcome(4)) ///
    saving("pp_h2_fairness.dta", replace)
preserve
pp_export_cont "pp_h2_fairness.dta" "pp_h2_fairness.xlsx"
restore

* --- H2: trust_index (continuous) ---
margins, at(trust_index=(1(0.5)5)) ///
    predict(outcome(1)) predict(outcome(2)) predict(outcome(3)) predict(outcome(4)) ///
    saving("pp_h2_trust.dta", replace)
preserve
pp_export_cont "pp_h2_trust.dta" "pp_h2_trust.xlsx"
restore

* --- H2: dem_perception (continuous) ---
margins, at(dem_perception=(0(1)10)) ///
    predict(outcome(1)) predict(outcome(2)) predict(outcome(3)) predict(outcome(4)) ///
    saving("pp_h2_dem.dta", replace)
preserve
pp_export_cont "pp_h2_dem.dta" "pp_h2_dem.xlsx"
restore

* --- H3a: issue_cat (categorical) ---
margins, at(issue_cat=(1 2 3 4)) ///
    predict(outcome(1)) predict(outcome(2)) predict(outcome(3)) predict(outcome(4)) ///
    saving("pp_h3a_issue.dta", replace)
preserve
pp_export_cat "pp_h3a_issue.dta" "pp_h3a_issue.xlsx" issue_cat
restore

* --- H3b: edu3 (categorical) ---
margins, at(edu3=(1 2 3)) ///
    predict(outcome(1)) predict(outcome(2)) predict(outcome(3)) predict(outcome(4)) ///
    saving("pp_h3b_edu.dta", replace)
preserve
pp_export_cat "pp_h3b_edu.dta" "pp_h3b_edu.xlsx" edu3
restore

* --- H3c: identity3 (categorical) ---
margins, at(identity3=(1 2 3)) ///
    predict(outcome(1)) predict(outcome(2)) predict(outcome(3)) predict(outcome(4)) ///
    saving("pp_h3c_identity.dta", replace)
preserve
pp_export_cat "pp_h3c_identity.dta" "pp_h3c_identity.xlsx" identity3
restore

* --- H3c: tondu3_clean (categorical) ---
margins, at(tondu3_clean=(1 2 3)) ///
    predict(outcome(1)) predict(outcome(2)) predict(outcome(3)) predict(outcome(4)) ///
    saving("pp_h3c_tondu.dta", replace)
preserve
pp_export_cat "pp_h3c_tondu.dta" "pp_h3c_tondu.xlsx" tondu3_clean
restore


* ============================================================================
* END
* ============================================================================

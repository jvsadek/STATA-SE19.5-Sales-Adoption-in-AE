*==============================================================================*
* Chapter 6 - Method and Analysis
* GenAI sales adoption: reduced, extended UTAUT (PLS-SEM)
* Stata/SE 19.5   |   Revision 3 (fixes from chapter6_analysis_2.log)
* Data: "GenAI Sales Adoption Challenges_November 23, 2026_08.51.xlsx" (Sheet0)
* Requires (once): ssc install plssem, replace
*
* Changes vs. _2:
*   - removed estat vif after bootstrap (VIF now estimated without bootstrap)
*   - estat indirect: max 5 effects per call, 1,000 resamples (runtime)
*   - R2 (near-straight-liner) restored; IJ_3 sensitivity moved to S1
*   - R1 (pilot cases) uses the full IJ_1-IJ_4 block
*   - R5 (investment decision-makers) added
*   - robustness PLS runs use 2,000 resamples
*==============================================================================*
version 19
clear all
set more off
set seed 2026 
cd "C:\Users\z003fm4a\OneDrive - Siemens Energy\Personal_Documents\10_EMBA\WBS\Academics\Disertation\Qualtrics\STATA\Results"
capture log close
log using "chapter6_analysis_5.log", replace text

*------------------------------------------------------------------------------*
* 1. IMPORT AND CLEANING  (Table 6.1)
*------------------------------------------------------------------------------*
* Row 1 = variable names (PE_1, FC_1 ...); row 2 = Qualtrics question text
import excel "GenAI Sales Adoption Challenges_November 23, 2026_08.51.xlsx", ///
    sheet("Sheet0") firstrow allstring clear
drop in 1                                  // drop the question-text row
count                                      // expect 74 records

* Column "Place Holder" (investment decision-maker) imports as PlaceHolder
capture rename PlaceHolder INV

* Give the control variables meaningful names
rename (CT1 CT1_7_TEXT CT2 CT3 CT4 CT4_4_TEXT CT5 CT6 CT6_6_TEXT) ///
       (ROLE ROLE_other EXP GAIEXP BU BU_other VOL TOOLS TOOLS_other)

* Convert numeric columns (Qualtrics text-formatted cells)
destring Status Progress Finished Screening                 ///
         PE_1-PE_4 FC_1-FC_4 TR_1-TR_4 MS_1-MS_4             ///
         AIU_1-AIU_6 SPE_1-SPE_4 AE_1-AE_4 INV IJ_1-IJ_4     ///
         ROLE EXP GAIEXP BU VOL, replace force

* Qualtrics Response Type: 0 = IP address (real), 1 = Survey Preview, 2 = Survey Test
tab Status
gen byte pilot_full = Status == 1 & !missing(IJ_4)   // 3 complete pilot cases (for R1)
keep if Status == 0 | pilot_full
count if Status == 0                       // expect 44 genuine responses

* Screen out non-users (Screening: 1 = Yes, 2 = No)
* Note: one respondent left Screening blank but completed all items -> retained
drop if Screening == 2                     // -4

* Drop responses abandoned before the construct blocks (Progress < 60%)
drop if Progress < 60                      // -5
count if Status == 0                       // expect 35 usable GenAI users

* Flag complete cases for the structural model
egen nmiss = rowmiss(PE_1-PE_4 FC_1-FC_4 TR_1-TR_4 MS_1-MS_4 ///
                     AIU_1-AIU_6 SPE_1-SPE_4 AE_1-AE_4 IJ_1-IJ_4)
gen byte complete = (nmiss == 0)
tab complete if Status == 0                // expect 33 complete

*------------------------------------------------------------------------------*
* 2. SAMPLE PROFILE  (Table 6.2)  - genuine usable respondents (n = 35)
*------------------------------------------------------------------------------*
label define role 1 "Sales management" 2 "Account management" 3 "Business development" ///
                  4 "Technical sales" 5 "Commercial sales" 6 "Sales operations" 7 "Other"
label define exp  1 "<5 years" 2 "5-10 years" 3 "11-15 years" 4 "16-20 years"   // verify vs. questionnaire
label define gai  1 "<3 months" 2 "3-12 months" 3 "1-2 years" 4 ">2 years"
label define bu   1 "Product" 2 "Services" 3 "Solutions" 4 "Others"
label define vol  1 "Disagree" 2 "Neutral" 3 "Agree"
label define yn   1 "Yes" 2 "No"
label values ROLE role
label values EXP exp
label values GAIEXP gai
label values BU bu
label values VOL vol
label values INV yn

foreach v in ROLE EXP GAIEXP BU VOL INV {
    tab `v' if Status == 0
}

* GenAI tools used (multi-select: 1 = Copilot, 2-6 = other options)
forvalues k = 1/6 {
    gen byte tool`k' = strpos("," + TOOLS + ",", ",`k',") > 0 if TOOLS != ""
}
tabstat tool1-tool6 if Status == 0, statistics(sum n)

*------------------------------------------------------------------------------*
* 3. DESCRIPTIVES AND RELIABILITY  (Table 6.3; cross-check Table 6.4)
*------------------------------------------------------------------------------*
preserve
keep if Status == 0 & complete == 1        // main analysis sample, n = 33
count

foreach c in PE FC TR MS AIU SPE AE IJ {
    egen m_`c' = rowmean(`c'_*)
}
tabstat m_PE m_FC m_TR m_MS m_AIU m_SPE m_AE m_IJ, ///
    statistics(mean sd min max n) columns(statistics) format(%4.2f)

foreach c in PE FC TR MS AIU SPE AE IJ {
    display as text _n "Cronbach's alpha: `c'"
    alpha `c'_*, item
}

*------------------------------------------------------------------------------*
* 4-5. PLS-SEM: MEASUREMENT AND STRUCTURAL MODEL  (Tables 6.4-6.5, Fig. 6.1)
*------------------------------------------------------------------------------*
* Main specification: path weighting scheme, 5,000 bootstrap resamples
plssem (PE  > PE_1-PE_4)   (FC > FC_1-FC_4)   (TR > TR_1-TR_4)   ///
       (MS  > MS_1-MS_4)   (AIU > AIU_1-AIU_6)                    ///
       (SPE > SPE_1-SPE_4) (AE > AE_1-AE_4)   (IJ > IJ_1-IJ_4),   ///
       structural(AIU PE FC TR MS, SPE AIU, AE AIU, IJ SPE AE)    ///
       wscheme(path) boot(5000) seed(2026) stats correlate(lv) digits(3)
estimates store main

estat htmt                                 // discriminant validity (HTMT)
estat total                                // direct, indirect and total effects

* Bootstrapped indirect effects (max 5 per call; 1,000 resamples)
estat indirect, effects(SPE AIU FC, SPE AIU PE, SPE AIU MS, AE AIU FC, AE AIU PE) ///
      boot(1000) seed(2026)
estat indirect, effects(IJ SPE AIU, IJ AE AIU) boot(1000) seed(2026)

* VIF: re-estimate without bootstrap
quietly plssem (PE > PE_1-PE_4) (FC > FC_1-FC_4) (TR > TR_1-TR_4)  ///
       (MS > MS_1-MS_4) (AIU > AIU_1-AIU_6) (SPE > SPE_1-SPE_4)     ///
       (AE > AE_1-AE_4) (IJ > IJ_1-IJ_4),                           ///
       structural(AIU PE FC TR MS, SPE AIU, AE AIU, IJ SPE AE) wscheme(path)
estat vif
estimates restore main

* Replication check against the Python estimates (centroid, 2,000 resamples)
plssem (PE  > PE_1-PE_4)   (FC > FC_1-FC_4)   (TR > TR_1-TR_4)   ///
       (MS  > MS_1-MS_4)   (AIU > AIU_1-AIU_6)                    ///
       (SPE > SPE_1-SPE_4) (AE > AE_1-AE_4)   (IJ > IJ_1-IJ_4),   ///
       structural(AIU PE FC TR MS, SPE AIU, AE AIU, IJ SPE AE)    ///
       wscheme(centroid) boot(2000) seed(2026) digits(3)

*------------------------------------------------------------------------------*
* 6. ROBUSTNESS AND SENSITIVITY CHECKS  (Table 6.6)
*------------------------------------------------------------------------------*
* --- R2: exclude the near-straight-liner ---
plssem (PE > PE_1-PE_4) (FC > FC_1-FC_4) (TR > TR_1-TR_4) (MS > MS_1-MS_4) ///
       (AIU > AIU_1-AIU_6) (SPE > SPE_1-SPE_4) (AE > AE_1-AE_4)             ///
       (IJ > IJ_1-IJ_4)                                                     ///
       if ResponseId != "R_4ltbSoWvep6Rqsd",                                ///
       structural(AIU PE FC TR MS, SPE AIU, AE AIU, IJ SPE AE)             ///
       wscheme(path) boot(2000) seed(2026)

* --- S1: IJ without IJ_3 (rho_A > 1 in main model) ---
plssem (PE > PE_1-PE_4) (FC > FC_1-FC_4) (TR > TR_1-TR_4) (MS > MS_1-MS_4) ///
       (AIU > AIU_1-AIU_6) (SPE > SPE_1-SPE_4) (AE > AE_1-AE_4)             ///
       (IJ > IJ_1 IJ_2 IJ_4),                                               ///
       structural(AIU PE FC TR MS, SPE AIU, AE AIU, IJ SPE AE)             ///
       wscheme(path) boot(2000) seed(2026)

* --- R3: OLS on standardised composites, HC3 robust SEs ---
foreach c in PE FC TR MS AIU SPE AE IJ {
    egen z_`c' = std(m_`c')
}
gen byte SERV = (BU == 2) if !missing(BU)

regress z_AIU z_PE z_FC z_TR z_MS, vce(hc3)
estat vif
regress z_SPE z_AIU, vce(hc3)
regress z_AE  z_AIU, vce(hc3)
regress z_IJ  z_SPE z_AE, vce(hc3)

* --- R3b: with controls ---
regress z_AIU z_PE z_FC z_TR z_MS EXP GAIEXP VOL SERV, vce(hc3)
regress z_IJ  z_SPE z_AE EXP GAIEXP, vce(hc3)

* --- Each driver on its own (explains non-significant H3/H4) ---
regress z_AIU z_MS, vce(hc3)
regress z_AIU z_TR, vce(hc3)
correlate m_MS m_FC m_TR

* --- R5: investment decision-makers (INV: 1 = Yes, 2 = No) ---
gen byte DM = (INV == 1) if !missing(INV)
tab DM
tabstat m_IJ IJ_1-IJ_4 m_SPE m_AE, by(DM) statistics(mean n) format(%4.2f)
ranksum m_IJ, by(DM)                                  // Mann-Whitney test
regress z_IJ z_SPE z_AE DM, vce(hc3)                  // DM as control
regress z_IJ z_SPE z_AE if DM == 0, vce(hc3)          // exclude decision-makers
* Note: do not test DM as a moderator (only 3 cases)

* --- Spearman rank correlations (ordinal check) ---
spearman m_FC m_PE m_TR m_MS m_AIU m_SPE m_AE m_IJ, stats(rho p)

* --- Harman's single-factor test (common-method bias) ---
pca PE_1-PE_4 FC_1-FC_4 TR_1-TR_4 MS_1-MS_4 AIU_1-AIU_6 ///
    SPE_1-SPE_4 AE_1-AE_4 IJ_1-IJ_4
* Report the "Proportion" of Comp1 (should be < 0.50)

* --- Full collinearity test (Kock, 2015): VIF > 3.3 flags CMB ---
* Regress a random dependent variable on all construct scores;
* the resulting VIFs are the full-collinearity VIFs.
set seed 2026
gen double u = runiform()
regress u m_PE m_FC m_TR m_MS m_AIU m_SPE m_AE m_IJ
estat vif
drop u

* --- R4: finite population correction (N = 52 invited) ---
gen fpcN = 52
svyset _n, fpc(fpcN)
svy: regress z_AIU z_PE z_FC z_TR z_MS
svy: regress z_SPE z_AIU
svy: regress z_AE  z_AIU
svy: regress z_IJ  z_SPE z_AE
restore

* --- R1: include the 3 complete pilot (preview) responses ---
preserve
keep if complete == 1                      // 33 genuine + 3 pilot = 36
count
plssem (PE > PE_1-PE_4) (FC > FC_1-FC_4) (TR > TR_1-TR_4) (MS > MS_1-MS_4) ///
       (AIU > AIU_1-AIU_6) (SPE > SPE_1-SPE_4) (AE > AE_1-AE_4)             ///
       (IJ > IJ_1-IJ_4),                                                    ///
       structural(AIU PE FC TR MS, SPE AIU, AE AIU, IJ SPE AE)             ///
       wscheme(path) boot(2000) seed(2026)
restore
log close
*==============================================================================*

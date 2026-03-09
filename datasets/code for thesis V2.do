* Close any open logs to prevent errors during re-runs, then start a new log.
cap log close 
log using logfile_Ceren_AND_Dmitri_v2.smcl, replace

cd "/Users/User/Desktop/Thesis/datasets"
use "extmidp23_en.dta", clear


********************************************************************************
**# 1. VARIABLE CREATION, CLEANING & GLOBAL LABELING
********************************************************************************

*Dropping missing data
drop if missing(id) | missing(um) | um==0 | missing(bges) | bges<=0 | missing(um20) | um20==0 | missing(bges20) | bges20<=0

* --- 2022 Dependent Vars ---
* Calculate 2022 total sales and labor productivity, and convert them to natural logs
gen sales22   = um * 1000000
gen l_sales22 = ln(sales22)
gen prod22    = sales22 / bges
gen l_prod22  = ln(prod22)

* --- Replacing top 1% (outliers) ---
* Remove extreme outliers (top 1%) to prevent them from skewing the regression results
sum l_prod22, detail
replace l_prod22 = . if l_prod22 > r(p99)
sum l_sales22, detail
replace l_sales22 = . if l_sales22 > r(p99)

* --- Controls & Lags ---
* Create 2020 baseline variables to control for past performance, and calculate productivity growth ( =(prod22 - prod20) / prod20) )
gen sales20   = um20 * 1000000
gen l_sales20 = ln(sales20)
gen prod20    = sales20 / bges20
gen l_prod20  = ln(prod20)
gen l_emp20   = ln(bges20)
gen prod_growth = (prod22 - prod20) / prod20

* Remove extreme outliers for growth as well
sum prod_growth, detail
replace prod_growth = . if prod_growth > r(p99)

* --- AI & Strategy Categories ---
* Clean the AI variable and categorize firms by their specific AI adoption strategy
replace ki = . if ki == 6
gen ai_any = (ki == 1) if !missing(ki)
gen ai_status = .
replace ai_status = 0 if ai_any == 0
replace ai_status = 1 if ai_any == 1 & kientw == 1
replace ai_status = 2 if ai_any == 1 & kientw == 2
replace ai_status = 3 if ai_any == 1 & kientw == 3

*NEW variable: creation of Experience variable
* 1. Remove the impossible survey codes (0, 1, 207) and "future" adopters (2023, 2024)
replace kiseit = . if kiseit < 1990 | kiseit > 2022
* Calculate the duration
gen ai_duration = 2022 - kiseit if !missing(kiseit) 
replace ai_duration = 0 if ai_any == 0

* --- UNIVERSAL LABELS: Define these ONCE here ---
label define status_lab 0 "Non-User" 1 "Make" 2 "Buy" 3 "Hybrid"
label values ai_status status_lab

label variable l_prod22    "Labour Productivity (2022)"
label variable l_sales22   "Total Turnover (2022)"
label variable prod_growth "Productivity Growth (2020-22)"
label variable ai_any      "AI Adoption"
label variable ai_duration "Years Since AI Introduction"
label variable l_emp20     "Firm Size (Log Employees 2020)"
label variable ost         "Region (1=East, 0=West)"
label variable l_prod20    "Initial Productivity (2020)"
label variable l_sales20   "Initial Turnover (2020)"
label variable pd          "Product Innovation"
label variable pz          "Process Innovation"



********************************************************************************
* 2. DEFINE MASTER SAMPLE 
********************************************************************************

* (To guarantee the exact same firms are used in every regression, we create ONE master sample) 

gen sample_final = 1 if !missing(l_prod22) & !missing(l_prod20) & !missing(prod_growth) ///
                        & !missing(l_sales22) & !missing(l_sales20) ///
                        & !missing(ai_status) & !missing(l_emp20) & !missing(ost) ///
                        & !missing(branche) & !missing(pd) & !missing(pz) & !missing(ai_duration)

						
						
********************************************************************************
* 3. LABELED SUMMARY STATISTICS (Tables 1 & 2)
********************************************************************************

* Note: We show raw data first, then the log-transformed data which is actually used in the regressions

* Step 1: label the Raw Variables 
label variable prod22  "Labour Productivity (Raw, 2022)"
label variable sales22 "Total Turnover (Raw, 2022)"
label variable bges20    "Firm Size (Employees, 2020)"
label variable prod20  "Initial Productivity (Raw, 2020)"
label variable sales20 "Initial Turnover (Raw, 2020)"

* Step 2: define lists of variables for the tables ---
local raw_vars prod22 sales22 prod_growth ai_any bges ost prod20 sales20 pd pz ai_duration
local log_vars l_prod22 l_sales22 prod_growth ai_any l_emp20 ost l_prod20 l_sales20 pd pz ai_duration

* Table 1.1: summary Statistics (RAW DATA)
eststo clear
eststo non_raw: quietly estpost sum `raw_vars' if ai_status==0 & sample_final==1
eststo use_raw: quietly estpost sum `raw_vars' if ai_status>0 & sample_final==1

esttab non_raw use_raw using "table_1.1_raw_desc.rtf", replace cells("mean(fmt(2)) sd(fmt(2))") ///
    label mtitles("Non-User" "AI User") title("Table 1.1: Summary Statistics (Raw Data)") ///
	
esttab non_raw use_raw, cells("mean(fmt(2)) sd(fmt(2))") label mtitles("Non-User" "AI User") title("Table 1.1: Summary Statistics (Raw Data)")

*OUR COMMENT: 1) Suprisngly to us, AI firms are BIGGER, but actually LESS productive per worker. 2) Productivity Growth (2020-22) are practically identical --> AI did not accelerate short term growth 

* Table 1.2: summary Statistics (LOG TRANSFORMED DATA)
eststo non_log: quietly estpost sum `log_vars' if ai_status==0 & sample_final==1
eststo use_log: quietly estpost sum `log_vars' if ai_status>0 & sample_final==1
esttab non_log use_log using "table_1.2_log_desc.rtf", replace cells("mean(fmt(2)) sd(fmt(2))") ///
    label mtitles("Non-User" "AI User") title("Table 1.2: Summary Statistics (Regression Variables)") ///
    addnote("Variable Definitions:" ///
            "Labour/Initial Productivity: Log of sales per worker." ///
            "Total/Initial Turnover: Log of total annual turnover." ///
            "Firm Size: Logarithm of full-time employees." ///
            "Productivity Growth: Percentage growth rate (2020-2022)." ///
            "Innovation: Dummies for new products (pd) or processes (pz) introduced 2020-2022.")
			
esttab non_log use_log, cells("mean(fmt(2)) sd(fmt(2))") label mtitles("Non-User" "AI User") title("Table 1.2: Summary Statistics (Regression Variables)")

* Table 2.1: strategies

* Here we show the raw, unlogged averages broken down by how the firm adopted AI.
eststo clear
eststo make: quietly estpost sum `raw_vars' if ai_status==1 & sample_final==1
eststo buy:  quietly estpost sum `raw_vars' if ai_status==2 & sample_final==1
eststo hyb:  quietly estpost sum `raw_vars' if ai_status==3 & sample_final==1
esttab make buy hyb using "table_2.1_strat_raw.rtf", replace cells("mean(fmt(2)) sd(fmt(2))") ///
    label mtitles("Make" "Buy" "Hybrid") title("Table 2.1: Statistics by Strategy (Raw Data)") ///
    addnote("Note: Displays unlogged values for productivity, turnover, and employees across the three AI strategies")

esttab make buy hyb, cells("mean(fmt(2)) sd(fmt(2))") label mtitles("Make" "Buy" "Hybrid") title("Table 2.1: Statistics by Strategy (Raw Data)")

*OUR COMMENT: A massive 65% of AI adopters rely purely on buying external AI solutions

*NEW comment about regarding tables 1&2 (added AI duration variable): the average AI adopting firm in our sample has only been using the technology for 3.69 years, confirming it is a relatively recent implementation for most. In table 2,firms who build their own AI ("Make") have been doing it the longest (average 5.1 years). Firms that "Buy" AI are more recent adopters (average 3.25 years).


* Table 2.2: strategies
eststo clear
eststo make: quietly estpost sum `log_vars' if ai_status==1 & sample_final==1
eststo buy:  quietly estpost sum `log_vars' if ai_status==2 & sample_final==1
eststo hyb:  quietly estpost sum `log_vars' if ai_status==3 & sample_final==1

esttab make buy hyb, cells("mean(fmt(2)) sd(fmt(2))") label mtitles("Make" "Buy" "Hybrid") title("Table 2.2: Statistics by Strategy (Log Data)")

esttab make buy hyb using "table_2.2_strat.rtf", replace cells("mean(fmt(2)) sd(fmt(2))") ///
    label mtitles("Make" "Buy" "Hybrid") title("Table 2.2: Statistics by Strategy (Log Data)")

	
	
********************************************************************************
* 4. UNIVERSAL REGRESSION TABLES (Tables 3-8)
********************************************************************************

* Use "label" and "nobaselevels" to force clean output for categorical variables
local common_options "label star(* 0.10 ** 0.05 *** 0.01) stats(r2_a N, labels("Adj. R-squared" "Observations")) indicate("Industry FE = *.branche") nobaselevels"

* --- T3 & T4 --- (LABOR PRODUCTIVITY = Does AI make workers more efficient?)

* Table 3: Testing the basic Yes/No impact of AI on Productivity


eststo clear
eststo m5: regress l_prod22 ai_any l_emp20 ost i.branche l_prod20 pd pz if sample_final==1, vce(robust)
esttab m5 using "table_3_prod.rtf", replace `common_options' title("Table 3: Productivity")

*NEW table 3: with AI duration
eststo m5_dur: regress l_prod22 ai_any ai_duration l_emp20 ost i.branche l_prod20 pd pz if sample_final==1, vce(robust)
esttab m5_dur using "table_3_(AI duration)_prod.rtf", replace `common_options' title("Table 3: Productivity with Duration")

*OUR NOTE: the coefficient for ai_any is positive (0.018) but statistically insignificant. Should we be concerned about it? Or we can put it in the way that maybe it is due to productivity paradox?

* Table 4: Testing which specific AI strategy (Make/Buy/Hybrid) works best for productivity
eststo clear
eststo s5: regress l_prod22 ib2.ai_status l_emp20 ost i.branche l_prod20 pd pz if sample_final==1, vce(robust)
esttab s5 using "table_4_prod_strat.rtf", replace `common_options' title("Table 4: Strategies")
*OUR NOTE: there is no significant difference between "Make," "Buy," or "Hybrid" strategies

*NEW table 4: with AI duration
eststo s5_dur: regress l_prod22 ib2.ai_status ai_duration l_emp20 ost i.branche l_prod20 pd pz if sample_final==1, vce(robust)
esttab s5_dur using "table_4_(AI duration)_prod_strat.rtf", replace `common_options' title("Table 4: Strategies with Duration")

* --- T5 & T6  --- (TOTAL TURNOVER / SALES = Does AI help firms make more money?)

* Table 5: Testing the basic Yes/No impact of AI on Total Sales
eststo clear
eststo t5: regress l_sales22 ai_any l_emp20 ost i.branche l_sales20 pd pz if sample_final==1, vce(robust)
esttab t5 using "table_5_sales.rtf", replace `common_options' title("Table 5: Turnover")

*NEW table 5: with AI duration
eststo t5_dur: regress l_sales22 ai_any ai_duration l_emp20 ost i.branche l_sales20 pd pz if sample_final==1, vce(robust)
esttab t5_dur using "table_5_(AI duration)_sales.rtf", replace `common_options' title("Table 5: Turnover with Duration")


* Table 6: Testing which specific AI strategy works best for Total Sales
eststo clear
eststo r5: regress l_sales22 ib2.ai_status l_emp20 ost i.branche l_sales20 pd pz if sample_final==1, vce(robust)
esttab r5 using "table_6_sales_strat.rtf", replace `common_options' title("Table 6: Turnover Strategies")
*OUR NOTE: The specific strategic choice of how to implement AI (in-house vs. outsourced) does not statistically impact total turnover

*NEW table 6: with AI duration
eststo r5_dur: regress l_sales22 ib2.ai_status ai_duration l_emp20 ost i.branche l_sales20 pd pz if sample_final==1, vce(robust)
esttab r5_dur using "table_6_(AI duration)_sales_strat.rtf", replace `common_options' title("Table 6: Turnover Strategies with AI duration")

* --- T7 & T8 (Growth) --- (PRODUCTIVITY GROWTH = Does AI accelerate growth over time?)

* Table 7: Testing the basic Yes/No impact of AI on Productivity Growth (2020-2022)
eststo clear
eststo g5: regress prod_growth ai_any l_emp20 ost i.branche l_prod20 pd pz if sample_final==1, vce(robust)
esttab g5 using "table_7_growth.rtf", replace `common_options' title("Table 7: Growth")
*OUR NOTE:  AI adoption shows no significant correlation with productivity growth rates (p = 0.639). The negative and highly significant coefficient for 2020 productivity (-0.094, p < 0.01) confirms a "catch-up effect," where less productive firms grew faster than their high-performing peers, regardless of their AI status.

*NEW table 7: with AI duration
eststo g5_dur: regress prod_growth ai_any ai_duration l_emp20 ost i.branche l_prod20 pd pz if sample_final==1, vce(robust)
esttab g5_dur using "table_7_(AI duration)_growth.rtf", replace `common_options' title("Table 7: Growth with duration")

* Table 8: Testing which specific AI strategy drives the fastest Growth
eststo clear
eststo gs5: regress prod_growth ib2.ai_status l_emp20 ost i.branche l_prod20 pd pz if sample_final==1, vce(robust)
esttab gs5 using "table_8_growth_strat.rtf", replace `common_options' title("Table 8: Growth Strategies")
*OUR NOTE: : Even if firms are building their own AI infrastructure ("Make"), they do not experience significantly higher growth rates than non-users

*NEW table 8: with AI duration
eststo gs5_dur: regress prod_growth ib2.ai_status ai_duration l_emp20 ost i.branche l_prod20 pd pz if sample_final==1, vce(robust)
esttab gs5_dur using "table_8_growth_(AI adoption)_strat.rtf", replace `common_options' title("Table 8: Growth Strategies with duration")


*NEW note regarding tables 3-8 (added AI duration variable):

/*
- disclaimer: results are with l_emp20 instead of l_emp22 as you suggested

- Table 5: AI had no significant effect on sales. Now, ai_any is significant at the 10% level (p=0.059) after adding l_emp20. Then when we added ai_duration , the ai_any coefficient nearly doubles to 0.060 and became significant at the 5% level (p=0.021)

- Tables 3&7: Even with the cleaner models, AI adoption still doesn't significantly impact 2022 labor productivity or 2020-2022 growth - productivity paradox?
*/

********************************************************************************
* 5. SELECTION BIAS CHECK (Appendix Table A1)
********************************************************************************

use "extmidp23_en.dta", clear

* 1. Recreate all the regression variables
gen sales22     = um * 1000000
gen l_sales22   = ln(sales22)
gen prod22      = sales22 / bges
gen l_prod22    = ln(prod22)
gen sales20     = um20 * 1000000
gen l_sales20   = ln(sales20)
gen prod20      = sales20 / bges20
gen l_prod20    = ln(prod20)
gen prod_growth = (prod22 - prod20) / prod20
gen l_emp20     = ln(bges20)
gen ai_any      = (ki == 1) if ki != 6 & !missing(ki)


gen in_sample = (!missing(um) & um>0 & !missing(bges) & bges>0 & !missing(um20) & !missing(ki))


eststo clear
quietly estpost ttest l_prod22 l_sales22 prod_growth l_prod20 l_sales20 l_emp20 ost pd pz ai_any, by(in_sample)
esttab, cells("mu_1(label(Excluded)) mu_2(label(In_Sample)) b(label(Diff)) p(label(P_Val))") ///
    label nonumber mtitle("Selection Bias Check")

* OUR NOTE: Exactly 8/10 variables have p-values well above 0.05 --> our sample is perfectly representative. For productivity growth the differerence might be so high since we removed outliers. However our data has slightly more Eastern firms than it should have


********************************************************************************
* 6. NEW block: panel data analyses
********************************************************************************

* 6.1. PREPARE 2019 DATA & MERGE WITH 2023

* 1. Load and rename 2019 data
use "extmidp19_en.dta", clear
* Rename financial variables (2019 survey = 2018 data)
rename um um18
rename bges bges18
* Rename AI variables so we can compare them with 2023
rename ki ki19
rename kientw kientw19
rename kiseit kiseit19
* Save a temporary dataset to merge
save "extmidp19_temp.dta", replace

* 2. Load 2023 data and merge
use "extmidp23_en.dta", clear
* Merge 1:1 based on the firm ID
merge 1:1 id using "extmidp19_temp.dta"

* SELECTION BIAS CHECK 

preserve

* 1. Keep ONLY the firms that existed in the 2019 survey
* (_merge == 3 are survivors, _merge == 2 are dropouts)
keep if _merge == 2 | _merge == 3

* 2. Create the grouping variable (1 = Survived to 2023, 0 = Dropped out)
gen survived = (_merge == 3)

* 3. TEMPORARY CLEANING: Drop impossible values ONLY for the 2018 variables
drop if missing(um18) | um18==0 | missing(bges18) | bges18<=0 

* 4. Generate the 2018 baseline variables for the test
gen sales18   = um18 * 1000000
gen l_sales18 = ln(sales18)
gen prod18    = sales18 / bges18
gen l_prod18  = ln(prod18)
gen l_emp18   = ln(bges18)
gen ai_any18  = (ki19 == 1) if ki19 != 6 & !missing(ki19)

replace kiseit19 = . if kiseit19 < 1990 | kiseit19 > 2018
gen ai_duration18 = 2018 - kiseit19 if !missing(kiseit19) 
replace ai_duration18 = 0 if ai_any18 == 0

* 5. Run the T-Test (Comparing 2018 baseline of Dropouts vs Survivors)
eststo clear
estpost ttest l_prod18 l_sales18 l_emp18 ai_any18 ai_duration18, by(survived)
esttab, cells("mu_1(label(Dropouts)) mu_2(label(Survivors)) b(label(Diff)) p(label(P_Val))") ///
    label nonumber mtitle("True Panel Attrition Bias Check")

restore


*NEW NOTE: no statistically significant difference in labor productivity, initial AI adoption rates, or AI experience, however, there is a slight but statistically significant difference in baseline firm size (p=0.0008 and 15% dif) and total turnover (p=0.014 and 14% dif). A difference in natural logs translates roughly to a percentage difference.


* ==============================================================================


* Keep only the firms that successfully merged (present in both 2019 and 2023 waves)
keep if _merge == 3
drop _merge
erase "extmidp19_temp.dta"


* 6.2. DATA CLEANING FOR COMBINED PANEL

* 1. Drop missing data for ALL years (2018, 2020, 2022)
drop if missing(id) | missing(um) | um==0 | missing(bges) | bges<=0 
drop if missing(um20) | um20==0 | missing(bges20) | bges20<=0
drop if missing(um18) | um18==0 | missing(bges18) | bges18<=0

* 2. Create Dependent Variables (2022)
gen sales22   = um * 1000000
gen l_sales22 = ln(sales22)
gen prod22    = sales22 / bges
gen l_prod22  = ln(prod22)

* 3. Create Baseline Variables (2018 - The NEW beginning of the period)
gen sales18   = um18 * 1000000
gen l_sales18 = ln(sales18)
gen prod18    = sales18 / bges18
gen l_prod18  = ln(prod18)
gen l_emp18   = ln(bges18)

* 4. Calculate Long-Term Productivity Growth (2018 to 2022)
gen prod_growth_long = (prod22 - prod18) / prod18

* 5. Remove extreme outliers (Top 1%)
sum l_prod22, detail
replace l_prod22 = . if l_prod22 > r(p99)
sum l_sales22, detail
replace l_sales22 = . if l_sales22 > r(p99)
sum prod_growth_long, detail
replace prod_growth_long = . if prod_growth_long > r(p99)

* 6. Recreate AI Variables and the Duration Fix
replace ki = . if ki == 6
gen ai_any = (ki == 1) if !missing(ki)

gen ai_status = .
replace ai_status = 0 if ai_any == 0
replace ai_status = 1 if ai_any == 1 & kientw == 1
replace ai_status = 2 if ai_any == 1 & kientw == 2
replace ai_status = 3 if ai_any == 1 & kientw == 3

* The AI Duration Fix (Filtering out the impossible survey codes)
replace kiseit = . if kiseit < 1990 | kiseit > 2022
gen ai_duration = 2022 - kiseit if !missing(kiseit) 
replace ai_duration = 0 if ai_any == 0

* 7. Create the Panel Master Sample
gen sample_panel = 1 if !missing(l_prod22) & !missing(l_prod18) & !missing(prod_growth_long) ///
                        & !missing(l_sales22) & !missing(l_sales18) ///
                        & !missing(ai_status) & !missing(l_emp18) & !missing(ost) ///
                        & !missing(branche) & !missing(pd) & !missing(pz) & !missing(ai_duration)

* 6. UNIVERSAL LABELS

* 8.1. Labels for the AI-Strategies
label define status_lab 0 "Non-User" 1 "Make" 2 "Buy" 3 "Hybrid", modify
label values ai_status status_lab

* 8.2. Labels for the variables (Notice we use l_emp18, not l_emp20!)
label variable l_prod22        "Labour Productivity (Log, 2022)"
label variable l_sales22       "Total Turnover (Log, 2022)"
label variable prod_growth_long "Productivity Growth (2018-2022)"
label variable ai_any          "AI Adoption (1=Yes)"
label variable ai_duration     "Years since AI Introduction"
label variable l_emp18         "Baseline Firm Size (Log Empl. 2018)"
label variable l_prod18        "Baseline Productivity (Log 2018)"
label variable l_sales18       "Baseline Turnover (Log 2018)"
label variable ost             "Region (1=East Germany)"
label variable pd              "Product Innovation"
label variable pz              "Process Innovation"

* 8.3. Labels for the raw variables used in Table 11 & 12
label variable prod22          "Labour Productivity (2022)"
label variable sales22         "Total Turnover (2022)"
label variable prod18          "Labour Productivity (2018)"
label variable sales18         "Total Turnover (2018)"
label variable bges            "Full-time Employees"
			
						
* 6.3. PANEL REGRESSIONS (2018-2022)
local common_options "label star(* 0.10 ** 0.05 *** 0.01) stats(r2_a N, labels("Adj. R-squared" "Observations")) indicate("Industry FE = *.branche") nobaselevels"

* Table 9: Long-Term Level Productivity (2022 dependent and 2018 lagged variables)
eststo clear

* Model 1: Are AI users currently at a higher level of performance than non-users?
eststo p_base: regress l_prod22 ai_any l_emp18 ost i.branche l_prod18 pd pz if sample_panel==1, vce(robust)

* Model 2: Adding AI duration variable
eststo p_dur: regress l_prod22 ai_any ai_duration l_emp18 ost i.branche l_prod18 pd pz if sample_panel==1, vce(robust)
esttab p_base p_dur using "table_9_panel_prod.rtf", replace `common_options' ///
    mtitles("Base (2018)" "With AI Duration") title("Table 9: Panel Productivity (2018-2022)")


* Table 10: Long-Term Growth (2018 -> 2022) - panel data analysis
eststo clear
* Model 1: AI pushed them forward faster than everyone else over those 4 years
eststo g_base: regress prod_growth_long ai_any l_emp18 ost i.branche l_prod18 pd pz if sample_panel==1, vce(robust)

* Model 2: Does the speed of that push depend on how much experience (duration) the firm has with AI?
eststo g_dur: regress prod_growth_long ai_any ai_duration l_emp18 ost i.branche l_prod18 pd pz if sample_panel==1, vce(robust)

esttab g_base g_dur using "table_10_panel_growth.rtf", replace `common_options' ///
    mtitles("Growth Base" "Growth + Duration") title("Table 10: Long-Term Growth")

	
* Table 11: Summary Statistics for the Panel Sample (Raw Data)
local panel_vars prod22 sales22 prod_growth_long ai_any bges ost prod18 sales18 ai_duration
eststo clear
eststo non_panel: quietly estpost sum `panel_vars' if ai_status==0 & sample_panel==1
eststo use_panel: quietly estpost sum `panel_vars' if ai_status>0 & sample_panel==1
esttab non_panel use_panel, cells("mean(fmt(2)) sd(fmt(2))") label ///
    mtitles("Non-User" "AI User") title("Table 11: Panel Sample Descriptive Statistics")
	
* Table 12: Statistics by Strategy (Panel Sample - Raw Data)
local strat_vars prod22 sales22 prod_growth_long bges ost prod18 sales18 ai_duration
eststo clear
eststo p_make: quietly estpost sum `strat_vars' if ai_status==1 & sample_panel==1
eststo p_buy:  quietly estpost sum `strat_vars' if ai_status==2 & sample_panel==1
eststo p_hyb:  quietly estpost sum `strat_vars' if ai_status==3 & sample_panel==1
esttab p_make p_buy p_hyb, cells("mean(fmt(2)) sd(fmt(2))") label ///
    mtitles("Make" "Buy" "Hybrid") title("Table 12: Strategy Statistics (Panel Sample)")

	
*NEW note:
/*

Tables 9 & 10 (model 2)
- the coefficient for ai_duration is highly significant (p < 0.01) but it is negative (-0.014 in Level, -0.017 in Growth) -> recent adopters are outperforming early adopters

- Table 9 model 1, just having AI (ai_any) wasn't significant, but in Model 2, once we control for the ai_duration, the coefficient for ai_any jumps to 0.078 and becomes significant at the 10% level (p=0.058).

- l_prod18 in Table 10 is highly significant (p < 0.001) and strongly negative (-0.155) -> firms that had lower productivity in 2018 grew much faster between 2018 and 2022 than firms that were already highly productive

- coefficient for l_emp18 in both Table 9 and Table 10. It is consistently positive and highly significant (p < 0.001) -> having scale, resources, and a large workforce provides an advantage

Table 11:
- In 2018 (prod18), the AI Users were less productive on average (175,247) than Non-Users (182,483), but by 2022 (prod22), the AI Users had overtaken the Non-Users (202,532 vs. 199,417) -> reverse causality is not driving our results

Table 12: 
- we only have 12 firms in the panel that use the "Make" strategy. Q: Is this a problem?
- The high mean and standard deviation for AI Duration within the 'Make' strategy (5.50 ± 9.33) is driven by a single extreme outlier firm reporting an introduction year of 1990

*/


cap log close

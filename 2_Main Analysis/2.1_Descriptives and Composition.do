*******************************************************************************************************************************************************************************************
*** Title: Descriptives - in-work poverty by skill level and sector, before and after transfers; composition skill x sector
*** Aim: Tables for the descriptive section (before the models)
***   PART A: Sample and in-work poverty rates by year (pre, post, pp difference, relative change)
***   PART B: In-work poverty by skill level, sector and their grouped versions (pre, post, pp and %), with svy confidence intervals
***   PART C: Composition skill x sector (shares within sector and within skill level, unweighted cell N, cells < 50 flagged)
***   PART D: In-work poverty by skill x sector cell (exploratory, cell N reported)
***   PART E: Sample characteristics by skill level
*** Input: $OUT/ISCOxNACE_Analysis.dta (script 1.4)
*** Output: $OUT/2.1_Descriptives_log.txt, sheets 2.1_* in $OUT/Results_2.1_Descriptives.xlsx
*** Rates in % of employees (weighted with RB050); differences post minus pre in pp and in % of the pre-transfer rate
*******************************************************************************************************************************************************************************************

capture log close
clear all
set more off

if "$SILC" == "" global SILC "/Users/anna/Library/Mobile Documents/com~apple~CloudDocs/1. Oxford/EU-SILC"
if "$OUT" == "" global OUT "/Users/anna/Desktop/USB/ISCO#NACE"

log using "$OUT/2.1_Descriptives_log.txt", text replace

use "$OUT/ISCOxNACE_Analysis.dta", clear
svyset hh_cl [pw=dwt], vce(linearized)
gen byte one = 1


*******************************************************************************************************************************************************************************************
*** PART A: Sample and rates by year
*******************************************************************************************************************************************************************************************

di _n(2) as result "=================== PART A: Sample and IWP by year ==================="

tab year if s_main == 1

preserve
keep if s_main == 1
collapse (rawsum) n=one pop=dwt (mean) pre=iwp_pre post=iwp_post [pw=dwt], by(year)
replace pre = 100 * pre
replace post = 100 * post
gen double diff_pp = post - pre
gen double diff_pct = 100 * (post / pre - 1)
format pre post diff_pp diff_pct %9.2f
format pop %14.0fc
list, noobs abbreviate(10) separator(0)
capture noisily export excel using "$OUT/Results_2.1_Descriptives.xlsx", sheet("2.1_A_by_year") sheetreplace firstrow(variables)
restore

di _n as result "--- Pooled rates with 95% CI (svy) ---"
svy, subpop(s_main): mean iwp_pre iwp_post


*******************************************************************************************************************************************************************************************
*** PART B: IWP by skill level and sector (pooled 2018-2024)
*******************************************************************************************************************************************************************************************

di _n(2) as result "=================== PART B: IWP by skill level and sector ==================="

foreach g in skill_level sector skill_broad sector_g {
    di _n as result "--- `g' ---"
    preserve
    keep if s_main == 1
    collapse (rawsum) n=one pop=dwt (mean) pre=iwp_pre post=iwp_post [pw=dwt], by(`g')
    quietly sum pop
    gen double share = 100 * pop / r(sum)
    replace pre = 100 * pre
    replace post = 100 * post
    gen double diff_pp = post - pre
    gen double diff_pct = 100 * (post / pre - 1)
    format share pre post diff_pp diff_pct %9.2f
    format pop %14.0fc
    list, noobs abbreviate(10) separator(0)
    capture noisily export excel using "$OUT/Results_2.1_Descriptives.xlsx", sheet("2.1_B_`g'") sheetreplace firstrow(variables)
    restore
    svy, subpop(s_main): mean iwp_pre iwp_post, over(`g')
}


*******************************************************************************************************************************************************************************************
*** PART C: Composition skill x sector
*** share_in_sector = % of the sector's employees at each skill level; share_in_skill = % of a skill level's employees in each sector
*******************************************************************************************************************************************************************************************

di _n(2) as result "=================== PART C: Composition skill x sector ==================="

tab sector skill_level if s_main == 1 [aw=dwt], row nofreq
tab sector skill_level if s_main == 1 [aw=dwt], col nofreq
tab sector skill_level if s_main == 1

preserve
keep if s_main == 1
collapse (rawsum) n=one pop=dwt (mean) pre=iwp_pre post=iwp_post [pw=dwt], by(sector skill_level)
bysort sector: egen double pop_sec = total(pop)
bysort skill_level: egen double pop_sk = total(pop)
gen double share_in_sector = 100 * pop / pop_sec
gen double share_in_skill = 100 * pop / pop_sk
replace pre = 100 * pre
replace post = 100 * post
gen double diff_pp = post - pre
gen double diff_pct = 100 * (post / pre - 1)
gen byte small_cell = (n < 50)
drop pop_sec pop_sk
format share_in_sector share_in_skill pre post diff_pp diff_pct %9.2f
format pop %14.0fc
sort sector skill_level
list sector skill_level n share_in_sector share_in_skill small_cell, noobs abbreviate(14) sepby(sector)
capture noisily export excel using "$OUT/Results_2.1_Descriptives.xlsx", sheet("2.1_C_composition") sheetreplace firstrow(variables)
restore

* Cramer's V of skill level and sector (strength of the overlap)
tab sector skill_level if s_main == 1, V


*******************************************************************************************************************************************************************************************
*** PART D: IWP by skill x sector cell (exploratory; cells with n < 50 are not interpreted)
*******************************************************************************************************************************************************************************************

di _n(2) as result "=================== PART D: IWP by skill x sector cell ==================="

table sector skill_level if s_main == 1 [aw=dwt], statistic(mean iwp_pre) nformat(%9.3f mean)
table sector skill_level if s_main == 1 [aw=dwt], statistic(mean iwp_post) nformat(%9.3f mean)
* (the cell values are also in sheet 2.1_C_composition: pre, post, diff_pp, diff_pct)


*******************************************************************************************************************************************************************************************
*** PART E: Sample characteristics by skill level (weighted shares in %)
*******************************************************************************************************************************************************************************************

di _n(2) as result "=================== PART E: Sample characteristics ==================="

foreach v in sex citizen contract ftpt hours_cat hh_type region educ3 year {
    di _n as result "--- `v' by skill level (column %) ---"
    tab `v' skill_level if s_main == 1 [aw=dwt], col nofreq
}
table skill_level if s_main == 1 [aw=dwt], statistic(mean dag) statistic(sd dag) nformat(%9.2f mean sd)

di as result "=== FERTIG ==="
log close

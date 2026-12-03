*******************************************************************************************************************************************************************************************
*** Title: Main models - skill level and sector, before and after social transfers
*** Aim: Logit models M1-M6 for both outcomes on the same sample; predictive margins by skill level and sector
***   M1: skill level + year FE                M2: sector + year FE                 M3: skill level + sector + year FE (main comparison)
***   M4: M3 + job characteristics (contract, weekly hours, full-/part-time months)
***   M5: M4 + socio-demographics (age, age squared, sex, citizenship, region NUTS 1)
***   M6: M5 + household type (household composition drives needs and transfer entitlements, see paper)
*** Reported per model and outcome:
***   - predicted IWP rate (%) by group, contrast to the reference level in pp and % (reference: skill 4 = high, sector 2 = Industry)
***   - dispersion across groups: population-weighted SD of the group rates (pp) and CV (% of the mean), see 0_Programs.do
***   - adjusted Wald F of the group dummies: reported for continuity with earlier drafts only, NOT used to compare skill with sector or pre with post
***     (depends on df, sample size and prevalence)
***   - odds ratio tables (LaTeX) for the appendix
*** Formal pre/post comparison: script 2.4 (stacked model). Predictive strength (AUC, dominance): script 2.3
*** Input: $OUT/ISCOxNACE_Analysis.dta
*** Output: $OUT/2.2_Main_Models_log.txt, sheets 2.2_* in Results_2.2_Main_Models.xlsx, Table_OR_pre.tex / Table_OR_post.tex
*******************************************************************************************************************************************************************************************

capture log close
clear all
set more off

* Install missing packages (needs internet once)
capture which estout
if _rc ssc install estout

if "$SILC" == "" global SILC "/Users/anna/Library/Mobile Documents/com~apple~CloudDocs/1. Oxford/EU-SILC"
if "$OUT" == "" global OUT "/Users/anna/Desktop/USB/ISCO#NACE"
if "$CODE" == "" global CODE "/Users/anna/Documents/GitHub/IWP-ISCOxNACE"

log using "$OUT/2.2_Main_Models_log.txt", text replace

capture confirm file "$CODE/0_Programs.do"
if _rc {
    di as error "0_Programs.do not found in $CODE - set global CODE (top of 0_Master.do or of this script) to the folder of your copy of the repository"
    exit 601
}
do "$CODE/0_Programs.do"

use "$OUT/ISCOxNACE_Analysis.dta", clear
svyset hh_cl [pw=dwt], vce(linearized)

********************************************************************************
* Model specifications
********************************************************************************

local ctrl_job "i.contract i.hours_cat i.ftpt"
local ctrl_demo "c.dag##c.dag i.sex i.citizen i.region"
local ctrl_hh "i.hh_type"

local m1 "i.skill_level ib2018.year"
local m2 "ib2.sector ib2018.year"
local m3 "i.skill_level ib2.sector ib2018.year"
local m4 "`m3' `ctrl_job'"
local m5 "`m4' `ctrl_demo'"
local m6 "`m5' `ctrl_hh'"

********************************************************************************
* Results files
********************************************************************************

tempname ph ps
tempfile res_prof res_sum
postfile `ph' str6 model str10 outcome str12 group double(level share p p_se pp pp_se rel rel_se) using `res_prof', replace
postfile `ps' str6 model str10 outcome str12 group double(n F df1 df2 pF mean sd sd_se cv cv_se) using `res_sum', replace

********************************************************************************
* Estimation
********************************************************************************

foreach y in iwp_pre iwp_post {
    forvalues m = 1/6 {
        di _n(2) as result "=================== `y' - M`m': `m`m'' ==================="
        svy, subpop(s_main): logit `y' `m`m'', or
        estimates store m`m'_`y'
        local n = e(N_sub)
        if inlist(`m', 1, 3, 4, 5, 6) {
            quietly testparm i.skill_level
            local F = r(F)
            local df1 = r(df)
            local df2 = r(df_r)
            local pF = r(p)
            grp_profile, group(skill_level) sample(s_main) ref(4) model("M`m'") outcome("`y'") posthandle(`ph')
            post `ps' ("M`m'") ("`y'") ("skill") (`n') (`F') (`df1') (`df2') (`pF') (r(mean)) (r(sd)) (r(sd_se)) (r(cv)) (r(cv_se))
        }
        if inlist(`m', 2, 3, 4, 5, 6) {
            quietly testparm i.sector
            local F = r(F)
            local df1 = r(df)
            local df2 = r(df_r)
            local pF = r(p)
            grp_profile, group(sector) sample(s_main) ref(2) model("M`m'") outcome("`y'") posthandle(`ph')
            post `ps' ("M`m'") ("`y'") ("sector") (`n') (`F') (`df1') (`df2') (`pF') (r(mean)) (r(sd)) (r(sd_se)) (r(cv)) (r(cv_se))
        }
    }
}

postclose `ph'
postclose `ps'

********************************************************************************
* Odds ratio tables (appendix)
********************************************************************************

esttab m1_iwp_pre m2_iwp_pre m3_iwp_pre m4_iwp_pre m5_iwp_pre m6_iwp_pre using "$OUT/Table_OR_pre.tex", eform se star(* 0.05 ** 0.01 *** 0.001) label stats(N_sub, labels("N")) drop(*.year) booktabs replace
esttab m1_iwp_post m2_iwp_post m3_iwp_post m4_iwp_post m5_iwp_post m6_iwp_post using "$OUT/Table_OR_post.tex", eform se star(* 0.05 ** 0.01 *** 0.001) label stats(N_sub, labels("N")) drop(*.year) booktabs replace

********************************************************************************
* Export and overview
********************************************************************************

use `res_prof', clear
format share p p_se pp pp_se rel rel_se %9.3f
capture noisily export excel using "$OUT/Results_2.2_Main_Models.xlsx", sheet("2.2_profiles") sheetreplace firstrow(variables)

use `res_sum', clear
format F mean sd sd_se cv cv_se %9.3f
format pF %9.4f
list model outcome group n F df1 mean sd cv, noobs abbreviate(10) sepby(model)
capture noisily export excel using "$OUT/Results_2.2_Main_Models.xlsx", sheet("2.2_summary") sheetreplace firstrow(variables)

di as result "=== FERTIG ==="
log close

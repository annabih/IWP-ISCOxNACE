*******************************************************************************************************************************************************************************************
*** Title: Formal pre/post comparison - stacked model
*** Aim: Test of H3 (transfers reduce the skill gradient more than the sector gradient) on the probability scale
***   Each employee enters twice (pre-transfer and post-transfer outcome); both rows share the household cluster, so the svy standard errors
***   account for the dependence. Model: iwp on post x (skill level, sector, controls). Joint predictive margins pre and post.
***   PART A: Dispersion test (program stack_change, 0_Programs.do) for M3-M6, logit and linear probability model:
***           SD by skill and by sector pre and post (pp), CV, skill gap elementary minus high (pp, ratio), changes (pp and %),
***           rel_diff = relative change of the skill SD minus relative change of the sector SD (H3: negative),
***           ratio = SD sector / SD skill (H3: rises after transfers)
***   PART B: Transfer effect by group: pre/post change of the predicted IWP rate per skill level and sector (pp and %), M3 logit
*** Input: $OUT/ISCOxNACE_Analysis.dta
*** Output: $OUT/2.4_Stacked_log.txt, sheets 2.4_* in Results_2.4_Stacked.xlsx
*******************************************************************************************************************************************************************************************

capture log close
clear all
set more off

if "$SILC" == "" global SILC "/Users/anna/Library/Mobile Documents/com~apple~CloudDocs/1. Oxford/EU-SILC"
if "$OUT" == "" global OUT "/Users/anna/Desktop/USB/ISCO#NACE"
if "$CODE" == "" global CODE "/Users/anna/Documents/GitHub/IWP-ISCOxNACE"

log using "$OUT/2.4_Stacked_log.txt", text replace

capture confirm file "$CODE/0_Programs.do"
if _rc {
    di as error "0_Programs.do not found in $CODE - set global CODE (top of 0_Master.do or of this script) to the folder of your copy of the repository"
    exit 601
}
do "$CODE/0_Programs.do"

use "$OUT/ISCOxNACE_Analysis.dta", clear

* Age enters as dag and dag2 (instead of c.dag##c.dag) because the controls are interacted with post; the predictive margins are identical
local ctrl_job "i.contract i.hours_cat i.ftpt"
local ctrl_demo "c.dag c.dag2 i.sex i.citizen i.region"
local ctrl_hh "i.hh_type"

make_stack, sample(s_main) prevar(iwp_pre) postvar(iwp_post)


*******************************************************************************************************************************************************************************************
*** PART A: Dispersion test
*******************************************************************************************************************************************************************************************

di _n(2) as result "=================== PART A: Dispersion test, stacked model ==================="

tempname pc
tempfile res_stack
postfile `pc' str40 label str12 measure double(est se n) using `res_stack', replace

stack_change, posthandle(`pc') label("M3 logit") controls("i.year")
stack_change, posthandle(`pc') label("M4 logit") controls("i.year `ctrl_job'")
stack_change, posthandle(`pc') label("M5 logit") controls("i.year `ctrl_job' `ctrl_demo'")
stack_change, posthandle(`pc') label("M6 logit") controls("i.year `ctrl_job' `ctrl_demo' `ctrl_hh'")
stack_change, posthandle(`pc') label("M3 LPM") controls("i.year") lpm
stack_change, posthandle(`pc') label("M6 LPM") controls("i.year `ctrl_job' `ctrl_demo' `ctrl_hh'") lpm

postclose `pc'


*******************************************************************************************************************************************************************************************
*** PART B: Transfer effect by group (M3 logit): predicted IWP pre and post, change in pp and %
*******************************************************************************************************************************************************************************************

di _n(2) as result "=================== PART B: Transfer effect by group ==================="

tempname pg rb rV
tempfile res_grp
postfile `pg' str12 group double(level p0 p0_se p1 p1_se d_pp d_pp_se d_rel d_rel_se) using `res_grp', replace

quietly svy, subpop(s_stack): logit iwp i.post##(i.skill_level ib2.sector i.year)
quietly margins post#skill_level post#sector, subpop(s_stack) vce(unconditional) post
estimates store mg_groups

foreach g in skill_level sector {
    quietly levelsof `g' if s_stack == 1, local(levs)
    foreach l of local levs {
        estimates restore mg_groups
        mg_name, avar(post) aval(0) gvar(`g') gval(`l')
        local n0 "`r(name)'"
        mg_name, avar(post) aval(1) gvar(`g') gval(`l')
        local n1 "`r(name)'"
        local p0 = 100 * _b[`n0']
        local p0_se = 100 * _se[`n0']
        local p1 = 100 * _b[`n1']
        local p1_se = 100 * _se[`n1']
        quietly lincom 100 * (_b[`n1'] - _b[`n0'])
        local d = r(estimate)
        local d_se = r(se)
        quietly nlcom (rel: 100 * (_b[`n1'] / _b[`n0'] - 1))
        matrix `rb' = r(b)
        matrix `rV' = r(V)
        post `pg' ("`g'") (`l') (`p0') (`p0_se') (`p1') (`p1_se') (`d') (`d_se') (`rb'[1, 1]) (sqrt(`rV'[1, 1]))
        di as text %-12s "`g'" " " %3.0f `l' ": pre " %6.2f `p0' "  post " %6.2f `p1' "  diff " %7.2f `d' " pp  rel " %7.1f `rb'[1, 1] " %"
    }
}
postclose `pg'


********************************************************************************
* Export
********************************************************************************

use `res_stack', clear
format est se %9.3f
list label measure est se, noobs abbreviate(12) sepby(label)
capture noisily export excel using "$OUT/Results_2.4_Stacked.xlsx", sheet("2.4_A_dispersion") sheetreplace firstrow(variables)

use `res_grp', clear
format p0 p0_se p1 p1_se d_pp d_pp_se d_rel d_rel_se %9.3f
capture noisily export excel using "$OUT/Results_2.4_Stacked.xlsx", sheet("2.4_B_by_group") sheetreplace firstrow(variables)

di as result "=== FERTIG ==="
log close

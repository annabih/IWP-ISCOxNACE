*******************************************************************************************************************************************************************************************
*** Title: Predictive strength of skill level and sector - discriminatory accuracy (AUC) and dominance analysis
*** Aim: Second reading of "stronger predictor": how well does group membership separate poor from non-poor employees?
***   PART A: AUC (Harrell's c, area under the ROC curve) of year-only, skill-only, sector-only, skill + sector, full model (M6),
***           M6 without skill, M6 without sector; differences with SE (same outcome, same sample) - somersd with pweights and household clusters
***           AUC does not depend on the prevalence of the outcome, so pre and post can be compared descriptively (Pepe et al. 2004; Merlo 2018)
***   PART B: Optional cluster bootstrap for the pre/post change of (AUC sector - AUC skill)
***   PART C: Dominance analysis of McFadden's pseudo R2 (Azen and Traxel 2009; Luchman 2021): general dominance statistics for the sets
***           skill, sector, job characteristics, socio-demographics, household type; year FE in all models
***           Standardised statistics (share of the full-model R2) are compared between pre and post
*** Note: Sector has 12 dummies, skill 3: more categories can capture more variation. The AUC differences and the dominance shares are therefore
***   also reported for skill_broad versus sector_g (3 vs 6 groups) as a check
*** Input: $OUT/ISCOxNACE_Analysis.dta
*** Output: $OUT/2.3_Predictive_Strength_log.txt, sheets 2.3_* in Results_2.3_AUC_Dominance.xlsx
*** Requires: somersd, domin (ssc)
*******************************************************************************************************************************************************************************************

capture log close
clear all
set more off

* Install missing packages (needs internet once)
capture which somersd
if _rc ssc install somersd
capture which domin
if _rc ssc install domin

if "$SILC" == "" global SILC "/Users/anna/Library/Mobile Documents/com~apple~CloudDocs/1. Oxford/EU-SILC"
if "$OUT" == "" global OUT "/Users/anna/Desktop/USB/ISCO#NACE"

local do_boot 0
local boot_reps 200

log using "$OUT/2.3_Predictive_Strength_log.txt", text replace

use "$OUT/ISCOxNACE_Analysis.dta", clear
svyset hh_cl [pw=dwt], vce(linearized)

local ctrl_job "i.contract i.hours_cat i.ftpt"
local ctrl_demo "c.dag##c.dag i.sex i.citizen i.region"
local ctrl_hh "i.hh_type"
local full "i.skill_level ib2.sector ib2018.year `ctrl_job' `ctrl_demo' `ctrl_hh'"
local full_nosk "ib2.sector ib2018.year `ctrl_job' `ctrl_demo' `ctrl_hh'"
local full_nose "i.skill_level ib2018.year `ctrl_job' `ctrl_demo' `ctrl_hh'"


*******************************************************************************************************************************************************************************************
*** PART A: AUC
*******************************************************************************************************************************************************************************************

di _n(2) as result "=================== PART A: AUC (Harrell's c) ==================="

tempname pa
tempfile res_auc
postfile `pa' str10 outcome str24 measure double(est se lo hi) using `res_auc', replace

foreach y in iwp_pre iwp_post {
    di _n as result "--- `y' ---"
    quietly svy, subpop(s_main): logit `y' ib2018.year
    predict double pr_yr if s_main == 1, pr
    quietly svy, subpop(s_main): logit `y' i.skill_level ib2018.year
    predict double pr_sk if s_main == 1, pr
    quietly svy, subpop(s_main): logit `y' ib2.sector ib2018.year
    predict double pr_se if s_main == 1, pr
    quietly svy, subpop(s_main): logit `y' i.skill_level ib2.sector ib2018.year
    predict double pr_ss if s_main == 1, pr
    quietly svy, subpop(s_main): logit `y' i.skill_broad ib2018.year
    predict double pr_skb if s_main == 1, pr
    quietly svy, subpop(s_main): logit `y' i.sector_g ib2018.year
    predict double pr_seg if s_main == 1, pr
    quietly svy, subpop(s_main): logit `y' `full'
    predict double pr_full if s_main == 1, pr
    quietly svy, subpop(s_main): logit `y' `full_nosk'
    predict double pr_nosk if s_main == 1, pr
    quietly svy, subpop(s_main): logit `y' `full_nose'
    predict double pr_nose if s_main == 1, pr

    somersd `y' pr_yr pr_sk pr_se pr_ss pr_skb pr_seg pr_full pr_nosk pr_nose if s_main == 1 [pw=dwt], transf(c) cluster(hh_cl)

    local crit = invnormal(0.975)
    foreach v in pr_yr pr_sk pr_se pr_ss pr_skb pr_seg pr_full pr_nosk pr_nose {
        local e = _b[`v']
        local s = _se[`v']
        post `pa' ("`y'") ("AUC `v'") (`e') (`s') (`e' - `crit' * `s') (`e' + `crit' * `s')
    }

    * Differences (same outcome, same sample): incremental AUC over year FE, sector minus skill, net contributions in the full model
    local d1 "pr_sk - pr_yr"
    local d2 "pr_se - pr_yr"
    local d3 "pr_se - pr_sk"
    local d4 "pr_seg - pr_skb"
    local d5 "pr_full - pr_nosk"
    local d6 "pr_full - pr_nose"
    local d7 "pr_nosk - pr_nose"
    local l1 "skill over year"
    local l2 "sector over year"
    local l3 "sector minus skill"
    local l4 "sector_g minus skill_broad"
    local l5 "net skill (full model)"
    local l6 "net sector (full model)"
    local l7 "net sector minus net skill"
    forvalues k = 1/7 {
        quietly lincom `d`k''
        post `pa' ("`y'") ("`l`k''") (r(estimate)) (r(se)) (r(estimate) - `crit' * r(se)) (r(estimate) + `crit' * r(se))
        di as text %-28s "`l`k''" %8.4f r(estimate) " (SE " %6.4f r(se) ")"
    }
    drop pr_*
}

postclose `pa'
preserve
use `res_auc', clear
format est se lo hi %9.4f
list, noobs abbreviate(12) sepby(outcome)
capture noisily export excel using "$OUT/Results_2.3_AUC_Dominance.xlsx", sheet("2.3_A_AUC") sheetreplace firstrow(variables)
restore


*******************************************************************************************************************************************************************************************
*** PART B: Optional cluster bootstrap of the pre/post change in (AUC sector - AUC skill)
*** Point estimates with pweights (identical to svy); resampling of household clusters
*******************************************************************************************************************************************************************************************

capture program drop auc_gap_boot
program define auc_gap_boot, rclass
    foreach y in iwp_pre iwp_post {
        quietly logit `y' i.skill_level ib2018.year if s_main == 1 [pw=dwt]
        quietly predict double b_sk if s_main == 1, pr
        quietly logit `y' ib2.sector ib2018.year if s_main == 1 [pw=dwt]
        quietly predict double b_se if s_main == 1, pr
        quietly somersd `y' b_sk b_se if s_main == 1 [pw=dwt], transf(c)
        return scalar gap_`y' = _b[b_se] - _b[b_sk]
        drop b_sk b_se
    }
    return scalar change = return(gap_iwp_post) - return(gap_iwp_pre)
end

if `do_boot' == 1 {
    di _n(2) as result "=================== PART B: Bootstrap (AUC sector - AUC skill), pre vs post ==================="
    preserve
    keep if s_main == 1
    bootstrap gap_pre=r(gap_iwp_pre) gap_post=r(gap_iwp_post) change=r(change), reps(`boot_reps') cluster(hh_cl) seed(20261201) nodots: auc_gap_boot
    restore
}


*******************************************************************************************************************************************************************************************
*** PART C: Dominance analysis (McFadden pseudo R2), year FE in all models
*******************************************************************************************************************************************************************************************

di _n(2) as result "=================== PART C: Dominance analysis ==================="

* Dummy sets (domin works with plain variables)
quietly tab skill_level if s_main == 1, gen(skd_)
quietly tab sector if s_main == 1, gen(sed_)
quietly tab year if s_main == 1, gen(yrd_)
quietly tab skill_broad if s_main == 1, gen(skb_)
quietly tab sector_g if s_main == 1, gen(seg_)
foreach stub in cod hod ftd sxd cid rgd hhd {
    capture drop `stub'_*
}
quietly tab contract if s_main == 1, gen(cod_)
quietly tab hours_cat if s_main == 1, gen(hod_)
quietly tab ftpt if s_main == 1, gen(ftd_)
quietly tab sex if s_main == 1, gen(sxd_)
quietly tab citizen if s_main == 1, gen(cid_)
quietly tab region if s_main == 1, gen(rgd_)
quietly tab hh_type if s_main == 1, gen(hhd_)

* Base categories dropped: skill 4 (high), sector 2 (Industry), first level of all other variables
unab skall : skd_*
local skbase "skd_4"
local sklist : list skall - skbase
unab seall : sed_*
local sebase "sed_2"
local selist : list seall - sebase
foreach stub in yrd skb seg cod hod ftd sxd cid rgd hhd {
    unab all_`stub' : `stub'_*
    gettoken first_`stub' rest_`stub' : all_`stub'
}
local skblist "`rest_skb'"
local seglist "`rest_seg'"
local yrlist "`rest_yrd'"
local joblist "`rest_cod' `rest_hod' `rest_ftd'"
local demolist "dag dag2 `rest_sxd' `rest_cid' `rest_rgd'"
local hhlist "`rest_hhd'"

foreach y in iwp_pre iwp_post {
    di _n as result "--- `y': skill and sector only (year FE in all models) ---"
    capture noisily domin `y' if s_main == 1 [pw=dwt], reg(logit) fitstat(e(r2_p)) sets((`sklist') (`selist')) all(`yrlist')
    di _n as result "--- `y': skill_broad and sector_g only (3 vs 6 groups) ---"
    capture noisily domin `y' if s_main == 1 [pw=dwt], reg(logit) fitstat(e(r2_p)) sets((`skblist') (`seglist')) all(`yrlist')
    di _n as result "--- `y': all sets ---"
    capture noisily domin `y' if s_main == 1 [pw=dwt], reg(logit) fitstat(e(r2_p)) sets((`sklist') (`selist') (`joblist') (`demolist') (`hhlist')) all(`yrlist')
}

di as result "=== FERTIG ==="
log close

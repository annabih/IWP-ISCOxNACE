*******************************************************************************************************************************************************************************************
*** Title: Predictive strength of skill level and sector - discriminatory accuracy (AUC) and dominance analysis
*** Aim: Second reading of "stronger predictor": how well does group membership separate poor from non-poor employees?
***   PART A: AUC (Harrell's c, area under the ROC curve) of year-only, skill-only (M1a), sector-only (M1b), skill + sector (M1), main model (M3),
***           M3 without skill, M3 without sector, M3 without both; differences with SE (same outcome, same sample) - somersd with pweights and
***           household clusters. Net contribution = AUC of M3 minus AUC of M3 without the dimension (net of demographics and household, not of the
***           job characteristics, which are mechanisms; see script 3.2)
***           AUC does not depend on the prevalence of the outcome, so pre and post can be compared descriptively (Pepe et al. 2004; Merlo 2018)
***   PART B: Optional cluster bootstrap for the pre/post change of (AUC sector - AUC skill)
***   PART C: Dominance analysis of McFadden's pseudo R2 (Azen and Traxel 2009; Luchman 2021), general dominance statistics:
***           C1 skill vs sector, year FE in all models (gross)       C2 skill_broad vs sector_g (3 vs 6 groups)
***           C3 skill vs sector, year FE, demographics and household in all models (net, main)
***           C4 four sets: skill, sector, demographics, household; year FE in all models
***           The job characteristics are not a competing set: they are partly a consequence of sector and skill
***           Compared between pre and post: share of each set in the fit that the sets add to the variables in all() (share_sets, %)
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

* Main model M3: skill + sector + year + demographics + household (see script 2.2)
local ctrl_demo "c.dag##c.dag i.sex i.citizen i.region"
local ctrl_hh "i.hh_type i.other_earn3"
local full "i.skill_level ib2.sector ib2018.year `ctrl_demo' `ctrl_hh'"
local full_nosk "ib2.sector ib2018.year `ctrl_demo' `ctrl_hh'"
local full_nose "i.skill_level ib2018.year `ctrl_demo' `ctrl_hh'"
local full_ctrl "ib2018.year `ctrl_demo' `ctrl_hh'"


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
    quietly svy, subpop(s_main): logit `y' `full_ctrl'
    predict double pr_ctrl if s_main == 1, pr

    * pr_full = M3 (main model), pr_nosk / pr_nose = M3 without skill / sector, pr_ctrl = M3 without both
    somersd `y' pr_yr pr_sk pr_se pr_ss pr_skb pr_seg pr_full pr_nosk pr_nose pr_ctrl if s_main == 1 [pw=dwt], transf(c) cluster(hh_cl)

    local crit = invnormal(0.975)
    foreach v in pr_yr pr_sk pr_se pr_ss pr_skb pr_seg pr_full pr_nosk pr_nose pr_ctrl {
        local e = _b[`v']
        local s = _se[`v']
        post `pa' ("`y'") ("AUC `v'") (`e') (`s') (`e' - `crit' * `s') (`e' + `crit' * `s')
    }

    * Differences (same outcome, same sample): incremental AUC over year FE, sector minus skill, net contributions in the main model M3
    local d1 "pr_sk - pr_yr"
    local d2 "pr_se - pr_yr"
    local d3 "pr_se - pr_sk"
    local d4 "pr_seg - pr_skb"
    local d5 "pr_full - pr_nosk"
    local d6 "pr_full - pr_nose"
    local d7 "pr_nosk - pr_nose"
    local d8 "pr_full - pr_ctrl"
    local l1 "skill over year"
    local l2 "sector over year"
    local l3 "sector minus skill"
    local l4 "sector_g minus skill_broad"
    local l5 "net skill (M3)"
    local l6 "net sector (M3)"
    local l7 "net sector minus net skill (M3)"
    local l8 "skill + sector over controls (M3)"
    forvalues k = 1/8 {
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

* dom_post: general dominance statistics (e(b)) of the last domin run, one row per set
*   std = standardised statistic of domin (e(std)); share_sets = statistic / sum over the sets, i.e. share of the fit that the sets add to the
*   variables in all() (the general dominance statistics sum to this increment, so the shares are comparable between pre and post)
capture program drop dom_post
program define dom_post
    syntax , POSThandle(name) OUTcome(string) SPEC(string) SETNames(string)
    tempname b s
    matrix `b' = e(b)
    local k = colsof(`b')
    local hasstd = 0
    capture matrix `s' = e(std)
    if _rc == 0 local hasstd = 1
    local fit = e(fitstat_o)
    local bsum = 0
    forvalues j = 1/`k' {
        local bsum = `bsum' + `b'[1, `j']
    }
    forvalues j = 1/`k' {
        local nm : word `j' of `setnames'
        local sv = .
        if `hasstd' == 1 local sv = `s'[1, `j']
        local shs = 100 * `b'[1, `j'] / `bsum'
        post `posthandle' ("`outcome'") ("`spec'") ("`nm'") (`b'[1, `j']) (`sv') (`shs') (`fit')
        di as text %-22s "`spec'" %-14s "`nm'" " general dominance " %9.5f `b'[1, `j'] "   share of the sets " %6.1f `shs' " %"
    }
end

* Dummy sets (domin works with plain variables)
quietly tab skill_level if s_main == 1, gen(skd_)
quietly tab sector if s_main == 1, gen(sed_)
quietly tab year if s_main == 1, gen(yrd_)
quietly tab skill_broad if s_main == 1, gen(skb_)
quietly tab sector_g if s_main == 1, gen(seg_)
foreach stub in sxd cid rgd hhd oed {
    capture drop `stub'_*
}
quietly tab sex if s_main == 1, gen(sxd_)
quietly tab citizen if s_main == 1, gen(cid_)
quietly tab region if s_main == 1, gen(rgd_)
quietly tab hh_type if s_main == 1, gen(hhd_)
quietly tab other_earn3 if s_main == 1, gen(oed_)

* Base categories dropped: skill 4 (high), sector 2 (Industry), first level of all other variables
unab skall : skd_*
local skbase "skd_4"
local sklist : list skall - skbase
unab seall : sed_*
local sebase "sed_2"
local selist : list seall - sebase
foreach stub in yrd skb seg sxd cid rgd hhd oed {
    unab all_`stub' : `stub'_*
    gettoken first_`stub' rest_`stub' : all_`stub'
}
local skblist "`rest_skb'"
local seglist "`rest_seg'"
local yrlist "`rest_yrd'"
local demolist "dag dag2 `rest_sxd' `rest_cid' `rest_rgd'"
local hhlist "`rest_hhd' `rest_oed'"

tempname pd
tempfile res_dom
postfile `pd' str10 outcome str28 spec str14 set double(gendom std share_sets fit_overall) using `res_dom', replace

foreach y in iwp_pre iwp_post {
    di _n as result "--- `y': C1 skill vs sector (year FE in all models, gross) ---"
    capture noisily domin `y' if s_main == 1 [pw=dwt], reg(logit) fitstat(e(r2_p)) sets((`sklist') (`selist')) all(`yrlist')
    if _rc == 0 dom_post, posthandle(`pd') outcome("`y'") spec("C1 gross") setnames("skill sector")
    di _n as result "--- `y': C2 skill_broad vs sector_g (3 vs 6 groups) ---"
    capture noisily domin `y' if s_main == 1 [pw=dwt], reg(logit) fitstat(e(r2_p)) sets((`skblist') (`seglist')) all(`yrlist')
    if _rc == 0 dom_post, posthandle(`pd') outcome("`y'") spec("C2 broad vs groups") setnames("skill_broad sector_g")
    di _n as result "--- `y': C3 skill vs sector, year FE, demographics and household in all models (net, main) ---"
    capture noisily domin `y' if s_main == 1 [pw=dwt], reg(logit) fitstat(e(r2_p)) sets((`sklist') (`selist')) all(`yrlist' `demolist' `hhlist')
    if _rc == 0 dom_post, posthandle(`pd') outcome("`y'") spec("C3 net (M3)") setnames("skill sector")
    di _n as result "--- `y': C4 four sets (skill, sector, demographics, household), year FE in all models ---"
    capture noisily domin `y' if s_main == 1 [pw=dwt], reg(logit) fitstat(e(r2_p)) sets((`sklist') (`selist') (`demolist') (`hhlist')) all(`yrlist')
    if _rc == 0 dom_post, posthandle(`pd') outcome("`y'") spec("C4 four sets") setnames("skill sector demography household")
}

postclose `pd'
use `res_dom', clear
format gendom std fit_overall %9.5f
format share_sets %9.2f
list, noobs abbreviate(12) sepby(outcome spec)
capture noisily export excel using "$OUT/Results_2.3_AUC_Dominance.xlsx", sheet("2.3_C_dominance") sheetreplace firstrow(variables)

di as result "=== FERTIG ==="
log close

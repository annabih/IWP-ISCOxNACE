*******************************************************************************************************************************************************************************************
*** Title: Which transfers reduce in-work poverty, and for whom? Shapley decomposition of the pre/post change by transfer type
*** Aim: Splits the change from iwp_pre to iwp_post - overall, by skill level, by sector, and in the dispersion across the groups - into the
***   contributions of six types of social transfers (old-age and survivor benefits are part of the pre-transfer income, as in iwp_pre):
***     fam    family and child allowances (HY050)                unemp  unemployment benefits (PY090)
***     socx   social assistance, social exclusion n.e.c. (HY060) hous   housing allowances (HY070)
***     sick   sickness and disability benefits (PY120, PY130)    oth    education allowances (PY140) and remainder
***   Net amount per type: HY020 - HY022 split in proportion to the gross components (script 1.4), so HY022 + all six types = HY020
***   For each of the 2^6 = 64 subsets S of types: counterfactual income HY022 + types in S, equivalised (HX050), monthly, against the same
***   threshold as iwp_pre and iwp_post (60 % of the median disposable income, script 1.3). The empty set reproduces iwp_pre, the full set iwp_post
***   Shapley value of type k for a statistic T (Shorrocks 2013): phi_k = sum over S without k of |S|! (K - |S| - 1)! / K! x [T(S + k) - T(S)].
***   The six values add up exactly to T(all) - T(none) and do not depend on an order of the types (unlike sequential decompositions)
***   Also reported: first-euro effect T({k}) - T(none) and last-euro effect T(all) - T(all without k)
***   Statistics T (weighted, descriptive): IWP rate overall, by skill level and by sector; skill gap elementary minus high; population-weighted
***   SD of the group rates by skill level and by sector; ratio SD sector / SD skill
***   Raw rates without controls; the model-based pre/post tests are in scripts 2.4 and 2.5
***   Sheet 3.3_amounts: mean net transfer per type (equivalised, EUR per month) and share of persons in receiving households, by group
*** Input: $OUT/ISCOxNACE_Analysis.dta
*** Output: $OUT/3.3_Shapley_log.txt, sheets 3.3_* in Results_3.3_Transfer_Shapley.xlsx
*******************************************************************************************************************************************************************************************

capture log close
clear all
set more off

if "$SILC" == "" global SILC "/Users/anna/Library/Mobile Documents/com~apple~CloudDocs/1. Oxford/EU-SILC"
if "$OUT" == "" global OUT "/Users/anna/Desktop/USB/ISCO#NACE"

log using "$OUT/3.3_Shapley_log.txt", text replace

use "$OUT/ISCOxNACE_Analysis.dta", clear
keep if s_main == 1

local types "fam unemp socx hous sick oth"
local K : word count `types'
local NS = 2^`K'
local last = `NS' - 1

* Group labels for the output
forvalues l = 1/4 {
    local lab_sk`l' : label (skill_level) `l'
}
quietly levelsof sector, local(selev)
foreach g of local selev {
    local lab_se`g' : label (sector) `g'
}


*******************************************************************************************************************************************************************************************
*** Transfer amounts by group (descriptive)
*******************************************************************************************************************************************************************************************

preserve
keep dwt skill_level sector HX050 tr_net ntr_*
gen byte one = 1
foreach t of local types {
    gen double eq_`t' = (ntr_`t' / HX050) / 12
    gen double rec_`t' = 100 * (ntr_`t' > 0) if !missing(ntr_`t')
}
gen double eq_total = (tr_net / HX050) / 12
gen double rec_total = 100 * (tr_net > 0) if !missing(tr_net)
tempfile amtbase am_all am_skill_level am_sector res_amt
save `amtbase'

collapse (mean) eq_* rec_* (rawsum) n = one pop = dwt [aw=dwt]
gen str12 group = "total"
gen level = 0
gen str48 label = "All employees"
save `am_all'

foreach g in skill_level sector {
    use `amtbase', clear
    collapse (mean) eq_* rec_* (rawsum) n = one pop = dwt [aw=dwt], by(`g')
    capture decode `g', gen(label)
    if _rc != 0 gen str48 label = ""
    rename `g' level
    gen str12 group = "`g'"
    save `am_`g''
}

use `am_all', clear
append using `am_skill_level'
append using `am_sector'
order group level label n pop
format eq_* rec_* %9.2f
format pop %14.0fc
di _n as result "=== Net transfers by type: EUR per month (equivalised) and share in receiving households (%) ==="
list group level eq_total eq_fam eq_unemp eq_socx eq_hous eq_sick eq_oth rec_total, noobs abbreviate(10) sepby(group)
save `res_amt'
restore


*******************************************************************************************************************************************************************************************
*** Counterfactual poverty indicators for all subsets of transfer types (bit k of the subset number = type k included)
*******************************************************************************************************************************************************************************************

di _n as result "=== Counterfactual poverty indicators for the `NS' subsets of transfer types ==="
forvalues s = 0/`last' {
    quietly gen double inc_tmp = HY022
    forvalues k = 1/`K' {
        if mod(floor(`s' / 2^(`k' - 1)), 2) == 1 {
            local t : word `k' of `types'
            quietly replace inc_tmp = inc_tmp + ntr_`t'
        }
    }
    quietly gen byte cfp_`s' = (max((inc_tmp / HX050) / 12, 0) < poverty_threshold_rel) if !missing(inc_tmp, HX050, poverty_threshold_rel) & HX050 > 0
    drop inc_tmp
}

* Checks: the empty set must reproduce iwp_pre, the full set iwp_post (single differences come from rounding exactly at the threshold)
quietly count if cfp_0 != iwp_pre
di as text "Empty set vs iwp_pre: " r(N) " persons differ (expected 0)"
quietly count if cfp_`last' != iwp_post
di as text "Full set vs iwp_post: " r(N) " persons differ (expected 0)"

keep dwt skill_level sector cfp_*
tempfile base
save `base'

* Rates per subset: overall, by skill level, by sector
collapse (mean) cfp_* [aw=dwt]
mkmat cfp_*, matrix(R_all)

use `base', clear
collapse (mean) cfp_* (rawsum) pop = dwt [aw=dwt], by(skill_level)
mkmat cfp_*, matrix(R_sk)
mkmat pop, matrix(P_sk)
mkmat skill_level, matrix(L_sk)

use `base', clear
collapse (mean) cfp_* (rawsum) pop = dwt [aw=dwt], by(sector)
mkmat cfp_*, matrix(R_se)
mkmat pop, matrix(P_se)
mkmat sector, matrix(L_se)


*******************************************************************************************************************************************************************************************
*** Statistics per subset (matrix TS: one row per subset, one column per statistic)
*******************************************************************************************************************************************************************************************

local nsk = rowsof(R_sk)
local nse = rowsof(R_se)
local J = 1 + `nsk' + `nse' + 4
local c_sd_sk = 1 + `nsk' + `nse' + 1
local c_sd_se = `c_sd_sk' + 1
local c_ratio = `c_sd_sk' + 2
local c_gap = `c_sd_sk' + 3

local tot_sk = 0
forvalues l = 1/`nsk' {
    local tot_sk = `tot_sk' + P_sk[`l', 1]
}
local tot_se = 0
forvalues g = 1/`nse' {
    local tot_se = `tot_se' + P_se[`g', 1]
}
local r_lo = .
local r_hi = .
forvalues l = 1/`nsk' {
    if L_sk[`l', 1] == 1 local r_lo = `l'
    if L_sk[`l', 1] == 4 local r_hi = `l'
}

* Names and labels of the statistics
local nm_1 "overall"
local lb_1 "All employees (%)"
local j = 1
forvalues l = 1/`nsk' {
    local ++j
    local v = L_sk[`l', 1]
    local nm_`j' "skill_`v'"
    local lb_`j' "`lab_sk`v'' (%)"
}
forvalues g = 1/`nse' {
    local ++j
    local v = L_se[`g', 1]
    local nm_`j' "sector_`v'"
    local lb_`j' "`lab_se`v'' (%)"
}
local nm_`c_sd_sk' "sd_skill"
local lb_`c_sd_sk' "SD of the group rates by skill level (pp)"
local nm_`c_sd_se' "sd_sector"
local lb_`c_sd_se' "SD of the group rates by sector (pp)"
local nm_`c_ratio' "ratio_sd"
local lb_`c_ratio' "Ratio SD sector / SD skill"
local nm_`c_gap' "gap_skill"
local lb_`c_gap' "Skill gap elementary minus high (pp)"

matrix TS = J(`NS', `J', .)
forvalues s = 0/`last' {
    local c = `s' + 1
    matrix TS[`c', 1] = 100 * R_all[1, `c']
    local m = 0
    local q = 0
    forvalues l = 1/`nsk' {
        local r = R_sk[`l', `c']
        local w = P_sk[`l', 1] / `tot_sk'
        local cc = 1 + `l'
        matrix TS[`c', `cc'] = 100 * `r'
        local m = `m' + `w' * `r'
        local q = `q' + `w' * `r'^2
    }
    local sdk = 100 * sqrt(max(`q' - `m'^2, 0))
    local m = 0
    local q = 0
    forvalues g = 1/`nse' {
        local r = R_se[`g', `c']
        local w = P_se[`g', 1] / `tot_se'
        local cc = 1 + `nsk' + `g'
        matrix TS[`c', `cc'] = 100 * `r'
        local m = `m' + `w' * `r'
        local q = `q' + `w' * `r'^2
    }
    local sds = 100 * sqrt(max(`q' - `m'^2, 0))
    matrix TS[`c', `c_sd_sk'] = `sdk'
    matrix TS[`c', `c_sd_se'] = `sds'
    matrix TS[`c', `c_ratio'] = `sds' / `sdk'
    matrix TS[`c', `c_gap'] = 100 * (R_sk[`r_lo', `c'] - R_sk[`r_hi', `c'])
}


*******************************************************************************************************************************************************************************************
*** Shapley values: phi_k = sum over subsets S without k of w(|S|) x [T(S + k) - T(S)], w(s) = s! (K - s - 1)! / K!
*******************************************************************************************************************************************************************************************

matrix PHI = J(`K', `J', 0)
forvalues k = 1/`K' {
    local bk = 2^(`k' - 1)
    forvalues s = 0/`last' {
        if mod(floor(`s' / `bk'), 2) == 0 {
            local sz = 0
            forvalues i = 1/`K' {
                if mod(floor(`s' / 2^(`i' - 1)), 2) == 1 local ++sz
            }
            local w = exp(lnfactorial(`sz') + lnfactorial(`K' - `sz' - 1) - lnfactorial(`K'))
            local c0 = `s' + 1
            local c1 = `s' + `bk' + 1
            forvalues j = 1/`J' {
                matrix PHI[`k', `j'] = PHI[`k', `j'] + `w' * (TS[`c1', `j'] - TS[`c0', `j'])
            }
        }
    }
}

* Check: the Shapley values add up to the total change
local maxdev = 0
forvalues j = 1/`J' {
    local sm = 0
    forvalues k = 1/`K' {
        local sm = `sm' + PHI[`k', `j']
    }
    local dev = abs(`sm' - (TS[`NS', `j'] - TS[1, `j']))
    if `dev' > `maxdev' local maxdev = `dev'
}
di as text "Check: sum of the Shapley values minus total change, max absolute deviation " %10.2e `maxdev'

* Results: one row per statistic
local phiv ""
local firstv ""
local lastv ""
foreach t of local types {
    local phiv "`phiv' phi_`t'"
    local firstv "`firstv' first_`t'"
    local lastv "`lastv' last_`t'"
}
tempname psh
tempfile res_sh res_sub
postfile `psh' str16 stat str60 label double(pre post d_pp d_rel `phiv' `firstv' `lastv') using `res_sh', replace
forvalues j = 1/`J' {
    local t0 = TS[1, `j']
    local t1 = TS[`NS', `j']
    local ex ""
    forvalues k = 1/`K' {
        local ex "`ex' (PHI[`k', `j'])"
    }
    forvalues k = 1/`K' {
        local r1 = 1 + 2^(`k' - 1)
        local ex "`ex' (TS[`r1', `j'] - TS[1, `j'])"
    }
    forvalues k = 1/`K' {
        local r0 = `NS' - 2^(`k' - 1)
        local ex "`ex' (TS[`NS', `j'] - TS[`r0', `j'])"
    }
    post `psh' ("`nm_`j''") ("`lb_`j''") (`t0') (`t1') (`t1' - `t0') (100 * (`t1' / `t0' - 1)) `ex'
}
postclose `psh'

* Subset table
local cnames ""
forvalues j = 1/`J' {
    local cnames "`cnames' `nm_`j''"
}
matrix colnames TS = `cnames'
clear
svmat double TS, names(col)
gen int subset = _n - 1
gen str60 included = ""
forvalues k = 1/`K' {
    local t : word `k' of `types'
    quietly replace included = included + cond(included == "", "", "+") + "`t'" if mod(floor(subset / 2^(`k' - 1)), 2) == 1
}
quietly replace included = "none (income before transfers)" if subset == 0
gen byte n_types = 0
forvalues k = 1/`K' {
    quietly replace n_types = n_types + mod(floor(subset / 2^(`k' - 1)), 2)
}
order subset included n_types
format overall-gap_skill %9.3f
save `res_sub'


*******************************************************************************************************************************************************************************************
*** Export
*******************************************************************************************************************************************************************************************

use `res_sh', clear
foreach t of local types {
    gen double pct_`t' = 100 * phi_`t' / d_pp
}
format pre post d_pp phi_* first_* last_* %9.3f
format d_rel pct_* %9.1f
di _n as result "=== Shapley values (pp; ratio_sd in ratio units) and shares of the total change (%) ==="
list stat pre post d_pp d_rel phi_*, noobs abbreviate(10)
list stat pct_*, noobs abbreviate(10)
capture noisily export excel using "$OUT/Results_3.3_Transfer_Shapley.xlsx", sheet("3.3_shapley") sheetreplace firstrow(variables)

use `res_sub', clear
capture noisily export excel using "$OUT/Results_3.3_Transfer_Shapley.xlsx", sheet("3.3_subsets") sheetreplace firstrow(variables)

use `res_amt', clear
capture noisily export excel using "$OUT/Results_3.3_Transfer_Shapley.xlsx", sheet("3.3_amounts") sheetreplace firstrow(variables)

di as result "=== FERTIG ==="
log close

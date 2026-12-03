*******************************************************************************************************************************************************************************************
*** Title: Attenuation - how much of the skill gradient is sector composition, and how much of the sector gradient is skill composition?
*** Aim: KHB decomposition (Karlson, Holm and Breen 2012; Kohler, Karlson and Holm 2011). Comparing logit coefficients between nested models mixes
***   confounding with rescaling (Mood 2010); KHB compares the full model with a reduced model in which the added variables are replaced by their
***   residuals from a regression on the key variables, so both models are on the same scale.
***   D1: key = skill level,  added = sector                         -> share of the skill gradient that is due to sector composition
***   D2: key = sector,       added = skill level                    -> share of the sector gradient that is due to skill composition
***   D3: key = skill level,  added = job characteristics (contract, hours, full-/part-time); controls: year, sector, demographics
***   D4: key = sector,       added = job characteristics; controls: year, skill level, demographics
***   D5: key = skill level,  added = household type; controls: year, sector, demographics, job characteristics
***   D6: key = sector,       added = household type; controls: year, skill level, demographics, job characteristics
***   All for iwp_pre and iwp_post; logit coefficients (summary: confounding ratio and percentage) and average partial effects (ape, pp)
*** Survey design: khb does not support the svy prefix. Point estimates use the RB050 weights ([pw=dwt]) and are identical to svy; standard errors
***   are clustered by household (vce(cluster hh_cl)) on the analysis sample. They differ from svy subpop standard errors only through the number of
***   clusters used for the degrees of freedom (no strata in the UDB), which is negligible with several thousand households
*** Input: $OUT/ISCOxNACE_Analysis.dta
*** Output: $OUT/3.2_KHB_log.txt, Table_KHB_*.csv
*** Requires: khb (ssc)
*******************************************************************************************************************************************************************************************

capture log close
clear all
set more off

* Install missing packages (needs internet once)
capture which khb
if _rc ssc install khb
capture which estout
if _rc ssc install estout

if "$SILC" == "" global SILC "/Users/anna/Library/Mobile Documents/com~apple~CloudDocs/1. Oxford/EU-SILC"
if "$OUT" == "" global OUT "/Users/anna/Desktop/USB/ISCO#NACE"

log using "$OUT/3.2_KHB_log.txt", text replace

use "$OUT/ISCOxNACE_Analysis.dta", clear
keep if s_main == 1

********************************************************************************
* Dummy sets (base categories: skill 4 = high, sector 2 = Industry, first level of all other variables)
********************************************************************************

forvalues k = 1/3 {
    gen byte sk_`k' = (skill_level == `k')
}
label variable sk_1 "Elementary (ISCO 9)"
label variable sk_2 "Medium (ISCO 4-8)"
label variable sk_3 "Skilled (ISCO 3)"

forvalues s = 1/13 {
    if `s' != 2 {
        gen byte se_`s' = (sector == `s')
        local lab : label sectorlbl `s'
        label variable se_`s' "`lab'"
    }
}

quietly tab year, gen(yrd_)
quietly tab contract, gen(cod_)
quietly tab hours_cat, gen(hod_)
quietly tab ftpt, gen(ftd_)
quietly tab sex, gen(sxd_)
quietly tab citizen, gen(cid_)
quietly tab region, gen(rgd_)
quietly tab hh_type, gen(hhd_)
foreach stub in yrd cod hod ftd sxd cid rgd hhd {
    unab all_`stub' : `stub'_*
    gettoken first_`stub' rest_`stub' : all_`stub'
}

unab sklist : sk_*
unab selist : se_*
local yrlist "`rest_yrd'"
local joblist "`rest_cod' `rest_hod' `rest_ftd'"
local demolist "dag dag2 `rest_sxd' `rest_cid' `rest_rgd'"
local hhlist "`rest_hhd'"

* Decompositions: key || added, concomitant
local key1 "`sklist'"
local add1 "`selist'"
local con1 "`yrlist'"
local key2 "`selist'"
local add2 "`sklist'"
local con2 "`yrlist'"
local key3 "`sklist'"
local add3 "`joblist'"
local con3 "`yrlist' `selist' `demolist'"
local key4 "`selist'"
local add4 "`joblist'"
local con4 "`yrlist' `sklist' `demolist'"
local key5 "`sklist'"
local add5 "`hhlist'"
local con5 "`yrlist' `selist' `demolist' `joblist'"
local key6 "`selist'"
local add6 "`hhlist'"
local con6 "`yrlist' `sklist' `demolist' `joblist'"

local lab1 "D1 skill || sector"
local lab2 "D2 sector || skill"
local lab3 "D3 skill || job characteristics"
local lab4 "D4 sector || job characteristics"
local lab5 "D5 skill || household type"
local lab6 "D6 sector || household type"

********************************************************************************
* KHB
********************************************************************************

foreach y in iwp_pre iwp_post {
    forvalues d = 1/6 {
        di _n(2) as result "=================== `y' - `lab`d'' (logit coefficients) ==================="
        capture noisily khb logit `y' `key`d'' || `add`d'' [pw=dwt], concomitant(`con`d'') vce(cluster hh_cl) summary disentangle
        if _rc == 0 {
            estimates store khb_`y'_`d'
        }
        di _n(2) as result "=================== `y' - `lab`d'' (average partial effects) ==================="
        capture noisily khb logit `y' `key`d'' || `add`d'' [pw=dwt], concomitant(`con`d'') vce(cluster hh_cl) ape summary
        if _rc == 0 {
            estimates store khbape_`y'_`d'
        }
    }
}

********************************************************************************
* Export: reduced, full and difference coefficients per decomposition (one column block per decomposition)
********************************************************************************

foreach y in iwp_pre iwp_post {
    capture noisily esttab khb_`y'_1 khb_`y'_2 khb_`y'_3 khb_`y'_4 khb_`y'_5 khb_`y'_6 using "$OUT/Table_KHB_`y'.csv", se unstack nostar plain label replace
    capture noisily esttab khbape_`y'_1 khbape_`y'_2 khbape_`y'_3 khbape_`y'_4 khbape_`y'_5 khbape_`y'_6 using "$OUT/Table_KHB_APE_`y'.csv", se unstack nostar plain label replace
}

di as result "=== FERTIG ==="
log close

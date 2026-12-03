*******************************************************************************************************************************************************************************************
*** Title: ISCO x NACE variables and analysis sample
*** Aim: Adds the paper-specific variables to the prepared EU-SILC file (scripts 1.1-1.3, same code as the SMD paper):
***   occupation (ISCO-08), skill level, contract type, hours, full-/part-time months, citizenship, sector groups, additional thresholds,
***   household cluster, analysis sample
*** Input: $OUT/SILC_All_Years_Adjusted.dta (script 1.3 of this repository, or a copy of the SMD file, see 0_Master.do)
*** Output: $OUT/ISCOxNACE_Analysis.dta (nothing is written to the SMD data folder)
*** Definitions:
***   - Population: employees >= 7 months in the income reference year, age 18-64 (employed == 1 from script 1.2). Self-employed are excluded:
***     the paper is about wage setting, and self-employment income is measured poorly in EU-SILC. Eurostat also publishes the in-work
***     poverty rate for employees separately (ilc_iw01, category SAL)
***   - Outcomes: iwp_pre (equivalised income before social transfers, pensions counted as income, HY022/HX050) and iwp_post (HY020/HX050),
***     both against the same threshold: 60 % of the median equivalised disposable income after transfers of the whole population (Eurostat)
***   - Occupation and sector refer to the main job at the interview; income to the previous calendar year. Persons without a current main job
***     (occupation or sector missing) are not in the sample; the same rule applies in all years (PL051/PL111 until 2020, PL051A/PL111A from 2021)
***   - Skill level: ILO mapping of ISCO-08 major groups (ILO 2012): 9 -> 1 elementary; 4-8 -> 2 medium; 3 -> 3 skilled; 2 -> 4 high.
***     Managers (1) are assigned to skill levels 3 and 4 in ISCO-08; main coding: 4, robustness: 3 (skill_level_m3) or excluded (manager == 1).
***     Armed forces (0) have mixed skill levels (1, 2, 4) and are excluded.
***     skill_broad = ILOSTAT broad skill levels: 1 low (9), 2 medium (4-8), 3 high (1-3) - ascending like skill_level
***   - Contract: PL140 until 2020 (1 permanent, 2 temporary); PL141 from 2021 (11/12 fixed-term written/verbal, 21/22 permanent written/verbal;
***     1/2 if only the coarse code is given). Missing / not applicable = own category 9
***   - Region: NUTS 1 only (the UDB does not contain the Bundesland)
***   - Citizenship: PB220A until 2020, RB290 from 2021 (both recoded LOC / EU / OTH in the UDB)
*******************************************************************************************************************************************************************************************
clear all
set more off

if "$SILC" == "" global SILC "/Users/anna/Library/Mobile Documents/com~apple~CloudDocs/1. Oxford/EU-SILC"
if "$OUT" == "" global OUT "/Users/anna/Desktop/USB/ISCO#NACE"
if "$OUT" == "$SILC" | "$OUT" == "$SILC/" {
    di as error "OUT must not be the SMD data folder"
    exit 198
}
capture mkdir "$OUT"

capture log close
log using "$OUT/1.4_Variables_log.txt", text replace

use "$OUT/SILC_All_Years_Adjusted.dta", clear

********************************************************************************
* Destring additional numeric variables (imported as strings in script 1.1)
********************************************************************************

foreach var in PL060 PL140 PL141 {
    capture confirm variable `var'
    if _rc == 0 {
        capture confirm string variable `var'
        if _rc == 0 {
            replace `var' = subinstr(`var', ",", ".", .)
            destring `var', replace force
        }
    }
    else {
        gen double `var' = .
        di as text "`var' not found, created as missing"
    }
}

foreach var in PL051 PL051A PB220A RB290 {
    capture confirm variable `var'
    if _rc != 0 {
        gen str3 `var' = ""
        di as text "`var' not found, created as empty string"
    }
    else {
        capture confirm string variable `var'
        if _rc != 0 {
            tostring `var', replace force
        }
    }
}

********************************************************************************
* Occupation (ISCO-08) of the main job: PL051 (2018-2020), PL051A (2021-2024)
* Kept as string to distinguish 2-digit codes with leading zero (armed forces 01-03) from 1-digit codes
* A year counts as 2-digit coded if the majority of valid codes is >= 10
********************************************************************************

gen isco_s = strtrim(PL051) if year <= 2020
replace isco_s = strtrim(PL051A) if year >= 2021
replace isco_s = "" if inlist(isco_s, ".", "-1", "-2")
gen int isco_num = real(isco_s)

gen byte isco_ge10 = (isco_num >= 10) if !missing(isco_num)
bysort year: egen double isco_share2 = mean(isco_ge10)
gen byte isco_twodigit = (isco_share2 > 0.5) if !missing(isco_share2)
di _n "=== Share of 2-digit ISCO codes by year (should be close to 1) ==="
table year if employed == 1, statistic(mean isco_share2) nformat(%9.4f mean)

gen int isco2 = isco_num if isco_twodigit == 1 & inrange(isco_num, 10, 96)
gen byte isco1 = floor(isco_num / 10) if isco_twodigit == 1 & inrange(isco_num, 10, 96)
replace isco1 = 0 if isco_twodigit == 1 & inrange(isco_num, 0, 9)
replace isco1 = isco_num if isco_twodigit == 0 & inrange(isco_num, 0, 9)
label variable isco2 "Occupation main job, ISCO-08 2-digit (PL051/PL051A)"
label variable isco1 "Occupation main job, ISCO-08 major group (0 = armed forces)"
drop isco_ge10 isco_share2

di _n "=== ISCO major group by year, employees ==="
tab isco1 year if employed == 1, missing

********************************************************************************
* Skill level (ILO mapping of ISCO-08 major groups)
********************************************************************************

gen byte skill_level = .
replace skill_level = 1 if isco1 == 9
replace skill_level = 2 if inrange(isco1, 4, 8)
replace skill_level = 3 if isco1 == 3
replace skill_level = 4 if inlist(isco1, 1, 2)
label define skilllbl 1 "Elementary (ISCO 9)" 2 "Medium (ISCO 4-8)" 3 "Skilled (ISCO 3)" 4 "High (ISCO 1-2)"
label values skill_level skilllbl
label variable skill_level "Skill level (ILO, ISCO-08); managers in level 4"

gen byte manager = (isco1 == 1) if !missing(isco1)
label variable manager "Manager (ISCO-08 major group 1)"

gen byte skill_level_m3 = skill_level
replace skill_level_m3 = 3 if isco1 == 1
label values skill_level_m3 skilllbl
label variable skill_level_m3 "Skill level, managers in level 3 (robustness)"

gen byte skill_broad = .
replace skill_broad = 1 if isco1 == 9
replace skill_broad = 2 if inrange(isco1, 4, 8)
replace skill_broad = 3 if inrange(isco1, 1, 3)
label define broadlbl 1 "Low (ISCO 9)" 2 "Medium (ISCO 4-8)" 3 "High (ISCO 1-3)"
label values skill_broad broadlbl
label variable skill_broad "ILOSTAT broad skill level (3 groups)"

********************************************************************************
* Sector groups (for the interaction model and the robustness check with fewer categories)
* sector itself comes from script 1.2: 13 groups, reference 2 = Industry B-E
* Agriculture (A) has very few employees and is merged with industry and construction, otherwise the skill x sector cells are too small
********************************************************************************

gen byte sector_g = .
replace sector_g = 1 if inlist(sector, 1, 2, 3)
replace sector_g = 2 if inlist(sector, 4, 5)
replace sector_g = 3 if sector == 6
replace sector_g = 4 if inlist(sector, 7, 8)
replace sector_g = 5 if inlist(sector, 9, 13)
replace sector_g = 6 if inlist(sector, 10, 11, 12)
label define secglbl 1 "Agriculture, industry, construction (A-F)" 2 "Trade, transport (G-H)" 3 "Accommodation, food (I)" 4 "ICT, finance (J-K)" 5 "Business, other services (L-N, R-U)" 6 "Public admin, education, health (O-Q)"
label values sector_g secglbl
label variable sector_g "Sector, 6 groups (interaction model, robustness)"

********************************************************************************
* Contract type: PL140 (until 2020) / PL141 (from 2021)
********************************************************************************

di _n "=== Raw contract codes, employees ==="
tab PL140 year if employed == 1 & year <= 2020, missing
tab PL141 year if employed == 1 & year >= 2021, missing
count if employed == 1 & year >= 2021 & !missing(PL141) & !inlist(PL141, 1, 2, 11, 12, 21, 22)
if r(N) > 0 di as error "PL141: unexpected codes - check against the codebook before using contract"

gen byte contract = 9
replace contract = 1 if year <= 2020 & PL140 == 1
replace contract = 2 if year <= 2020 & PL140 == 2
replace contract = 1 if year >= 2021 & inlist(PL141, 2, 21, 22)
replace contract = 2 if year >= 2021 & inlist(PL141, 1, 11, 12)
label define contractlbl 1 "Permanent" 2 "Temporary" 9 "Missing / n.a."
label values contract contractlbl
label variable contract "Type of contract main job (PL140/PL141)"

********************************************************************************
* Hours usually worked per week in the main job (PL060) and full-/part-time months (PL073/PL074)
********************************************************************************

gen byte hours_cat = 9
replace hours_cat = 1 if inrange(PL060, 1, 19)
replace hours_cat = 2 if inrange(PL060, 20, 29)
replace hours_cat = 3 if inrange(PL060, 30, 34)
replace hours_cat = 4 if inrange(PL060, 35, 39)
replace hours_cat = 5 if PL060 >= 40 & !missing(PL060)
label define hourslbl 1 "1-19" 2 "20-29" 3 "30-34" 4 "35-39" 5 "40+" 9 "Missing"
label values hours_cat hourslbl
label variable hours_cat "Usual weekly hours main job (PL060)"

gen byte ftpt = .
replace ftpt = 1 if employed == 1 & PL073 >= 7 & !missing(PL073)
replace ftpt = 2 if employed == 1 & PL074 >= 7 & !missing(PL074)
replace ftpt = 3 if employed == 1 & missing(ftpt)
label define ftptlbl 1 "Predominantly full-time" 2 "Predominantly part-time" 3 "Mixed"
label values ftpt ftptlbl
label variable ftpt "Full-/part-time months in income reference year (PL073/PL074)"

********************************************************************************
* Citizenship: PB220A (until 2020), RB290 (from 2021); UDB codes LOC / EU / OTH
********************************************************************************

gen cit_s = upper(strtrim(PB220A)) if year <= 2020
replace cit_s = upper(strtrim(RB290)) if year >= 2021
di _n "=== Raw citizenship codes, employees ==="
tab cit_s year if employed == 1, missing
gen byte citizen = 9
replace citizen = 1 if cit_s == "LOC"
replace citizen = 2 if cit_s == "EU"
replace citizen = 3 if cit_s == "OTH"
label define citlbl 1 "Austrian" 2 "Other EU" 3 "Non-EU" 9 "Missing"
label values citizen citlbl
label variable citizen "Citizenship (PB220A/RB290)"
drop cit_s

********************************************************************************
* Outcomes: short names, and thresholds of 50 % and 70 % of the median (robustness)
* Thresholds scale with the 60 % threshold of script 1.3 (same median)
********************************************************************************

gen byte iwp_pre = iw_arop_pre_rel
gen byte iwp_post = iw_poor_post_rel
label variable iwp_pre "In-work poverty, income before social transfers (60 % median)"
label variable iwp_post "In-work poverty, disposable income (60 % median)"

foreach t in 50 70 {
    gen double thr`t' = poverty_threshold_rel * `t' / 60
    gen byte iwp_pre_`t' = pre_disp_hh_income_equ < thr`t' if employed == 1 & !missing(pre_disp_hh_income_equ, thr`t')
    gen byte iwp_post_`t' = post_disp_hh_income_equ < thr`t' if employed == 1 & !missing(post_disp_hh_income_equ, thr`t')
    label variable iwp_pre_`t' "In-work poverty before social transfers (`t' % median)"
    label variable iwp_post_`t' "In-work poverty after social transfers (`t' % median)"
}

********************************************************************************
* Survey design: household cluster (idhh unique only within year); no strata in the UDB for Austria
********************************************************************************

capture drop hh_cl
egen long hh_cl = group(year idhh)
label variable hh_cl "Household cluster (year x household ID)"

* Age squared as a variable (needed where factor notation c.dag##c.dag cannot be used: stacked model, dominance analysis)
capture drop dag2
gen double dag2 = dag^2
label variable dag2 "Age squared"

********************************************************************************
* Analysis sample: employees 18-64 with skill level, sector and both outcomes
* contract, hours_cat, citizen, region and educ3 have a missing category (9), so N is the same in all models M1-M6
********************************************************************************

gen byte s_main = (employed == 1 & inrange(year, 2018, 2024) & !missing(skill_level, sector, iwp_pre, iwp_post, dag, sex, hh_type, ftpt) & dwt > 0 & !missing(dwt))
label variable s_main "Analysis sample"

di _n "=== Sample flow, employees 18-64 ==="
count if employed == 1 & inrange(year, 2018, 2024)
count if employed == 1 & inrange(year, 2018, 2024) & missing(isco1)
count if employed == 1 & inrange(year, 2018, 2024) & isco1 == 0
count if employed == 1 & inrange(year, 2018, 2024) & missing(sector)
count if employed == 1 & inrange(year, 2018, 2024) & missing(iwp_pre, iwp_post)
count if s_main == 1
tab year if s_main == 1

di _n "=== Missing categories of the controls in the sample ==="
tab contract if s_main == 1, missing
tab hours_cat if s_main == 1, missing
tab citizen if s_main == 1, missing
tab region if s_main == 1, missing
tab hh_type if s_main == 1, missing

save "$OUT/ISCOxNACE_Analysis.dta", replace

log close

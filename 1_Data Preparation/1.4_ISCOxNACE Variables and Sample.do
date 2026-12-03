*******************************************************************************************************************************************************************************************
*** Title: ISCO x NACE variables and analysis sample
*** Aim: Adds the paper-specific variables to the prepared EU-SILC file (scripts 1.1-1.3, same code as the SMD paper):
***   occupation (ISCO-08), skill level, contract type, hours, full-/part-time months, citizenship, sector groups, additional thresholds,
***   household cluster, other earners in the household, analysis sample;
***   for the mediation model (3.2), the three stages (2.5) and the decomposition by type of transfer (3.3): gross hourly wage, low pay,
***   months as employee, change of job, net transfer types, mediation sample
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
***   - Other earners: persons aged 18-64 in the household working >= 7 months in any status (any_worker, script 1.2), without the person (0 / 1 / 2+)
***   - Hourly wage: gross employee cash income PY010G (income reference year, 13th and 14th salary included) divided by months as employee
***     (PL073 + PL074) x 52/12 x usual weekly hours in the main job (PL060, at the interview); values outside the 1st-99th weighted percentile
***     of the survey year set to missing. PL060 refers to the current job, PY010G to the previous year: robustness without job changers (PL160)
***   - Low pay, relative to all employees 18-64 of the survey year: lowpay_m = gross monthly earnings < 60 % of the median (individual
***     definition, earnings only); lowpay_h = gross hourly wage < 2/3 of the median (wage rate only)
***   - Transfer types: the social transfers other than old-age and survivor benefits that make up HY020 - HY022 (family HY050, unemployment PY090,
***     social exclusion HY060, housing HY070, sickness and disability PY120 + PY130, education PY140 and remainder); gross values scaled per
***     household so that they add up to HY020 - HY022 (the components are gross, the difference is net)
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
* Other earners in the household (control in Model 3): persons aged 18-64 working >= 7 months in any status (any_worker, script 1.2),
* without the person; persons without personal data count as non-earners
********************************************************************************

bysort year idhh: egen int n_earn = total(any_worker == 1)
gen int other_earn = n_earn - (any_worker == 1)
gen byte other_earn3 = min(other_earn, 2) if !missing(other_earn)
label define oearnlbl 0 "None" 1 "One" 2 "Two or more"
label values other_earn3 oearnlbl
label variable other_earn "Other earners in the household (18-64, >= 7 months working)"
label variable other_earn3 "Other earners in the household (0 / 1 / 2+)"
drop n_earn

********************************************************************************
* Variables for the mediation model (3.2), the three stages (2.5) and the decomposition by type of transfer (3.3)
********************************************************************************

* Destring income components and change of job (imported as strings in script 1.1); variables that are not in the UDB are created empty
foreach var in PY010G HY050G HY050N HY060G HY060N HY070G HY070N PY090G PY090N PY120G PY120N PY130G PY130N PY140G PY140N PL160 {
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

* Gross employee income, monthly earnings and hourly wage (income reference year; hours from the main job at the interview)
gen double emp_inc = PY010G if PY010G > 0 & !missing(PY010G)
label variable emp_inc "Gross employee cash income, income reference year (PY010G), EUR per year"
gen double earn_month = emp_inc / months_emp if months_emp > 0 & !missing(months_emp)
label variable earn_month "Gross employee income per month as employee (PY010G / PL073+PL074), EUR"
gen double hwage = emp_inc / (months_emp * (52 / 12) * PL060) if months_emp > 0 & inrange(PL060, 1, 80) & !missing(emp_inc, months_emp)
label variable hwage "Gross hourly wage, EUR (untrimmed)"

* Implausible hourly wages: below the 1st or above the 99th weighted percentile of employees in the survey year -> missing
gen double hwage_t = .
forvalues y = 2018/2024 {
    quietly count if employed == 1 & year == `y' & !missing(hwage)
    if r(N) > 0 {
        quietly _pctile hwage [pw=dwt] if employed == 1 & year == `y' & !missing(hwage), percentiles(1 99)
        local lo = r(r1)
        local hi = r(r2)
        quietly replace hwage_t = hwage if employed == 1 & year == `y' & !missing(hwage) & hwage >= `lo' & hwage <= `hi'
    }
}
label variable hwage_t "Gross hourly wage, EUR (trimmed: 1st-99th percentile by year)"
gen double lnwage = ln(hwage_t)
label variable lnwage "Log gross hourly wage (trimmed), mediator M1"

* Low pay relative to all employees 18-64 of the survey year (stage 1 of script 2.5)
gen double med_month = .
gen double med_hour = .
forvalues y = 2018/2024 {
    quietly count if employed == 1 & year == `y' & !missing(earn_month)
    if r(N) > 0 {
        quietly _pctile earn_month [pw=dwt] if employed == 1 & year == `y' & !missing(earn_month), percentiles(50)
        quietly replace med_month = r(r1) if year == `y'
    }
    quietly count if employed == 1 & year == `y' & !missing(hwage_t)
    if r(N) > 0 {
        quietly _pctile hwage_t [pw=dwt] if employed == 1 & year == `y' & !missing(hwage_t), percentiles(50)
        quietly replace med_hour = r(r1) if year == `y'
    }
}
gen byte lowpay_m = (earn_month < 0.6 * med_month) if employed == 1 & !missing(earn_month, med_month)
gen byte lowpay_h = (hwage_t < (2 / 3) * med_hour) if employed == 1 & !missing(hwage_t, med_hour)
label variable lowpay_m "Low monthly earnings (< 60 % of the median of employees), stage 1"
label variable lowpay_h "Low hourly wage (< 2/3 of the median of employees), stage 1 (wage rate)"
label variable med_month "Weighted median gross monthly earnings of employees 18-64, survey year"
label variable med_hour "Weighted median gross hourly wage of employees 18-64, survey year"

di _n "=== Median gross monthly earnings and hourly wage of employees by survey year (EUR) ==="
table year if employed == 1, statistic(mean med_month med_hour) nformat(%9.2f mean)

* Employment continuity: months as employee in the income reference year (mediator M3; all persons in the sample have >= 7)
gen byte cont_cat = .
replace cont_cat = 1 if months_emp >= 12 & !missing(months_emp)
replace cont_cat = 2 if months_emp >= 10 & months_emp < 12
replace cont_cat = 3 if months_emp >= 7 & months_emp < 10
label define contlbl 1 "12 months" 2 "10-11 months" 3 "7-9 months"
label values cont_cat contlbl
label variable cont_cat "Months as employee in the income reference year (PL073+PL074), mediator M3"

* Change of job since last year (PL160: 1 yes, 2 no): robustness of the hourly wage in script 3.2
gen byte job_change = .
replace job_change = 1 if PL160 == 1
replace job_change = 0 if PL160 == 2
label variable job_change "Change of job since last year (PL160)"

* Transfer types: social transfers other than old-age and survivor benefits, household totals, EUR per year (script 3.3)
*   fam = family/children related allowances (HY050) | unemp = unemployment benefits (PY090) | socx = social exclusion n.e.c., i.e. social assistance /
*   minimum income (HY060) | hous = housing allowances (HY070) | sick = sickness and disability benefits (PY120 + PY130) | oth = education-related
*   allowances (PY140) and the remainder. Gross values (G; net value N where G is missing), scaled per household so that the six types add up to
*   the net difference HY020 - HY022; where no component is recorded, the whole difference goes to oth. HY022 + six types = HY020 exactly
foreach v in HY050 HY060 HY070 {
    gen double c_`v' = `v'G
    replace c_`v' = `v'N if missing(c_`v')
    replace c_`v' = 0 if missing(c_`v') | c_`v' < 0
}
foreach v in PY090 PY120 PY130 PY140 {
    gen double p_`v' = `v'G
    replace p_`v' = `v'N if missing(p_`v')
    replace p_`v' = 0 if missing(p_`v') | p_`v' < 0
    bysort year idhh: egen double c_`v' = total(p_`v')
    drop p_`v'
}
gen double tr_gross = c_HY050 + c_HY060 + c_HY070 + c_PY090 + c_PY120 + c_PY130 + c_PY140
gen double tr_net = HY020 - HY022 if !missing(HY020, HY022)
gen double tr_scale = tr_net / tr_gross if tr_gross > 0 & !missing(tr_net)
gen double ntr_fam = cond(tr_gross > 0, tr_scale * c_HY050, 0) if !missing(tr_net)
gen double ntr_unemp = cond(tr_gross > 0, tr_scale * c_PY090, 0) if !missing(tr_net)
gen double ntr_socx = cond(tr_gross > 0, tr_scale * c_HY060, 0) if !missing(tr_net)
gen double ntr_hous = cond(tr_gross > 0, tr_scale * c_HY070, 0) if !missing(tr_net)
gen double ntr_sick = cond(tr_gross > 0, tr_scale * (c_PY120 + c_PY130), 0) if !missing(tr_net)
gen double ntr_oth = cond(tr_gross > 0, tr_scale * c_PY140, tr_net) if !missing(tr_net)
label variable tr_gross "Social transfers excl. old-age/survivor, sum of gross components (household, EUR/year)"
label variable tr_net "Social transfers excl. old-age/survivor, net (HY020 - HY022, household, EUR/year)"
label variable tr_scale "Scale factor net / gross of the transfer components"
label variable ntr_fam "Net transfers: family/children (HY050), scaled"
label variable ntr_unemp "Net transfers: unemployment (PY090), scaled"
label variable ntr_socx "Net transfers: social exclusion n.e.c. / social assistance (HY060), scaled"
label variable ntr_hous "Net transfers: housing allowances (HY070), scaled"
label variable ntr_sick "Net transfers: sickness and disability (PY120 + PY130), scaled"
label variable ntr_oth "Net transfers: education (PY140) and remainder"
drop c_HY050 c_HY060 c_HY070 c_PY090 c_PY120 c_PY130 c_PY140

********************************************************************************
* Analysis sample: employees 18-64 with skill level, sector and both outcomes
* contract, hours_cat, citizen, region and educ3 have a missing category (9), so N is the same in Models 1-4
* Mediation sample (scripts 2.5, 3.2): analysis sample with a valid (trimmed) hourly wage and low-pay information
********************************************************************************

gen byte s_main = (employed == 1 & inrange(year, 2018, 2024) & !missing(skill_level, sector, iwp_pre, iwp_post, dag, sex, hh_type, ftpt, other_earn3) & dwt > 0 & !missing(dwt))
label variable s_main "Analysis sample"
gen byte s_med = (s_main == 1 & !missing(lnwage, cont_cat, lowpay_m, lowpay_h))
label variable s_med "Mediation and three-stage sample (analysis sample with valid hourly wage)"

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
tab other_earn3 if s_main == 1, missing

di _n "=== Mediation sample: valid hourly wage within the analysis sample ==="
count if s_main == 1
count if s_main == 1 & missing(emp_inc)
count if s_main == 1 & !missing(emp_inc) & missing(hwage)
count if s_main == 1 & !missing(hwage) & missing(hwage_t)
count if s_med == 1
tab year s_med if s_main == 1, row
di _n "=== IWP rates (%) in the analysis sample and the mediation sample (weighted) ==="
foreach v in iwp_pre iwp_post lowpay_m lowpay_h {
    quietly sum `v' [aw=dwt] if s_main == 1
    local r1 = 100 * r(mean)
    quietly sum `v' [aw=dwt] if s_med == 1
    local r2 = 100 * r(mean)
    di as text %-10s "`v'" "  analysis sample " %6.2f `r1' "   mediation sample " %6.2f `r2'
}
di _n "=== Continuity, change of job and other earners in the mediation sample ==="
tab cont_cat if s_med == 1, missing
tab job_change if s_med == 1, missing
summarize hwage_t earn_month if s_med == 1, detail

di _n "=== Transfer types: check that HY022 + six types = HY020, and the net/gross scale factor ==="
gen double tr_check = HY022 + ntr_fam + ntr_unemp + ntr_socx + ntr_hous + ntr_sick + ntr_oth - HY020
summarize tr_check if s_main == 1
count if s_main == 1 & abs(tr_check) > 1 & !missing(tr_check)
drop tr_check
summarize tr_scale if s_main == 1, detail
count if s_main == 1 & tr_gross == 0 & tr_net != 0 & !missing(tr_net)
di _n "=== Mean net transfers by type in the analysis sample (EUR per household and year, weighted) ==="
summarize ntr_fam ntr_unemp ntr_socx ntr_hous ntr_sick ntr_oth tr_net [aw=dwt] if s_main == 1

save "$OUT/ISCOxNACE_Analysis.dta", replace

log close

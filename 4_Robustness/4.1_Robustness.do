*******************************************************************************************************************************************************************************************
*** Title: Robustness of the main result (dispersion by skill and by sector, pre and post, and its pre/post change)
*** Aim: Re-runs the stacked pre/post test of script 2.4 (program stack_change, M3: skill + sector + year FE) under alternative definitions
***   R1  managers in skill level 3 instead of 4 (ISCO-08 assigns them to levels 3 and 4)
***   R2  managers excluded
***   R3  skill level (4) vs sector groups (6): fewer sector categories
***   R4  ILOSTAT broad skill levels (3) vs sector groups (6): coarse vs coarse
***   R5  education (ISCED 0-2 / 3-4 / 5+) instead of skill level: qualification of the person instead of the requirements of the job
***   R6  threshold 50 % of the median          R7  threshold 70 % of the median
***   R8  survey years 2018 + 2022 only         R9  2019 + 2023 only          R10 2020 + 2024 only
***       (non-overlapping rotation groups: no household appears twice, which the pooled cross-sections cannot rule out)
***   R11 without survey years 2021 and 2022 (income years 2020/2021, COVID short-time work and one-off payments)
***   R12 predominantly full-time employees only
***   R13 Austrian citizens only
***   R14 men only                              R15 women only
***   R16 M6 controls, linear probability model (Hellevik 2009): the result does not depend on the logit link
***   Y   by survey year (2018 ... 2024): trend of the dispersion measures
*** Every specification reloads the analysis file, so the specifications are independent
*** Input: $OUT/ISCOxNACE_Analysis.dta
*** Output: $OUT/4.1_Robustness_log.txt, sheet 4.1_robustness in Results_4.1_Robustness.xlsx
*** Runtime: each specification estimates one stacked svy logit and joint margins (several minutes in total per specification block)
*******************************************************************************************************************************************************************************************

capture log close
clear all
set more off

if "$SILC" == "" global SILC "/Users/anna/Library/Mobile Documents/com~apple~CloudDocs/1. Oxford/EU-SILC"
if "$OUT" == "" global OUT "/Users/anna/Desktop/USB/ISCO#NACE"
if "$CODE" == "" global CODE "/Users/anna/Documents/GitHub/IWP-ISCOxNACE"

local do_by_year 1

log using "$OUT/4.1_Robustness_log.txt", text replace

capture confirm file "$CODE/0_Programs.do"
if _rc {
    di as error "0_Programs.do not found in $CODE - set global CODE (top of 0_Master.do or of this script) to the folder of your copy of the repository"
    exit 601
}
do "$CODE/0_Programs.do"

* rob_run: loads the analysis file, restricts the sample, stacks pre/post outcomes and runs stack_change
capture program drop rob_run
program define rob_run
    syntax , LABel(string) POSThandle(name) [COND(string) PREvar(name) POSTvar(name) SKill(name) SKLo(integer 1) SKHi(integer 4) SECtor(name) CONTRols(string) LPM]
    if "`prevar'" == "" local prevar "iwp_pre"
    if "`postvar'" == "" local postvar "iwp_post"
    if "`skill'" == "" local skill "skill_level"
    if "`sector'" == "" local sector "sector"
    use "$OUT/ISCOxNACE_Analysis.dta", clear
    if `"`cond'"' != "" {
        quietly replace s_main = 0 if !(`cond')
    }
    quietly replace s_main = 0 if missing(`skill', `sector', `prevar', `postvar')
    quietly count if s_main == 1
    di _n(2) as result "=================== `label' (N = " r(N) ") ==================="
    make_stack, sample(s_main) prevar(`prevar') postvar(`postvar')
    stack_change, posthandle(`posthandle') label("`label'") skill(`skill') sklo(`sklo') skhi(`skhi') sector(`sector') controls("`controls'") `lpm'
end

local ctrl_m6 "i.year i.contract i.hours_cat i.ftpt c.dag c.dag2 i.sex i.citizen i.region i.hh_type"

tempname pr
tempfile res_rob
postfile `pr' str40 label str12 measure double(est se n) using `res_rob', replace

rob_run, posthandle(`pr') label("R0 main (M3)") controls("i.year")
rob_run, posthandle(`pr') label("R1 managers in level 3") skill(skill_level_m3) controls("i.year")
rob_run, posthandle(`pr') label("R2 managers excluded") cond("manager == 0") controls("i.year")
rob_run, posthandle(`pr') label("R3 skill (4) x sector groups (6)") sector(sector_g) controls("i.year")
rob_run, posthandle(`pr') label("R4 broad skill (3) x sector groups (6)") skill(skill_broad) skhi(3) sector(sector_g) controls("i.year")
rob_run, posthandle(`pr') label("R5 education instead of skill") cond("educ3 != 9") skill(educ3) skhi(3) controls("i.year")
rob_run, posthandle(`pr') label("R6 threshold 50%") prevar(iwp_pre_50) postvar(iwp_post_50) controls("i.year")
rob_run, posthandle(`pr') label("R7 threshold 70%") prevar(iwp_pre_70) postvar(iwp_post_70) controls("i.year")
rob_run, posthandle(`pr') label("R8 years 2018 + 2022") cond("inlist(year, 2018, 2022)") controls("i.year")
rob_run, posthandle(`pr') label("R9 years 2019 + 2023") cond("inlist(year, 2019, 2023)") controls("i.year")
rob_run, posthandle(`pr') label("R10 years 2020 + 2024") cond("inlist(year, 2020, 2024)") controls("i.year")
rob_run, posthandle(`pr') label("R11 without 2021, 2022") cond("!inlist(year, 2021, 2022)") controls("i.year")
rob_run, posthandle(`pr') label("R12 full-time only") cond("ftpt == 1") controls("i.year")
rob_run, posthandle(`pr') label("R13 Austrian citizens only") cond("citizen == 1") controls("i.year")
rob_run, posthandle(`pr') label("R14 men only") cond("sex == 1") controls("i.year")
rob_run, posthandle(`pr') label("R15 women only") cond("sex == 2") controls("i.year")
rob_run, posthandle(`pr') label("R16 M6 LPM") controls("`ctrl_m6'") lpm

if `do_by_year' == 1 {
    forvalues y = 2018/2024 {
        rob_run, posthandle(`pr') label("Y `y'") cond("year == `y'") controls("")
    }
}

postclose `pr'

use `res_rob', clear
format est se %9.3f
di _n as result "=== Overview: SD skill / sector pre and post, relative change difference, sector/skill ratio ==="
list label measure est se if inlist(measure, "sdk0", "sdk1", "sds0", "sds1", "rel_diff", "ratio0", "ratio1"), noobs abbreviate(12) sepby(label)
capture noisily export excel using "$OUT/Results_4.1_Robustness.xlsx", sheet("4.1_robustness") sheetreplace firstrow(variables)

di as result "=== FERTIG ==="
log close

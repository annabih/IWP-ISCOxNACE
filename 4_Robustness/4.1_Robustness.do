*******************************************************************************************************************************************************************************************
*** Title: Robustness of the main result (dispersion by skill and by sector, pre and post, and its pre/post change)
*** Aim: Re-runs the stacked pre/post test of script 2.4 (program stack_change) under alternative definitions
***   Base: main model M3 of script 2.2 (skill + sector + year FE + demographics + household type + other earners); R0a repeats M1 (gross)
***   R0  main model M3                         R0a M1 (skill + sector + year FE only)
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
***   R16 linear probability model with the M3 controls (Hellevik 2009): the result does not depend on the logit link
***   R17 M4 controls (+ job characteristics), linear probability model: lower bound
***   R18 household type without other earners      R19 mediation sample (valid hourly wage, scripts 2.5 and 3.2)
***   Y   by survey year (2018 ... 2024): trend of the dispersion measures (M3 controls without year FE)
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

local do_by_year 1

log using "$OUT/4.1_Robustness_log.txt", text replace

********************************************************************************
* Helper programs (identical in 2.2, 2.4, 2.5, 3.1, 3.2, 4.1, so every script runs on its own when pasted into Stata)
* grp_profile: margins by group, contrasts in pp and %, SD and CV of group rates | mg_name: column name of a two-way margin
* make_stack: one pre and one post row per person | stack_change: stacked pre/post test of the dispersion change
********************************************************************************

capture program drop grp_profile
program define grp_profile, rclass
    syntax , GRoup(varname) SAMPle(varname) REF(integer) MODel(string) OUTcome(string) POSThandle(name)
    tempname sh est rb rV db dV
    _estimates hold `est', copy restore
    quietly levelsof `group' if `sample' == 1, local(levs)
    local k : word count `levs'
    matrix `sh' = J(1, `k', .)
    quietly sum dwt if `sample' == 1
    local tot = r(sum)
    local j = 0
    foreach l of local levs {
        local ++j
        quietly sum dwt if `sample' == 1 & `group' == `l'
        matrix `sh'[1, `j'] = r(sum) / `tot'
    }
    capture quietly margins `group', subpop(`sample') vce(unconditional) post
    local mrc = _rc
    if `mrc' == 498 {
        di as text "margins: numerical derivatives did not converge, second attempt with option nochainrule"
        quietly margins `group', subpop(`sample') vce(unconditional) post nochainrule
    }
    else if `mrc' != 0 {
        exit `mrc'
    }
    local cn : colnames e(b)
    local refname ""
    local j = 0
    foreach l of local levs {
        local ++j
        if `l' == `ref' local refname : word `j' of `cn'
    }
    if "`refname'" == "" {
        di as error "grp_profile: reference level `ref' not found in `group'"
        exit 198
    }
    local j = 0
    foreach l of local levs {
        local ++j
        local nm : word `j' of `cn'
        local p = 100 * _b[`nm']
        local p_se = 100 * _se[`nm']
        local shr = `sh'[1, `j']
        if `l' == `ref' {
            post `posthandle' ("`model'") ("`outcome'") ("`group'") (`l') (`shr') (`p') (`p_se') (0) (0) (0) (0)
        }
        else {
            quietly lincom 100 * (_b[`nm'] - _b[`refname'])
            local pp = r(estimate)
            local pp_se = r(se)
            quietly nlcom (rel: 100 * (_b[`nm'] / _b[`refname'] - 1)), iterate(1000)
            matrix `rb' = r(b)
            matrix `rV' = r(V)
            local rel = `rb'[1, 1]
            local rel_se = sqrt(`rV'[1, 1])
            post `posthandle' ("`model'") ("`outcome'") ("`group'") (`l') (`shr') (`p') (`p_se') (`pp') (`pp_se') (`rel') (`rel_se')
        }
    }
    local pbar ""
    local sq ""
    local j = 0
    foreach l of local levs {
        local ++j
        local nm : word `j' of `cn'
        local w : display %14.12f `sh'[1, `j']
        local pbar "`pbar'+`w'*_b[`nm']"
        local sq "`sq'+`w'*_b[`nm']^2"
    }
    local pbar = substr("`pbar'", 2, .)
    local sq = substr("`sq'", 2, .)
    quietly nlcom (mean: 100*(`pbar')) (sd: 100*sqrt((`sq')-(`pbar')^2)) (cv: 100*sqrt((`sq')-(`pbar')^2)/(`pbar')), iterate(1000)
    matrix `db' = r(b)
    matrix `dV' = r(V)
    return scalar mean = `db'[1, 1]
    return scalar sd = `db'[1, 2]
    return scalar sd_se = sqrt(`dV'[2, 2])
    return scalar cv = `db'[1, 3]
    return scalar cv_se = sqrt(`dV'[3, 3])
    di as text "`model' | `outcome' | `group': mean " %6.2f `db'[1, 1] " %, SD " %6.2f `db'[1, 2] " pp (SE " %5.2f sqrt(`dV'[2, 2]) "), CV " %6.1f `db'[1, 3] " %"
end


capture program drop mg_name
program define mg_name, rclass
    syntax , Avar(name) Aval(integer) Gvar(name) Gval(integer)
    local cn : colnames e(b)
    local out ""
    foreach nm of local cn {
        if regexm("`nm'", "^([0-9]+)[a-z]*\.`avar'#([0-9]+)[a-z]*\.`gvar'$") {
            if real(regexs(1)) == `aval' & real(regexs(2)) == `gval' {
                local out "`nm'"
            }
        }
    }
    if "`out'" == "" {
        di as error "mg_name: cell `avar' = `aval' # `gvar' = `gval' not found in e(b)"
        exit 198
    }
    return local name "`out'"
end


capture program drop make_stack
program define make_stack
    * Keeps the sample and stacks it: post = 0 (pre-transfer outcome), post = 1 (post-transfer outcome); outcome in variable iwp
    * Both rows of a person stay in the same household cluster, so the svy standard errors account for the pre/post dependence
    syntax , SAMPle(varname) PREvar(varname) POSTvar(varname)
    keep if `sample' == 1
    gen long stack_id = _n
    expand 2
    bysort stack_id: gen byte post = _n - 1
    gen byte iwp = `prevar' if post == 0
    replace iwp = `postvar' if post == 1
    label define postlbl 0 "Pre-transfer" 1 "Post-transfer", replace
    label values post postlbl
    gen byte s_stack = !missing(iwp)
    svyset hh_cl [pw=dwt], vce(linearized)
end


capture program drop stack_change
program define stack_change, rclass
    * Requires stacked data (make_stack). Model: iwp on post x (skill, sector, controls); joint predictive margins pre and post
    * Reports per label: mean, skill gap (lowest minus highest level, pp; ratio), SD by skill and by sector (pp), CV, sector/skill ratio,
    *   their pre/post change (pp and %), and the difference between the relative change of skill and of sector dispersion
    syntax , POSThandle(name) [SKill(name) SKLo(integer 1) SKHi(integer 4) SECtor(name) CONTRols(string) LABel(string) LPM]
    if "`skill'" == "" local skill "skill_level"
    if "`sector'" == "" local sector "sector"
    tempname shk shs b V
    quietly levelsof `skill' if s_stack == 1 & post == 0, local(lk)
    quietly levelsof `sector' if s_stack == 1 & post == 0, local(ls)
    local kk : word count `lk'
    local ks : word count `ls'
    matrix `shk' = J(1, `kk', .)
    matrix `shs' = J(1, `ks', .)
    quietly sum dwt if s_stack == 1 & post == 0
    local tot = r(sum)
    local j = 0
    foreach l of local lk {
        local ++j
        quietly sum dwt if s_stack == 1 & post == 0 & `skill' == `l'
        matrix `shk'[1, `j'] = r(sum) / `tot'
    }
    local j = 0
    foreach l of local ls {
        local ++j
        quietly sum dwt if s_stack == 1 & post == 0 & `sector' == `l'
        matrix `shs'[1, `j'] = r(sum) / `tot'
    }
    if "`lpm'" == "" {
        quietly svy, subpop(s_stack): logit iwp i.post##(i.`skill' ib2.`sector' `controls')
    }
    else {
        quietly svy, subpop(s_stack): regress iwp i.post##(i.`skill' ib2.`sector' `controls')
    }
    local nsub = e(N_sub) / 2
    capture quietly margins post#`skill' post#`sector', subpop(s_stack) vce(unconditional) post
    local mrc = _rc
    if `mrc' == 498 {
        di as text "margins: numerical derivatives did not converge, second attempt with option nochainrule"
        quietly margins post#`skill' post#`sector', subpop(s_stack) vce(unconditional) post nochainrule
    }
    else if `mrc' != 0 {
        exit `mrc'
    }
    foreach a in 0 1 {
        local pk`a' ""
        local qk`a' ""
        local lo`a' ""
        local hi`a' ""
        local j = 0
        foreach l of local lk {
            local ++j
            mg_name, avar(post) aval(`a') gvar(`skill') gval(`l')
            local nm "`r(name)'"
            local w : display %14.12f `shk'[1, `j']
            local pk`a' "`pk`a''+`w'*_b[`nm']"
            local qk`a' "`qk`a''+`w'*_b[`nm']^2"
            if `l' == `sklo' local lo`a' "`nm'"
            if `l' == `skhi' local hi`a' "`nm'"
        }
        local pk`a' = substr("`pk`a''", 2, .)
        local qk`a' = substr("`qk`a''", 2, .)
        local ps`a' ""
        local qs`a' ""
        local j = 0
        foreach l of local ls {
            local ++j
            mg_name, avar(post) aval(`a') gvar(`sector') gval(`l')
            local nm "`r(name)'"
            local w : display %14.12f `shs'[1, `j']
            local ps`a' "`ps`a''+`w'*_b[`nm']"
            local qs`a' "`qs`a''+`w'*_b[`nm']^2"
        }
        local ps`a' = substr("`ps`a''", 2, .)
        local qs`a' = substr("`qs`a''", 2, .)
    }
    if "`lo0'" == "" | "`hi0'" == "" {
        di as error "stack_change: skill levels `sklo' / `skhi' not found in `skill'"
        exit 198
    }
    quietly nlcom (mean0: 100*(`pk0')) (mean1: 100*(`pk1')) (gap0: 100*(_b[`lo0']-_b[`hi0'])) (gap1: 100*(_b[`lo1']-_b[`hi1'])) (rr0: _b[`lo0']/_b[`hi0']) (rr1: _b[`lo1']/_b[`hi1']) (sdk0: 100*sqrt((`qk0')-(`pk0')^2)) (sdk1: 100*sqrt((`qk1')-(`pk1')^2)) (sds0: 100*sqrt((`qs0')-(`ps0')^2)) (sds1: 100*sqrt((`qs1')-(`ps1')^2)), post iterate(1000)
    foreach m in mean0 mean1 gap0 gap1 rr0 rr1 sdk0 sdk1 sds0 sds1 {
        post `posthandle' ("`label'") ("`m'") (_b[`m']) (_se[`m']) (`nsub')
    }
    quietly nlcom (mean_d: _b[mean1]-_b[mean0]) (mean_rel: 100*(_b[mean1]/_b[mean0]-1)) (gap_d: _b[gap1]-_b[gap0]) (gap_rel: 100*(_b[gap1]/_b[gap0]-1)) (rr_d: _b[rr1]-_b[rr0]) (sdk_d: _b[sdk1]-_b[sdk0]) (sdk_rel: 100*(_b[sdk1]/_b[sdk0]-1)) (sds_d: _b[sds1]-_b[sds0]) (sds_rel: 100*(_b[sds1]/_b[sds0]-1)) (cvk0: 100*_b[sdk0]/_b[mean0]) (cvk1: 100*_b[sdk1]/_b[mean1]) (cvs0: 100*_b[sds0]/_b[mean0]) (cvs1: 100*_b[sds1]/_b[mean1]) (cv_diff: (100*_b[sdk1]/_b[mean1]-100*_b[sdk0]/_b[mean0])-(100*_b[sds1]/_b[mean1]-100*_b[sds0]/_b[mean0])) (rel_diff: 100*(_b[sdk1]/_b[sdk0]-1)-100*(_b[sds1]/_b[sds0]-1)) (ratio0: _b[sds0]/_b[sdk0]) (ratio1: _b[sds1]/_b[sdk1]) (ratio_d: _b[sds1]/_b[sdk1]-_b[sds0]/_b[sdk0]), iterate(1000)
    matrix `b' = r(b)
    matrix `V' = r(V)
    local names : colnames `b'
    local j = 0
    foreach m of local names {
        local ++j
        post `posthandle' ("`label'") ("`m'") (`b'[1, `j']) (sqrt(`V'[`j', `j'])) (`nsub')
        return scalar `m' = `b'[1, `j']
        return scalar `m'_se = sqrt(`V'[`j', `j'])
    }
    di as text _n "`label' (N persons = `nsub')"
    di as text "  SD by skill:  pre " %6.2f _b[sdk0] "  post " %6.2f _b[sdk1] " pp"
    di as text "  SD by sector: pre " %6.2f _b[sds0] "  post " %6.2f _b[sds1] " pp"
    di as text "  Relative change SD skill minus sector: " %7.1f `b'[1, 15] " pp of % (SE " %5.1f sqrt(`V'[15, 15]) ")"
    di as text "  Sector/skill dispersion ratio: pre " %5.2f `b'[1, 16] "  post " %5.2f `b'[1, 17]
end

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
    capture noisily stack_change, posthandle(`posthandle') label("`label'") skill(`skill') sklo(`sklo') skhi(`skhi') sector(`sector') controls("`controls'") `lpm'
end

* Controls: M3 = main model (script 2.2); in subsamples where a control is constant, svy logit omits it
local ctrl_m3 "i.year c.dag c.dag2 i.sex i.citizen i.region i.hh_type i.other_earn3"
local ctrl_m3_noyear "c.dag c.dag2 i.sex i.citizen i.region i.hh_type i.other_earn3"
local ctrl_m3_nooe "i.year c.dag c.dag2 i.sex i.citizen i.region i.hh_type"
local ctrl_m4 "`ctrl_m3' i.contract i.hours_cat i.ftpt"

tempname pr
tempfile res_rob
postfile `pr' str40 label str12 measure double(est se n) using `res_rob', replace

capture noisily rob_run, posthandle(`pr') label("R0 main (M3)") controls("`ctrl_m3'")
capture noisily rob_run, posthandle(`pr') label("R0a gross (M1)") controls("i.year")
capture noisily rob_run, posthandle(`pr') label("R1 managers in level 3") skill(skill_level_m3) controls("`ctrl_m3'")
capture noisily rob_run, posthandle(`pr') label("R2 managers excluded") cond("manager == 0") controls("`ctrl_m3'")
capture noisily rob_run, posthandle(`pr') label("R3 skill (4) x sector groups (6)") sector(sector_g) controls("`ctrl_m3'")
capture noisily rob_run, posthandle(`pr') label("R4 broad skill (3) x sector groups (6)") skill(skill_broad) skhi(3) sector(sector_g) controls("`ctrl_m3'")
capture noisily rob_run, posthandle(`pr') label("R5 education instead of skill") cond("educ3 != 9") skill(educ3) skhi(3) controls("`ctrl_m3'")
capture noisily rob_run, posthandle(`pr') label("R6 threshold 50%") prevar(iwp_pre_50) postvar(iwp_post_50) controls("`ctrl_m3'")
capture noisily rob_run, posthandle(`pr') label("R7 threshold 70%") prevar(iwp_pre_70) postvar(iwp_post_70) controls("`ctrl_m3'")
capture noisily rob_run, posthandle(`pr') label("R8 years 2018 + 2022") cond("inlist(year, 2018, 2022)") controls("`ctrl_m3'")
capture noisily rob_run, posthandle(`pr') label("R9 years 2019 + 2023") cond("inlist(year, 2019, 2023)") controls("`ctrl_m3'")
capture noisily rob_run, posthandle(`pr') label("R10 years 2020 + 2024") cond("inlist(year, 2020, 2024)") controls("`ctrl_m3'")
capture noisily rob_run, posthandle(`pr') label("R11 without 2021, 2022") cond("!inlist(year, 2021, 2022)") controls("`ctrl_m3'")
capture noisily rob_run, posthandle(`pr') label("R12 full-time only") cond("ftpt == 1") controls("`ctrl_m3'")
capture noisily rob_run, posthandle(`pr') label("R13 Austrian citizens only") cond("citizen == 1") controls("`ctrl_m3'")
capture noisily rob_run, posthandle(`pr') label("R14 men only") cond("sex == 1") controls("`ctrl_m3'")
capture noisily rob_run, posthandle(`pr') label("R15 women only") cond("sex == 2") controls("`ctrl_m3'")
capture noisily rob_run, posthandle(`pr') label("R16 M3 LPM") controls("`ctrl_m3'") lpm
capture noisily rob_run, posthandle(`pr') label("R17 M4 LPM (lower bound)") controls("`ctrl_m4'") lpm
capture noisily rob_run, posthandle(`pr') label("R18 household type, no other earners") controls("`ctrl_m3_nooe'")
capture noisily rob_run, posthandle(`pr') label("R19 mediation sample") cond("s_med == 1") controls("`ctrl_m3'")

if `do_by_year' == 1 {
    forvalues y = 2018/2024 {
        capture noisily rob_run, posthandle(`pr') label("Y `y'") cond("year == `y'") controls("`ctrl_m3_noyear'")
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

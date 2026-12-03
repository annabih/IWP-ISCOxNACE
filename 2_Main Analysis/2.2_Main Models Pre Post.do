*******************************************************************************************************************************************************************************************
*** Title: Main models - skill level and sector, before and after social transfers
*** Aim: Nested logit models for both outcomes on the same sample; predictive margins by skill level and sector
***   The ladder follows the role of the variables (as in the SMD paper): first variables that precede both skill level and sector, then the job
***   characteristics, which are partly a consequence of sector and skill (mechanisms; decomposed in the mediation model, script 3.2)
***   M1a: skill level + year FE          M1b: sector + year FE          (each dimension alone: AUC in script 2.3)
***   M1:  skill level + sector + year FE                                (gross stratification, main text)
***   M2:  M1 + socio-demographics (age, age squared, sex, citizenship, region NUTS 1)
***   M3:  M2 + household type and other earners in the household        (MAIN MODEL)
***   M4:  M3 + job characteristics (contract, weekly hours, full-/part-time months): lower bound, not the effect of sector or skill
***   Not controlled: education (precedes the skill level of the job; controlling it would take the core of the skill gradient away: robustness
***   "education instead of skill" in 4.1)
*** Reported per model and outcome:
***   - predicted IWP rate (%) by group, contrast to the reference level in pp and % (reference: skill 4 = high, sector 2 = Industry)
***   - dispersion across groups: population-weighted SD of the group rates (pp) and CV (% of the mean), see the helper programs below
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

log using "$OUT/2.2_Main_Models_log.txt", text replace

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

use "$OUT/ISCOxNACE_Analysis.dta", clear
svyset hh_cl [pw=dwt], vce(linearized)

********************************************************************************
* Model specifications
********************************************************************************

local ctrl_demo "c.dag##c.dag i.sex i.citizen i.region"
local ctrl_hh "i.hh_type i.other_earn3"
local ctrl_job "i.contract i.hours_cat i.ftpt"

local m1a "i.skill_level ib2018.year"
local m1b "ib2.sector ib2018.year"
local m1 "i.skill_level ib2.sector ib2018.year"
local m2 "`m1' `ctrl_demo'"
local m3 "`m2' `ctrl_hh'"
local m4 "`m3' `ctrl_job'"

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
    foreach m in 1a 1b 1 2 3 4 {
        di _n(2) as result "=================== `y' - M`m': `m`m'' ==================="
        svy, subpop(s_main): logit `y' `m`m'', or
        estimates store m`m'_`y'
        local n = e(N_sub)
        if "`m'" != "1b" {
            quietly testparm i.skill_level
            local F = r(F)
            local df1 = r(df)
            local df2 = r(df_r)
            local pF = r(p)
            capture noisily grp_profile, group(skill_level) sample(s_main) ref(4) model("M`m'") outcome("`y'") posthandle(`ph')
            if _rc == 0 post `ps' ("M`m'") ("`y'") ("skill") (`n') (`F') (`df1') (`df2') (`pF') (r(mean)) (r(sd)) (r(sd_se)) (r(cv)) (r(cv_se))
        }
        if "`m'" != "1a" {
            quietly testparm i.sector
            local F = r(F)
            local df1 = r(df)
            local df2 = r(df_r)
            local pF = r(p)
            capture noisily grp_profile, group(sector) sample(s_main) ref(2) model("M`m'") outcome("`y'") posthandle(`ph')
            if _rc == 0 post `ps' ("M`m'") ("`y'") ("sector") (`n') (`F') (`df1') (`df2') (`pF') (r(mean)) (r(sd)) (r(sd_se)) (r(cv)) (r(cv_se))
        }
    }
}

postclose `ph'
postclose `ps'

********************************************************************************
* Odds ratio tables (appendix)
********************************************************************************

* Columns: M1a, M1b, M1, M2, M3 (main), M4
capture noisily esttab m1a_iwp_pre m1b_iwp_pre m1_iwp_pre m2_iwp_pre m3_iwp_pre m4_iwp_pre using "$OUT/Table_OR_pre.tex", eform se star(* 0.05 ** 0.01 *** 0.001) label stats(N_sub, labels("N")) drop(*.year) mtitles("M1a" "M1b" "M1" "M2" "M3 (main)" "M4") booktabs replace
capture noisily esttab m1a_iwp_post m1b_iwp_post m1_iwp_post m2_iwp_post m3_iwp_post m4_iwp_post using "$OUT/Table_OR_post.tex", eform se star(* 0.05 ** 0.01 *** 0.001) label stats(N_sub, labels("N")) drop(*.year) mtitles("M1a" "M1b" "M1" "M2" "M3 (main)" "M4") booktabs replace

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

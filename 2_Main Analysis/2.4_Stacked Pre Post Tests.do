*******************************************************************************************************************************************************************************************
*** Title: Formal pre/post comparison - stacked model
*** Aim: Test of H3 (transfers reduce the skill gradient more than the sector gradient) on the probability scale
***   Each employee enters twice (pre-transfer and post-transfer outcome); both rows share the household cluster, so the svy standard errors
***   account for the dependence. Model: iwp on post x (skill level, sector, controls). Joint predictive margins pre and post.
***   PART A: Dispersion test (program stack_change, defined below) for the model ladder of script 2.2 (M1 gross, M2 + demographics,
***           M3 + household = main model, M4 + job characteristics = lower bound), logit and linear probability model:
***           SD by skill and by sector pre and post (pp), CV, skill gap elementary minus high (pp, ratio), changes (pp and %),
***           rel_diff = relative change of the skill SD minus relative change of the sector SD (H3: negative),
***           ratio = SD sector / SD skill (H3: rises after transfers)
***   PART B: Transfer effect by group: pre/post change of the predicted IWP rate per skill level and sector (pp and %), M1 and M3 logit
*** Input: $OUT/ISCOxNACE_Analysis.dta
*** Output: $OUT/2.4_Stacked_log.txt, sheets 2.4_* in Results_2.4_Stacked.xlsx
*******************************************************************************************************************************************************************************************

capture log close
clear all
set more off

if "$SILC" == "" global SILC "/Users/anna/Library/Mobile Documents/com~apple~CloudDocs/1. Oxford/EU-SILC"
if "$OUT" == "" global OUT "/Users/anna/Desktop/USB/ISCO#NACE"

log using "$OUT/2.4_Stacked_log.txt", text replace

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

* Age enters as dag and dag2 (instead of c.dag##c.dag) because the controls are interacted with post; the predictive margins are identical
local ctrl_demo "c.dag c.dag2 i.sex i.citizen i.region"
local ctrl_hh "i.hh_type i.other_earn3"
local ctrl_job "i.contract i.hours_cat i.ftpt"

make_stack, sample(s_main) prevar(iwp_pre) postvar(iwp_post)


*******************************************************************************************************************************************************************************************
*** PART A: Dispersion test
*******************************************************************************************************************************************************************************************

di _n(2) as result "=================== PART A: Dispersion test, stacked model ==================="

tempname pc
tempfile res_stack
postfile `pc' str40 label str12 measure double(est se n) using `res_stack', replace

capture noisily stack_change, posthandle(`pc') label("M1 logit") controls("i.year")
capture noisily stack_change, posthandle(`pc') label("M2 logit") controls("i.year `ctrl_demo'")
capture noisily stack_change, posthandle(`pc') label("M3 logit (main)") controls("i.year `ctrl_demo' `ctrl_hh'")
capture noisily stack_change, posthandle(`pc') label("M4 logit") controls("i.year `ctrl_demo' `ctrl_hh' `ctrl_job'")
capture noisily stack_change, posthandle(`pc') label("M1 LPM") controls("i.year") lpm
capture noisily stack_change, posthandle(`pc') label("M3 LPM (main)") controls("i.year `ctrl_demo' `ctrl_hh'") lpm
capture noisily stack_change, posthandle(`pc') label("M4 LPM") controls("i.year `ctrl_demo' `ctrl_hh' `ctrl_job'") lpm

postclose `pc'


*******************************************************************************************************************************************************************************************
*** PART B: Transfer effect by group (M1 and M3 logit): predicted IWP pre and post, change in pp and %
*******************************************************************************************************************************************************************************************

di _n(2) as result "=================== PART B: Transfer effect by group ==================="

tempname pg rb rV
tempfile res_grp
postfile `pg' str10 model str12 group double(level p0 p0_se p1 p1_se d_pp d_pp_se d_rel d_rel_se) using `res_grp', replace

local bctrl_M1 "i.year"
local bctrl_M3 "i.year `ctrl_demo' `ctrl_hh'"

foreach spec in M1 M3 {
    di _n as result "--- `spec' ---"
    capture noisily svy, subpop(s_stack): logit iwp i.post##(i.skill_level ib2.sector `bctrl_`spec'')
    if _rc != 0 {
        di as error "Part B: model `spec' not estimated"
        continue
    }
    capture quietly margins post#skill_level post#sector, subpop(s_stack) vce(unconditional) post
    local mrc = _rc
    if `mrc' == 498 {
        di as text "margins: numerical derivatives did not converge, second attempt with option nochainrule"
        capture quietly margins post#skill_level post#sector, subpop(s_stack) vce(unconditional) post nochainrule
        local mrc = _rc
    }
    if `mrc' != 0 {
        di as error "Part B: margins for `spec' failed (r(`mrc'))"
        continue
    }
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
            capture quietly nlcom (rel: 100 * (_b[`n1'] / _b[`n0'] - 1)), iterate(1000)
            if _rc == 0 {
                matrix `rb' = r(b)
                matrix `rV' = r(V)
                local rel = `rb'[1, 1]
                local rel_se = sqrt(`rV'[1, 1])
            }
            else {
                local rel = .
                local rel_se = .
            }
            post `pg' ("`spec'") ("`g'") (`l') (`p0') (`p0_se') (`p1') (`p1_se') (`d') (`d_se') (`rel') (`rel_se')
            di as text "`spec' " %-12s "`g'" " " %3.0f `l' ": pre " %6.2f `p0' "  post " %6.2f `p1' "  diff " %7.2f `d' " pp  rel " %7.1f `rel' " %"
        }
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

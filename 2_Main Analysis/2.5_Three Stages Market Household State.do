*******************************************************************************************************************************************************************************************
*** Title: Three stages - market, household, state: where do the skill and the sector gradients arise, and where are they reduced?
*** Aim: Follows both gradients through three stages for the same persons (mediation sample s_med: analysis sample with a valid hourly wage)
***   Stage 1, market (individual earnings, script 1.4):
***     lowpay_h  gross hourly wage below 2/3 of the median (wage rate only)
***     lowpay_m  gross monthly earnings below 60 % of the median (wage rate x hours x months)
***   Stage 2, household: iwp_pre  = equivalised household income before social transfers below 60 % of the median (pooling, other earners)
***   Stage 3, state:     iwp_post = equivalised disposable household income below 60 % of the median (transfers)
***   PART A: M1 (skill + sector + year FE) and M3 (main model, script 2.2) for the four outcomes: rates by group (%), contrasts to the
***           reference (pp and %), population-weighted SD and CV of the group rates
***   PART B: AUC (Harrell's c) of year-only, skill-only, sector-only and skill + sector models per outcome; difference sector minus skill (SE)
***   PART C: Dominance analysis skill vs sector (McFadden's R2): gross (year FE in all models) and net (year, demographics, household in all)
***   PART D: Stacked tests between consecutive stages (programs make_stack and stack_change as in script 2.4; "pre" = earlier stage,
***           "post" = later stage): D1 lowpay_h -> lowpay_m (working time and months), D2 lowpay_m -> iwp_pre (household),
***           D3 iwp_pre -> iwp_post (transfers), each for M1 and M3. D1 and D2 compare outcomes with different thresholds: read the relative
***           changes (sdk_rel, sds_rel, rel_diff) and the sector/skill ratio, not the levels
***   Reading: a sector gradient that is already large at stage 1 comes from wages and working time in the sector; one that arises at stage 2
***   comes from the households in which the sector's employees live; stage 3 shows what the transfers offset
*** Input: $OUT/ISCOxNACE_Analysis.dta
*** Output: $OUT/2.5_Three_Stages_log.txt, sheets 2.5_* in Results_2.5_Three_Stages.xlsx
*** Requires: somersd, domin (ssc)
*** Runtime: Part D estimates six stacked svy models with joint margins (several minutes each)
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

log using "$OUT/2.5_Three_Stages_log.txt", text replace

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


********************************************************************************
* Programs of this script
* stage_run: reloads the data, stacks two stages of the same persons and runs stack_change | dom_post: posts the last domin run (as in 2.3)
********************************************************************************

capture program drop stage_run
program define stage_run
    syntax , LABel(string) POSThandle(name) FROM(name) TO(name) [CONTRols(string) LPM]
    use "$OUT/ISCOxNACE_Analysis.dta", clear
    quietly replace s_med = 0 if missing(`from', `to')
    quietly count if s_med == 1
    di _n(2) as result "=================== `label' (N = " r(N) ") ==================="
    make_stack, sample(s_med) prevar(`from') postvar(`to')
    capture noisily stack_change, posthandle(`posthandle') label("`label'") controls("`controls'") `lpm'
end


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


use "$OUT/ISCOxNACE_Analysis.dta", clear
svyset hh_cl [pw=dwt], vce(linearized)

local outcomes "lowpay_h lowpay_m iwp_pre iwp_post"
local ctrl_m3 "c.dag##c.dag i.sex i.citizen i.region i.hh_type i.other_earn3"
local spec_M1 "i.skill_level ib2.sector ib2018.year"
local spec_M3 "i.skill_level ib2.sector ib2018.year `ctrl_m3'"

di _n as result "=== Rates by stage (mediation sample, weighted, %) ==="
foreach y of local outcomes {
    quietly sum `y' [aw=dwt] if s_med == 1
    di as text %-10s "`y'" %8.2f 100 * r(mean) "   (N = " r(N) ")"
}


*******************************************************************************************************************************************************************************************
*** PART A: Rates by group, contrasts, dispersion per stage (M1 and M3)
*******************************************************************************************************************************************************************************************

tempname ph ps
tempfile res_prof res_sum
postfile `ph' str6 model str10 outcome str12 group double(level share p p_se pp pp_se rel rel_se) using `res_prof', replace
postfile `ps' str6 model str10 outcome str12 group double(n mean sd sd_se cv cv_se) using `res_sum', replace

foreach y of local outcomes {
    foreach m in M1 M3 {
        di _n(2) as result "=================== PART A: `y' - `m' ==================="
        capture noisily svy, subpop(s_med): logit `y' `spec_`m''
        if _rc != 0 {
            continue
        }
        local n = e(N_sub)
        capture noisily grp_profile, group(skill_level) sample(s_med) ref(4) model("`m'") outcome("`y'") posthandle(`ph')
        if _rc == 0 post `ps' ("`m'") ("`y'") ("skill") (`n') (r(mean)) (r(sd)) (r(sd_se)) (r(cv)) (r(cv_se))
        capture noisily grp_profile, group(sector) sample(s_med) ref(2) model("`m'") outcome("`y'") posthandle(`ph')
        if _rc == 0 post `ps' ("`m'") ("`y'") ("sector") (`n') (r(mean)) (r(sd)) (r(sd_se)) (r(cv)) (r(cv_se))
    }
}

postclose `ph'
postclose `ps'


*******************************************************************************************************************************************************************************************
*** PART B: AUC per stage
*******************************************************************************************************************************************************************************************

di _n(2) as result "=================== PART B: AUC (Harrell's c) ==================="

tempname pa
tempfile res_auc
postfile `pa' str10 outcome str24 measure double(est se lo hi) using `res_auc', replace
local crit = invnormal(0.975)

foreach y of local outcomes {
    di _n as result "--- `y' ---"
    quietly svy, subpop(s_med): logit `y' ib2018.year
    predict double pr_yr if s_med == 1, pr
    quietly svy, subpop(s_med): logit `y' i.skill_level ib2018.year
    predict double pr_sk if s_med == 1, pr
    quietly svy, subpop(s_med): logit `y' ib2.sector ib2018.year
    predict double pr_se if s_med == 1, pr
    quietly svy, subpop(s_med): logit `y' i.skill_level ib2.sector ib2018.year
    predict double pr_ss if s_med == 1, pr

    somersd `y' pr_yr pr_sk pr_se pr_ss if s_med == 1 [pw=dwt], transf(c) cluster(hh_cl)
    foreach v in pr_yr pr_sk pr_se pr_ss {
        local e = _b[`v']
        local s = _se[`v']
        post `pa' ("`y'") ("AUC `v'") (`e') (`s') (`e' - `crit' * `s') (`e' + `crit' * `s')
    }
    local d1 "pr_sk - pr_yr"
    local d2 "pr_se - pr_yr"
    local d3 "pr_se - pr_sk"
    local l1 "skill over year"
    local l2 "sector over year"
    local l3 "sector minus skill"
    forvalues k = 1/3 {
        quietly lincom `d`k''
        post `pa' ("`y'") ("`l`k''") (r(estimate)) (r(se)) (r(estimate) - `crit' * r(se)) (r(estimate) + `crit' * r(se))
        di as text %-22s "`l`k''" %8.4f r(estimate) " (SE " %6.4f r(se) ")"
    }
    drop pr_*
}

postclose `pa'


*******************************************************************************************************************************************************************************************
*** PART C: Dominance analysis per stage
*******************************************************************************************************************************************************************************************

di _n(2) as result "=================== PART C: Dominance analysis ==================="

foreach stub in skd sed yrd sxd cid rgd hhd oed {
    capture drop `stub'_*
}
quietly tab skill_level if s_med == 1, gen(skd_)
quietly tab sector if s_med == 1, gen(sed_)
quietly tab year if s_med == 1, gen(yrd_)
quietly tab sex if s_med == 1, gen(sxd_)
quietly tab citizen if s_med == 1, gen(cid_)
quietly tab region if s_med == 1, gen(rgd_)
quietly tab hh_type if s_med == 1, gen(hhd_)
quietly tab other_earn3 if s_med == 1, gen(oed_)

* Base categories dropped: skill 4 (high), sector 2 (Industry), first level of all other variables
unab skall : skd_*
local skbase "skd_4"
local sklist : list skall - skbase
unab seall : sed_*
local sebase "sed_2"
local selist : list seall - sebase
foreach stub in yrd sxd cid rgd hhd oed {
    unab all_`stub' : `stub'_*
    gettoken first_`stub' rest_`stub' : all_`stub'
}
local yrlist "`rest_yrd'"
local demolist "dag dag2 `rest_sxd' `rest_cid' `rest_rgd'"
local hhlist "`rest_hhd' `rest_oed'"

tempname pd
tempfile res_dom
postfile `pd' str10 outcome str28 spec str14 set double(gendom std share_sets fit_overall) using `res_dom', replace

foreach y of local outcomes {
    di _n as result "--- `y': skill vs sector, year FE in all models (gross) ---"
    capture noisily domin `y' if s_med == 1 [pw=dwt], reg(logit) fitstat(e(r2_p)) sets((`sklist') (`selist')) all(`yrlist')
    if _rc == 0 dom_post, posthandle(`pd') outcome("`y'") spec("gross") setnames("skill sector")
    di _n as result "--- `y': skill vs sector, year FE, demographics and household in all models (net) ---"
    capture noisily domin `y' if s_med == 1 [pw=dwt], reg(logit) fitstat(e(r2_p)) sets((`sklist') (`selist')) all(`yrlist' `demolist' `hhlist')
    if _rc == 0 dom_post, posthandle(`pd') outcome("`y'") spec("net (M3)") setnames("skill sector")
}

postclose `pd'


*******************************************************************************************************************************************************************************************
*** PART D: Stacked tests between consecutive stages (each run reloads the data)
*******************************************************************************************************************************************************************************************

di _n(2) as result "=================== PART D: Stacked tests between stages ==================="

* Age enters as dag and dag2 because the controls are interacted with the stage indicator (as in script 2.4)
local m3c "i.year c.dag c.dag2 i.sex i.citizen i.region i.hh_type i.other_earn3"

tempname pc
tempfile res_stack
postfile `pc' str40 label str12 measure double(est se n) using `res_stack', replace

capture noisily stage_run, posthandle(`pc') label("D1 hourly -> monthly, M1") from(lowpay_h) to(lowpay_m) controls("i.year")
capture noisily stage_run, posthandle(`pc') label("D1 hourly -> monthly, M3") from(lowpay_h) to(lowpay_m) controls("`m3c'")
capture noisily stage_run, posthandle(`pc') label("D2 monthly -> household, M1") from(lowpay_m) to(iwp_pre) controls("i.year")
capture noisily stage_run, posthandle(`pc') label("D2 monthly -> household, M3") from(lowpay_m) to(iwp_pre) controls("`m3c'")
capture noisily stage_run, posthandle(`pc') label("D3 household -> transfers, M1") from(iwp_pre) to(iwp_post) controls("i.year")
capture noisily stage_run, posthandle(`pc') label("D3 household -> transfers, M3") from(iwp_pre) to(iwp_post) controls("`m3c'")

postclose `pc'


********************************************************************************
* Export
********************************************************************************

use `res_prof', clear
format share p p_se pp pp_se rel rel_se %9.3f
capture noisily export excel using "$OUT/Results_2.5_Three_Stages.xlsx", sheet("2.5_A_profiles") sheetreplace firstrow(variables)

use `res_sum', clear
format mean sd sd_se cv cv_se %9.3f
di _n as result "=== Part A: dispersion of the group rates by stage ==="
list model outcome group n mean sd cv, noobs abbreviate(10) sepby(model)
capture noisily export excel using "$OUT/Results_2.5_Three_Stages.xlsx", sheet("2.5_A_summary") sheetreplace firstrow(variables)

use `res_auc', clear
format est se lo hi %9.4f
list, noobs abbreviate(12) sepby(outcome)
capture noisily export excel using "$OUT/Results_2.5_Three_Stages.xlsx", sheet("2.5_B_AUC") sheetreplace firstrow(variables)

use `res_dom', clear
format gendom std fit_overall %9.5f
format share_sets %9.2f
list, noobs abbreviate(12) sepby(outcome spec)
capture noisily export excel using "$OUT/Results_2.5_Three_Stages.xlsx", sheet("2.5_C_dominance") sheetreplace firstrow(variables)

use `res_stack', clear
format est se %9.3f
list label measure est se, noobs abbreviate(12) sepby(label)
capture noisily export excel using "$OUT/Results_2.5_Three_Stages.xlsx", sheet("2.5_D_stacked") sheetreplace firstrow(variables)

di as result "=== FERTIG ==="
log close

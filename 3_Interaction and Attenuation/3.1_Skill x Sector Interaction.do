*******************************************************************************************************************************************************************************************
*** Title: Skill x sector interaction - does the skill gradient differ between sectors?
*** Aim: Exploratory question of the paper: is low skill a poverty risk everywhere, or only in some sectors (and is sector a risk only for the low-skilled)?
***   PART A: Logit with skill_level x sector_g (6 sector groups; the 4 x 13 table has too many sparse cells), pre and post, M1 (year FE) and M3
***           (main model: year, demographics, household; see script 2.2). The joint Wald test of the interaction terms is on the log-odds
***           scale and is reported only; it does not show whether the gaps in probabilities differ (Ai and Norton 2003; Mize 2019)
***   PART B: Predicted IWP rate per skill x sector cell (%), with unweighted cell N; cells with N < 50 are flagged and not interpreted
***   PART C: Second differences on the probability scale (Mize 2019; Long and Mustillo 2021): skill gap per sector group (elementary minus high,
***           medium minus high, in pp) and its difference to the reference sector group (1 = agriculture, industry, construction); joint test that all
***           second differences are zero; relative gap (elementary / high) per sector
***   PART D: Optional MAIHDA (Evans et al. 2018; Merlo 2018): random intercepts for the 4 x 13 skill x sector strata. VPC of the null model
***           (share of the latent variance between strata), PCV after adding the skill and sector main effects (share of the between-stratum variance
***           that is additive). Remaining between-stratum variance = interaction. Point estimates only; level-1 weights RB050, strata not sampled
*** Input: $OUT/ISCOxNACE_Analysis.dta
*** Output: $OUT/3.1_Interaction_log.txt, sheets 3.1_* in Results_3.1_Interaction.xlsx
*******************************************************************************************************************************************************************************************

capture log close
clear all
set more off
set emptycells drop

if "$SILC" == "" global SILC "/Users/anna/Library/Mobile Documents/com~apple~CloudDocs/1. Oxford/EU-SILC"
if "$OUT" == "" global OUT "/Users/anna/Desktop/USB/ISCO#NACE"

* MAIHDA off by default: melogit with pweights did not converge in the first run ("initial values not feasible")
local do_maihda 0
local min_cell 50

log using "$OUT/3.1_Interaction_log.txt", text replace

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

* Controls of the main model M3 (script 2.2): demographics and household; job characteristics are mechanisms (script 3.2)
local ctrl_m3 "c.dag##c.dag i.sex i.citizen i.region i.hh_type i.other_earn3"

********************************************************************************
* Cell sizes (unweighted)
********************************************************************************

di _n as result "=== Unweighted N per skill x sector_g cell ==="
tab sector_g skill_level if s_main == 1

tempname cn
matrix `cn' = J(4, 6, 0)
forvalues k = 1/4 {
    forvalues s = 1/6 {
        quietly count if s_main == 1 & skill_level == `k' & sector_g == `s'
        matrix `cn'[`k', `s'] = r(N)
    }
}


*******************************************************************************************************************************************************************************************
*** PART A-C: Interaction models, cell margins, second differences
*******************************************************************************************************************************************************************************************

tempname pcell psd pjt rb rV
tempfile res_cell res_sd res_jt
postfile `pcell' str10 outcome str4 spec double(skill sector_g n p p_se) using `res_cell', replace
postfile `psd' str10 outcome str4 spec str10 measure double(sector_g est se n_lo n_hi) using `res_sd', replace
postfile `pjt' str10 outcome str4 spec str24 test double(F df1 df2 p) using `res_jt', replace

foreach y in iwp_pre iwp_post {
    foreach spec in M1 M3 {
        local ctrl "ib2018.year"
        if "`spec'" == "M3" local ctrl "ib2018.year `ctrl_m3'"

        di _n(2) as result "=================== `y' - `spec': skill_level x sector_g ==================="
        svy, subpop(s_main): logit `y' i.skill_level##i.sector_g `ctrl'
        estimates store int_`y'_`spec'

        * PART A: joint Wald test of the interaction terms (log-odds scale)
        quietly testparm i.skill_level#i.sector_g
        post `pjt' ("`y'") ("`spec'") ("interaction (log-odds)") (r(F)) (r(df)) (r(df_r)) (r(p))
        di as text "Joint test of interaction terms (log-odds scale): F = " %7.2f r(F) ", p = " %6.4f r(p)

        * PART B: cell margins
        capture quietly margins skill_level#sector_g, subpop(s_main) vce(unconditional) post
        local mrc = _rc
        if `mrc' == 498 {
            di as text "margins: numerical derivatives did not converge, second attempt with option nochainrule"
            quietly margins skill_level#sector_g, subpop(s_main) vce(unconditional) post nochainrule
        }
        else if `mrc' != 0 {
            exit `mrc'
        }
        estimates store mg_`y'_`spec'
        forvalues k = 1/4 {
            forvalues s = 1/6 {
                local n = `cn'[`k', `s']
                if `n' > 0 {
                    mg_name, avar(skill_level) aval(`k') gvar(sector_g) gval(`s')
                    local nm "`r(name)'"
                    post `pcell' ("`y'") ("`spec'") (`k') (`s') (`n') (100 * _b[`nm']) (100 * _se[`nm'])
                }
            }
        }

        * PART C: skill gaps per sector group and second differences (reference sector group 1)
        * Cells without observations are skipped (they have no margin); the reference cells of sector group 1 are large
        mg_name, avar(skill_level) aval(4) gvar(sector_g) gval(1)
        local hi_ref "`r(name)'"
        mg_name, avar(skill_level) aval(1) gvar(sector_g) gval(1)
        local el_ref "`r(name)'"
        mg_name, avar(skill_level) aval(2) gvar(sector_g) gval(1)
        local me_ref "`r(name)'"
        local sdtest ""
        forvalues s = 1/6 {
            local n_el = `cn'[1, `s']
            local n_me = `cn'[2, `s']
            local n_hi = `cn'[4, `s']
            if `n_hi' > 0 {
                mg_name, avar(skill_level) aval(4) gvar(sector_g) gval(`s')
                local hi "`r(name)'"
            }
            if `n_hi' > 0 & `n_el' > 0 {
                mg_name, avar(skill_level) aval(1) gvar(sector_g) gval(`s')
                local el "`r(name)'"
                quietly lincom 100 * (_b[`el'] - _b[`hi'])
                post `psd' ("`y'") ("`spec'") ("gap_el_hi") (`s') (r(estimate)) (r(se)) (`n_el') (`n_hi')
                quietly nlcom (rr: _b[`el'] / _b[`hi']), iterate(1000)
                matrix `rb' = r(b)
                matrix `rV' = r(V)
                post `psd' ("`y'") ("`spec'") ("rr_el_hi") (`s') (`rb'[1, 1]) (sqrt(`rV'[1, 1])) (`n_el') (`n_hi')
                if `s' > 1 {
                    quietly lincom 100 * ((_b[`el'] - _b[`hi']) - (_b[`el_ref'] - _b[`hi_ref']))
                    post `psd' ("`y'") ("`spec'") ("sd_el_hi") (`s') (r(estimate)) (r(se)) (`n_el') (`n_hi')
                    local sdtest "`sdtest' (_b[`el'] - _b[`hi'] - _b[`el_ref'] + _b[`hi_ref'] = 0)"
                }
            }
            if `n_hi' > 0 & `n_me' > 0 {
                mg_name, avar(skill_level) aval(2) gvar(sector_g) gval(`s')
                local me "`r(name)'"
                quietly lincom 100 * (_b[`me'] - _b[`hi'])
                post `psd' ("`y'") ("`spec'") ("gap_me_hi") (`s') (r(estimate)) (r(se)) (`n_me') (`n_hi')
                if `s' > 1 {
                    quietly lincom 100 * ((_b[`me'] - _b[`hi']) - (_b[`me_ref'] - _b[`hi_ref']))
                    post `psd' ("`y'") ("`spec'") ("sd_me_hi") (`s') (r(estimate)) (r(se)) (`n_me') (`n_hi')
                }
            }
        }
        * Joint test: elementary-high gap equal in all sector groups (probability scale)
        if "`sdtest'" != "" {
            quietly test `sdtest'
            post `pjt' ("`y'") ("`spec'") ("equal gaps el-hi (prob.)") (r(F)) (r(df)) (r(df_r)) (r(p))
            di as text "Joint test equal elementary-high gaps across sector groups (probability scale): F = " %7.2f r(F) ", p = " %6.4f r(p)
        }
    }
}

postclose `pcell'
postclose `psd'
postclose `pjt'

preserve
use `res_cell', clear
gen byte small_cell = (n < `min_cell')
format p p_se %9.2f
capture noisily export excel using "$OUT/Results_3.1_Interaction.xlsx", sheet("3.1_B_cells") sheetreplace firstrow(variables)
use `res_sd', clear
gen byte small_cell = (min(n_lo, n_hi) < `min_cell')
format est se %9.3f
list outcome spec measure sector_g est se small_cell if inlist(measure, "gap_el_hi", "sd_el_hi"), noobs abbreviate(10) sepby(outcome spec)
capture noisily export excel using "$OUT/Results_3.1_Interaction.xlsx", sheet("3.1_C_second_diff") sheetreplace firstrow(variables)
use `res_jt', clear
format F p %9.4f
list, noobs abbreviate(12)
capture noisily export excel using "$OUT/Results_3.1_Interaction.xlsx", sheet("3.1_A_tests") sheetreplace firstrow(variables)
restore


*******************************************************************************************************************************************************************************************
*** PART D: MAIHDA (optional)
*** VPC = var_u / (var_u + pi^2/3); PCV = (var_null - var_main) / var_null
*******************************************************************************************************************************************************************************************

if `do_maihda' == 1 {
    di _n(2) as result "=================== PART D: MAIHDA, skill x sector strata (4 x 13) ==================="
    egen int stratum = group(skill_level sector) if s_main == 1
    quietly tab stratum if s_main == 1
    di as text "Number of strata: " r(r)

    tempname pm
    tempfile res_m
    postfile `pm' str10 outcome str6 model double(var_u vpc) using `res_m', replace
    foreach y in iwp_pre iwp_post {
        capture noisily melogit `y' ib2018.year if s_main == 1 [pw=dwt] || stratum:
        if _rc == 0 {
            quietly estat icc
            local icc0 = r(icc2)
            local v0 = `icc0' * (_pi^2 / 3) / (1 - `icc0')
            post `pm' ("`y'") ("null") (`v0') (100 * `icc0')
        }
        capture noisily melogit `y' ib2018.year i.skill_level ib2.sector if s_main == 1 [pw=dwt] || stratum:
        if _rc == 0 {
            quietly estat icc
            local icc1 = r(icc2)
            local v1 = `icc1' * (_pi^2 / 3) / (1 - `icc1')
            post `pm' ("`y'") ("main") (`v1') (100 * `icc1')
            di as text "`y': VPC null " %6.2f 100 * `icc0' " %, VPC main effects " %6.2f 100 * `icc1' " %, PCV " %6.1f 100 * (`v0' - `v1') / `v0' " %"
        }
    }
    postclose `pm'
    preserve
    use `res_m', clear
    gen double pcv = .
    if _N > 0 bysort outcome (model): replace pcv = 100 * (var_u[_N] - var_u[1]) / var_u[_N] if model == "main" & _N == 2
    format var_u vpc pcv %9.3f
    list, noobs
    capture noisily export excel using "$OUT/Results_3.1_Interaction.xlsx", sheet("3.1_D_MAIHDA") sheetreplace firstrow(variables)
    restore
}

di as result "=== FERTIG ==="
log close

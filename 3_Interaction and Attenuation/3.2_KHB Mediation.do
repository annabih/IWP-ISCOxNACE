*******************************************************************************************************************************************************************************************
*** Title: Mechanisms - how much of the sector and the skill gradient runs through wages, working time, months of employment and contracts?
*** Aim: KHB decomposition (Karlson, Holm and Breen 2012; Kohler, Karlson and Holm 2011) of the gradients of the main model M3 (script 2.2)
***   Logit coefficients of nested models are not comparable (rescaling; Mood 2010). KHB replaces the mediators in the reduced model by their
***   residuals from a regression on the key variables and the concomitants. The reduced and the full model then have the same linear predictor,
***   and the total effect (reduced model) splits exactly into a direct part (full model) and an indirect part (difference)
***   PART A: Sample check and mediator profile: M3 on the analysis sample (s_main) and on the mediation sample (s_med = valid hourly wage),
***           IWP rates by skill level and sector with contrasts (pp and %) and SD of the group rates; weighted means of the mediators by group
***   PART B: Composition (s_main): key = skill level, added = sector, and key = sector, added = skill level; concomitants = controls of M3
***           (year, demographics, household). How much of one gradient is the composition of the other dimension?
***   PART C: Mediation (s_med, main): key = sector (concomitants: year, demographics, household, skill level) and key = skill level
***           (concomitants: year, demographics, household, sector). Mediator blocks:
***             wage      log gross hourly wage (lnwage)
***             time      weekly hours (hours_cat) and full-/part-time months (ftpt)
***             months    months as employee in the income reference year (cont_cat)
***             contract  permanent / temporary contract (contract)
***   PART D: Working time as a concomitant instead of a mediator (part-time work can precede the choice of the job, e.g. because of care work;
***           it is then a confounder rather than a mechanism). Mediator blocks: wage, months, contract (block "time_ctrl" stays empty)
***   PART E: Job stayers only (no job change since last year, PL160): occupation and sector refer to the job at the interview, incomes to the
***           previous year; for job stayers both refer to the same job. Skipped if PL160 is missing for most persons
***   Every part for iwp_pre and iwp_post: the comparison shows which mechanisms the transfers offset
*** Block contributions (program ab_contrib): indirect part of key k = sum over mediators j of a_jk x b_j, where a_jk = coefficient of k in the
***   weighted OLS of mediator j on keys and concomitants (the KHB residualisation) and b_j = coefficient of j in the full logit. Reduced = full +
***   sum of a_jk x b_j holds exactly, so the blocks add up to the khb difference (column chk_diff). Shares in % of the total (reduced) effect
*** Probability scale: reduced and full model have the same linear predictor, so all parts on the probability scale are the logit parts times
***   one factor (weighted mean of p(1 - p)): columns pp_*; the shares are the same on both scales. khb with option ape gives standard errors
*** Summary per gradient (row key = "avg"): weighted average over the non-reference groups (weights: population shares), and the
***   population-weighted SD of the group coefficients (reference group = 0) in the reduced and the full model and without each block
***   (sd_share = % of the dispersion of the gradient that runs through the mediators). Shares of single groups with a small total effect are unstable
*** Survey design: khb does not support the svy prefix. Point estimates use [pw=dwt] and equal the svy estimates; standard errors are clustered by
***   household (vce(cluster hh_cl)) on the estimation sample. Part A uses svy, subpop()
*** Caveat: hourly wage = gross annual employee income / (months x 52/12 x usual weekly hours at the interview). Earnings enter both the wage and
***   the outcome (division bias), and hours refer to the interview, months and earnings to the income reference year
*** Input: $OUT/ISCOxNACE_Analysis.dta
*** Output: $OUT/3.2_KHB_Mediation_log.txt, sheets 3.2_* in Results_3.2_Mediation.xlsx
*** Requires: khb (ssc)
*******************************************************************************************************************************************************************************************

capture log close
clear all
set more off

* Install missing packages (needs internet once)
capture which khb
if _rc ssc install khb

if "$SILC" == "" global SILC "/Users/anna/Library/Mobile Documents/com~apple~CloudDocs/1. Oxford/EU-SILC"
if "$OUT" == "" global OUT "/Users/anna/Desktop/USB/ISCO#NACE"

log using "$OUT/3.2_KHB_Mediation_log.txt", text replace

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
* mk_dummies: dummy sets for khb, variable lists returned to the caller (c_local) | khb_pull: posts e(b) and e(V) of the last khb run
* ab_contrib: block contributions from the paths a and b, weighted average and SD of the gradient | med_run: khb (logit, ape) and ab_contrib
********************************************************************************

capture program drop mk_dummies
program define mk_dummies
    * Builds the dummy sets on the data in memory (khb needs plain variables) and returns the variable lists to the caller
    * Base categories: skill 4 (high), sector 2 (Industry), first observed level of all other variables
    foreach stub in sk se yrd sxd cid rgd hhd oed hod ftd ctd cod {
        capture drop `stub'_*
    }
    forvalues k = 1/3 {
        quietly gen byte sk_`k' = (skill_level == `k') if !missing(skill_level)
        local lab : label (skill_level) `k'
        label variable sk_`k' "`lab'"
    }
    quietly levelsof sector, local(slev)
    foreach s of local slev {
        if `s' != 2 {
            quietly gen byte se_`s' = (sector == `s') if !missing(sector)
            local lab : label (sector) `s'
            label variable se_`s' "`lab'"
        }
    }
    local vars "year sex citizen region hh_type other_earn3 hours_cat ftpt cont_cat contract"
    local stubs "yrd sxd cid rgd hhd oed hod ftd ctd cod"
    local nv : word count `vars'
    forvalues i = 1/`nv' {
        local v : word `i' of `vars'
        local st : word `i' of `stubs'
        local r_`st' ""
        quietly count if !missing(`v')
        if r(N) > 0 {
            quietly tab `v', gen(`st'_)
            unab all : `st'_*
            gettoken first rest : all
            local r_`st' "`rest'"
        }
    }
    unab sk : sk_*
    unab se : se_*
    c_local sklist "`sk'"
    c_local selist "`se'"
    c_local yrlist "`r_yrd'"
    c_local demolist "dag dag2 `r_sxd' `r_cid' `r_rgd'"
    c_local hhlist "`r_hhd' `r_oed'"
    c_local wagelist "lnwage"
    c_local wtlist "`r_hod' `r_ftd'"
    c_local contlist "`r_ctd'"
    c_local ctrlist "`r_cod'"
end


capture program drop khb_pull
program define khb_pull
    * Posts every element of e(b) of the last khb run (equation = key variable, column = Reduced / Full / Diff) with its standard error
    syntax , POSThandle(name) PART(string) OUTcome(string) KEYSET(string) SCALE(string)
    tempname b V
    matrix `b' = e(b)
    matrix `V' = e(V)
    local nobs = e(N)
    local cn : colfullnames `b'
    local j = 0
    foreach c of local cn {
        local ++j
        local eq ""
        local nm "`c'"
        local pos = strpos("`c'", ":")
        if `pos' > 0 {
            local eq = substr("`c'", 1, `pos' - 1)
            local nm = substr("`c'", `pos' + 1, .)
        }
        local lab ""
        capture local lab : variable label `eq'
        post `posthandle' ("`part'") ("`outcome'") ("`keyset'") ("`scale'") ("`eq'") ("`nm'") (`"`lab'"') (`b'[1, `j']) (sqrt(`V'[`j', `j'])) (`nobs')
    }
end


capture program drop ab_contrib
program define ab_contrib
    * Block contributions to the KHB difference from the paths: indirect part of key k = sum over mediators j of a_jk x b_j
    * Posts one row per key and a summary row (key = "avg") to bpost, and the paths a_jk and b_j to ppost
    syntax , Y(varname) KEYVARS(varlist) NAMes(string) PART(string) KEYSET(string) BPost(name) PPost(name) [CONCOMitant(varlist) MEDA(varlist) MEDB(varlist) MEDC(varlist) MEDD(varlist) KHBmat(name)]
    local meds "`meda' `medb' `medc' `medd'"
    local meds : list retokenize meds
    local na : word 1 of `names'
    local nb : word 2 of `names'
    local nc : word 3 of `names'
    local nd : word 4 of `names'
    tempvar touse pr fd
    * Full model on the khb sample (complete cases of all variables)
    quietly logit `y' `keyvars' `concomitant' `meds' [pw=dwt]
    quietly gen byte `touse' = e(sample)
    local nobs = e(N)
    foreach k of local keys {
        local f_`k' = _b[`k']
    }
    foreach j of local meds {
        local b_`j' = _b[`j']
    }
    quietly predict double `pr' if `touse' == 1, pr
    quietly gen double `fd' = `pr' * (1 - `pr') if `touse' == 1
    quietly sum `fd' [aw=dwt] if `touse' == 1
    local apef = r(mean)
    * Population shares of the key groups (reference group = 1 - sum)
    quietly sum dwt if `touse' == 1
    local tot = r(sum)
    local shsum = 0
    foreach k of local keys {
        quietly sum dwt if `touse' == 1 & `k' == 1
        local sh_`k' = r(sum) / `tot'
        local shsum = `shsum' + `sh_`k''
    }
    * Paths a: weighted OLS of each mediator on keys and concomitants (KHB residualisation) on the same sample
    foreach j of local meds {
        quietly regress `j' `keyvars' `concomitant' [pw=dwt] if `touse' == 1
        foreach k of local keys {
            local a_`j'_`k' = _b[`k']
            post `ppost' ("`part'") ("`y'") ("`keyset'") ("`k'") ("`j'") (`a_`j'_`k'') (`b_`j'') (`a_`j'_`k'' * `b_`j'')
        }
    }
    * Quantities accumulated over the groups for the weighted average (s_*) and the SD (q_*)
    local qlist "red full ind"
    foreach bl in a b c d {
        if "`med`bl''" != "" local qlist "`qlist' c_`bl' no_`bl'"
    }
    foreach q of local qlist {
        local s_`q' = 0
        local q_`q' = 0
    }
    foreach k of local keys {
        local ind = 0
        foreach bl in a b c d {
            local c_`bl' = .
            local no_`bl' = .
            if "`med`bl''" != "" {
                local c_`bl' = 0
                foreach j of local med`bl' {
                    local c_`bl' = `c_`bl'' + `a_`j'_`k'' * `b_`j''
                }
                local ind = `ind' + `c_`bl''
            }
        }
        local full = `f_`k''
        local red = `full' + `ind'
        foreach bl in a b c d {
            if "`med`bl''" != "" local no_`bl' = `red' - `c_`bl''
        }
        foreach q of local qlist {
            local s_`q' = `s_`q'' + `sh_`k'' * (``q'')
            local q_`q' = `q_`q'' + `sh_`k'' * (``q'')^2
        }
        * khb results for the check (column names "key:Reduced" etc.; the other order is tried as well)
        local kr = .
        local kf = .
        local kd = .
        if "`khbmat'" != "" {
            foreach t in Reduced Full Diff {
                local cix = colnumb(`khbmat', "`k':`t'")
                if missing(`cix') local cix = colnumb(`khbmat', "`t':`k'")
                local v = .
                if !missing(`cix') local v = `khbmat'[1, `cix']
                if "`t'" == "Reduced" local kr = `v'
                if "`t'" == "Full" local kf = `v'
                if "`t'" == "Diff" local kd = `v'
            }
        }
        local klab : variable label `k'
        post `bpost' ("`part'") ("`y'") ("`keyset'") ("`k'") (`"`klab'"') ("`na'") ("`nb'") ("`nc'") ("`nd'") (`sh_`k'') (`red') (`full') (`ind') (`c_a') (`c_b') (`c_c') (`c_d') (`apef') (`kr') (`kf') (`kd') (.) (.) (.) (.) (.) (.) (`nobs')
    }
    * Summary row: weighted averages over the non-reference groups; SD over all groups (reference group = 0)
    foreach q in red full ind c_a c_b c_c c_d {
        local m_`q' = .
    }
    foreach q of local qlist {
        local m_`q' = `s_`q'' / `shsum'
        local sd_`q' = sqrt(max(`q_`q'' - (`s_`q'')^2, 0))
    }
    foreach bl in a b c d {
        local sdno_`bl' = .
        if "`med`bl''" != "" local sdno_`bl' = `sd_no_`bl''
    }
    post `bpost' ("`part'") ("`y'") ("`keyset'") ("avg") ("Weighted average over the groups; SD over all groups in sd_*") ("`na'") ("`nb'") ("`nc'") ("`nd'") (`shsum') (`m_red') (`m_full') (`m_ind') (`m_c_a') (`m_c_b') (`m_c_c') (`m_c_d') (`apef') (.) (.) (.) (`sd_red') (`sd_full') (`sdno_a') (`sdno_b') (`sdno_c') (`sdno_d') (`nobs')
    di as text _n "`part' | `y' | key `keyset' (N = `nobs')"
    di as text "  Average over groups (logit): total " %7.3f `m_red' ", direct " %7.3f `m_full' ", indirect " %7.3f `m_ind' " = " %5.1f 100 * `m_ind' / `m_red' " % of the total"
    foreach bl in a b c d {
        if "`med`bl''" != "" di as text "    block `n`bl'': " %7.3f `m_c_`bl'' " = " %5.1f 100 * `m_c_`bl'' / `m_red' " % of the total"
    }
    di as text "  SD of the gradient (logit): reduced " %6.3f `sd_red' ", full " %6.3f `sd_full' " -> " %5.1f 100 * (1 - `sd_full' / `sd_red') " % of the dispersion runs through the mediators"
end


capture program drop med_run
program define med_run
    * khb with logit coefficients (summary, disentangle) and with average partial effects, then the block contributions (ab_contrib)
    syntax , Y(varname) KEYVARS(varlist) NAMes(string) PART(string) KEYSET(string) KPost(name) BPost(name) PPost(name) [CONCOMitant(varlist) MEDA(varlist) MEDB(varlist) MEDC(varlist) MEDD(varlist)]
    local meds "`meda' `medb' `medc' `medd'"
    local meds : list retokenize meds
    local copt ""
    if "`concomitant'" != "" local copt "concomitant(`concomitant')"
    local mopt ""
    foreach bl in a b c d {
        if "`med`bl''" != "" local mopt "`mopt' med`bl'(`med`bl'')"
    }
    tempname kb
    local haskb = 0
    di _n(2) as result "=================== `part' | `y' | key: `keyset' | logit coefficients ==================="
    capture noisily khb logit `y' `keyvars' || `meds' [pw=dwt], `copt' vce(cluster hh_cl) summary disentangle
    if _rc == 0 {
        matrix `kb' = e(b)
        local haskb = 1
        khb_pull, posthandle(`kpost') part("`part'") outcome("`y'") keyset("`keyset'") scale("logit")
    }
    di _n(2) as result "=================== `part' | `y' | key: `keyset' | average partial effects ==================="
    capture noisily khb logit `y' `keyvars' || `meds' [pw=dwt], `copt' vce(cluster hh_cl) ape summary
    if _rc == 0 {
        khb_pull, posthandle(`kpost') part("`part'") outcome("`y'") keyset("`keyset'") scale("ape")
    }
    local kopt ""
    if `haskb' == 1 local kopt "khbmat(`kb')"
    capture noisily ab_contrib, y(`y') keyvars(`keyvars') names("`names'") part("`part'") keyset("`keyset'") bpost(`bpost') ppost(`ppost') `copt' `mopt' `kopt'
end


*******************************************************************************************************************************************************************************************
*** PART A: Sample check (M3 on s_main vs s_med) and mediator profile
*******************************************************************************************************************************************************************************************

use "$OUT/ISCOxNACE_Analysis.dta", clear
svyset hh_cl [pw=dwt], vce(linearized)

local ctrl_m3 "ib2018.year c.dag##c.dag i.sex i.citizen i.region i.hh_type i.other_earn3"

tempname pa ps
tempfile res_a res_as
postfile `pa' str12 model str10 outcome str12 group double(level share p p_se pp pp_se rel rel_se) using `res_a', replace
postfile `ps' str12 model str10 outcome str12 group double(n mean sd sd_se cv cv_se) using `res_as', replace

foreach y in iwp_pre iwp_post {
    foreach s in s_main s_med {
        di _n(2) as result "=================== PART A: `y' - M3 on `s' ==================="
        capture noisily svy, subpop(`s'): logit `y' i.skill_level ib2.sector `ctrl_m3'
        if _rc != 0 {
            continue
        }
        local n = e(N_sub)
        capture noisily grp_profile, group(skill_level) sample(`s') ref(4) model("M3 `s'") outcome("`y'") posthandle(`pa')
        if _rc == 0 post `ps' ("M3 `s'") ("`y'") ("skill") (`n') (r(mean)) (r(sd)) (r(sd_se)) (r(cv)) (r(cv_se))
        capture noisily grp_profile, group(sector) sample(`s') ref(2) model("M3 `s'") outcome("`y'") posthandle(`pa')
        if _rc == 0 post `ps' ("M3 `s'") ("`y'") ("sector") (`n') (r(mean)) (r(sd)) (r(sd_se)) (r(cv)) (r(cv_se))
    }
}

postclose `pa'
postclose `ps'

* Mediator profile on the mediation sample: weighted means (wage in EUR, shares in %), pooled over the survey years (nominal wages)
keep if s_med == 1
gen byte one = 1
gen double m_hwage = hwage_t
gen double m_lnwage = lnwage
gen double m_hours_lt30 = 100 * inlist(hours_cat, 1, 2) if hours_cat != 9
gen double m_parttime = 100 * (ftpt == 2) if !missing(ftpt)
gen double m_fullyear = 100 * (cont_cat == 1) if !missing(cont_cat)
gen double m_temporary = 100 * (contract == 2) if contract != 9
gen double m_lowpay_h = 100 * lowpay_h
gen double m_lowpay_m = 100 * lowpay_m
gen double m_iwp_pre = 100 * iwp_pre
gen double m_iwp_post = 100 * iwp_post
tempfile medbase mp_all mp_skill_level mp_sector res_med
save `medbase'

collapse (mean) m_* (rawsum) n = one pop = dwt [aw=dwt]
gen str12 group = "total"
gen level = 0
gen str48 label = "All employees (mediation sample)"
save `mp_all'

foreach g in skill_level sector {
    use `medbase', clear
    collapse (mean) m_* (rawsum) n = one pop = dwt [aw=dwt], by(`g')
    capture decode `g', gen(label)
    if _rc != 0 gen str48 label = ""
    rename `g' level
    gen str12 group = "`g'"
    save `mp_`g''
}

use `mp_all', clear
append using `mp_skill_level'
append using `mp_sector'
order group level label n pop
format m_* %9.2f
format pop %14.0fc
di _n as result "=== Mediators by group (mediation sample; wage in EUR, other columns in %) ==="
list group level m_hwage m_hours_lt30 m_parttime m_fullyear m_temporary m_lowpay_h m_lowpay_m m_iwp_pre m_iwp_post, noobs abbreviate(12) sepby(group)
save `res_med'


*******************************************************************************************************************************************************************************************
*** Results files of the KHB parts (B-E)
*******************************************************************************************************************************************************************************************

tempname pk pb pp
tempfile res_khb res_blocks res_paths
postfile `pk' str20 part str10 outcome str8 keyset str6 scale str32 eq str32 term str60 label double(b se n) using `res_khb', replace
postfile `pb' str20 part str10 outcome str8 keyset str12 key str60 keylab str10 na str10 nb str10 nc str10 nd double(share red full ind c_a c_b c_c c_d apef khb_red khb_full khb_diff sd_red sd_full sd_noa sd_nob sd_noc sd_nod n) using `res_blocks', replace
postfile `pp' str20 part str10 outcome str8 keyset str12 key str12 mediator double(a b ab) using `res_paths', replace


*******************************************************************************************************************************************************************************************
*** PART B: Composition - skill gradient net of sector composition and vice versa (analysis sample, controls of M3 as concomitants)
*******************************************************************************************************************************************************************************************

use "$OUT/ISCOxNACE_Analysis.dta", clear
keep if s_main == 1
mk_dummies

foreach y in iwp_pre iwp_post {
    capture noisily med_run, y(`y') keyvars(`sklist') concomitant(`yrlist' `demolist' `hhlist') meda(`selist') names("sector") part("B composition") keyset("skill") kpost(`pk') bpost(`pb') ppost(`pp')
    capture noisily med_run, y(`y') keyvars(`selist') concomitant(`yrlist' `demolist' `hhlist') meda(`sklist') names("skill") part("B composition") keyset("sector") kpost(`pk') bpost(`pb') ppost(`pp')
}


*******************************************************************************************************************************************************************************************
*** PART C: Mediation through wage, working time, months and contract (mediation sample)
*******************************************************************************************************************************************************************************************

use "$OUT/ISCOxNACE_Analysis.dta", clear
keep if s_med == 1
mk_dummies

foreach y in iwp_pre iwp_post {
    capture noisily med_run, y(`y') keyvars(`selist') concomitant(`yrlist' `demolist' `hhlist' `sklist') meda(`wagelist') medb(`wtlist') medc(`contlist') medd(`ctrlist') names("wage time months contract") part("C mediation") keyset("sector") kpost(`pk') bpost(`pb') ppost(`pp')
    capture noisily med_run, y(`y') keyvars(`sklist') concomitant(`yrlist' `demolist' `hhlist' `selist') meda(`wagelist') medb(`wtlist') medc(`contlist') medd(`ctrlist') names("wage time months contract") part("C mediation") keyset("skill") kpost(`pk') bpost(`pb') ppost(`pp')
}


*******************************************************************************************************************************************************************************************
*** PART D: Working time as a concomitant (confounder) instead of a mediator
*******************************************************************************************************************************************************************************************

foreach y in iwp_pre iwp_post {
    capture noisily med_run, y(`y') keyvars(`selist') concomitant(`yrlist' `demolist' `hhlist' `sklist' `wtlist') meda(`wagelist') medc(`contlist') medd(`ctrlist') names("wage time_ctrl months contract") part("D time as control") keyset("sector") kpost(`pk') bpost(`pb') ppost(`pp')
    capture noisily med_run, y(`y') keyvars(`sklist') concomitant(`yrlist' `demolist' `hhlist' `selist' `wtlist') meda(`wagelist') medc(`contlist') medd(`ctrlist') names("wage time_ctrl months contract") part("D time as control") keyset("skill") kpost(`pk') bpost(`pb') ppost(`pp')
}


*******************************************************************************************************************************************************************************************
*** PART E: Job stayers (no job change since last year, PL160)
*******************************************************************************************************************************************************************************************

quietly count if !missing(job_change)
local n_jc = r(N)
quietly count if job_change == 0
local n_stay = r(N)
di _n as text "PL160 observed for " `n_jc' " of " _N " persons in the mediation sample; job stayers: " `n_stay'
tab year job_change, missing

if `n_stay' < 1000 {
    di as text "Part E skipped: too few job stayers with PL160"
}
else {
    keep if job_change == 0
    mk_dummies
    foreach y in iwp_pre iwp_post {
        capture noisily med_run, y(`y') keyvars(`selist') concomitant(`yrlist' `demolist' `hhlist' `sklist') meda(`wagelist') medb(`wtlist') medc(`contlist') medd(`ctrlist') names("wage time months contract") part("E job stayers") keyset("sector") kpost(`pk') bpost(`pb') ppost(`pp')
        capture noisily med_run, y(`y') keyvars(`sklist') concomitant(`yrlist' `demolist' `hhlist' `selist') meda(`wagelist') medb(`wtlist') medc(`contlist') medd(`ctrlist') names("wage time months contract") part("E job stayers") keyset("skill") kpost(`pk') bpost(`pb') ppost(`pp')
    }
}

postclose `pk'
postclose `pb'
postclose `pp'


*******************************************************************************************************************************************************************************************
*** Export
*******************************************************************************************************************************************************************************************

use `res_a', clear
format share p p_se pp pp_se rel rel_se %9.3f
capture noisily export excel using "$OUT/Results_3.2_Mediation.xlsx", sheet("3.2_A_profiles") sheetreplace firstrow(variables)

use `res_as', clear
format mean sd sd_se cv cv_se %9.3f
di _n as result "=== Part A: dispersion of the group rates, analysis sample vs mediation sample ==="
list, noobs abbreviate(10) sepby(outcome)
capture noisily export excel using "$OUT/Results_3.2_Mediation.xlsx", sheet("3.2_A_summary") sheetreplace firstrow(variables)

use `res_med', clear
capture noisily export excel using "$OUT/Results_3.2_Mediation.xlsx", sheet("3.2_A_mediators") sheetreplace firstrow(variables)

use `res_khb', clear
format b se %9.4f
capture noisily export excel using "$OUT/Results_3.2_Mediation.xlsx", sheet("3.2_khb") sheetreplace firstrow(variables)

use `res_blocks', clear
gen double pct_direct = 100 * full / red
foreach x in ind c_a c_b c_c c_d {
    gen double pct_`x' = 100 * `x' / red
}
foreach x in red full ind c_a c_b c_c c_d {
    gen double pp_`x' = 100 * apef * `x'
}
gen double sd_share = 100 * (1 - sd_full / sd_red)
foreach bl in a b c d {
    gen double sd_share_`bl' = 100 * (1 - sd_no`bl' / sd_red)
}
gen double chk_diff = khb_diff - ind
gen double chk_full = khb_full - full
quietly sum chk_diff
if r(N) > 0 di as text "Block sum vs khb difference: max absolute deviation " %10.2e max(abs(r(min)), abs(r(max)))
quietly sum chk_full
if r(N) > 0 di as text "Full logit vs khb full model: max absolute deviation " %10.2e max(abs(r(min)), abs(r(max)))
format share red full ind c_* apef khb_* sd_* %9.4f
format pct_* pp_* sd_share* %9.2f
di _n as result "=== Summary rows (key = avg): shares of the average total effect (%) and of the dispersion of the gradient (sd_share, %) ==="
list part outcome keyset nb pct_ind pct_c_a pct_c_b pct_c_c pct_c_d sd_share if key == "avg", noobs abbreviate(10) sepby(part)
capture noisily export excel using "$OUT/Results_3.2_Mediation.xlsx", sheet("3.2_blocks") sheetreplace firstrow(variables)

use `res_paths', clear
format a b ab %9.4f
capture noisily export excel using "$OUT/Results_3.2_Mediation.xlsx", sheet("3.2_paths") sheetreplace firstrow(variables)

di as result "=== FERTIG ==="
log close

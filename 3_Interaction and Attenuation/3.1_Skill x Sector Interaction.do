*******************************************************************************************************************************************************************************************
*** Title: Skill x sector interaction - does the skill gradient differ between sectors?
*** Aim: Exploratory question of the paper: is low skill a poverty risk everywhere, or only in some sectors (and is sector a risk only for the low-skilled)?
***   PART A: Logit with skill_level x sector_g (6 sector groups; the 4 x 13 table has too many sparse cells), pre and post, M3 (year FE) and M6
***           (full controls). The joint Wald test of the interaction terms is on the log-odds scale and is reported only; it does not show
***           whether the gaps in probabilities differ (Ai and Norton 2003; Mize 2019)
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
if "$CODE" == "" global CODE "/Users/anna/Documents/GitHub/IWP-ISCOxNACE"

* MAIHDA off by default: melogit with pweights did not converge in the first run ("initial values not feasible")
local do_maihda 0
local min_cell 50

log using "$OUT/3.1_Interaction_log.txt", text replace

capture confirm file "$CODE/0_Programs.do"
if _rc {
    di as error "0_Programs.do not found in $CODE - set global CODE (top of 0_Master.do or of this script) to the folder of your copy of the repository"
    exit 601
}
do "$CODE/0_Programs.do"

use "$OUT/ISCOxNACE_Analysis.dta", clear
svyset hh_cl [pw=dwt], vce(linearized)

local ctrl_full "i.contract i.hours_cat i.ftpt c.dag##c.dag i.sex i.citizen i.region i.hh_type"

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
    foreach spec in M3 M6 {
        local ctrl "ib2018.year"
        if "`spec'" == "M6" local ctrl "ib2018.year `ctrl_full'"

        di _n(2) as result "=================== `y' - `spec': skill_level x sector_g ==================="
        svy, subpop(s_main): logit `y' i.skill_level##i.sector_g `ctrl'
        estimates store int_`y'_`spec'

        * PART A: joint Wald test of the interaction terms (log-odds scale)
        quietly testparm i.skill_level#i.sector_g
        post `pjt' ("`y'") ("`spec'") ("interaction (log-odds)") (r(F)) (r(df)) (r(df_r)) (r(p))
        di as text "Joint test of interaction terms (log-odds scale): F = " %7.2f r(F) ", p = " %6.4f r(p)

        * PART B: cell margins
        quietly margins skill_level#sector_g, subpop(s_main) vce(unconditional) post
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
                quietly nlcom (rr: _b[`el'] / _b[`hi'])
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

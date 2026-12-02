*******************************************************************************************************************************************************************************************
*** IWP-ISCOxNACE copy: identical to SMD-Paper @ 6eefd4d except that the intermediate .dta files are read from and written to $OUT (see guard below)
*** Title: Merge EU-SILC cross-sectional UDB files for Austria (MA-II logic on EU-SILC)
*** Replaces: "Merge EUROMOD output files"
*** Aim: Merge R, D, H, P files per year and append all available years into one dataset
*** Note: All variables imported as strings (as in MA-II) to avoid type conflicts when appending; destring happens in script 1.2
*** Note: year = UDB survey year (income reference year = year - 1)
*** Note: Years 2018-2024; if any year is incomplete the script stops WITHOUT saving (analysis period must be 2018-2024)
*** Validation (added Dec 2026):
***   - person and household IDs unique per file (isid)
***   - every P person is in R; household ID in P (PX030) identical to R (RX030) for matched persons
***   - H-only and D-only households (e.g. non-responding households in D) are dropped, not appended as extra rows
***   - persons with a cross-sectional weight (RB050) but without H or D record are counted and reported per year (expected: 0)
*******************************************************************************************************************************************************************************************
clear all
set more off

* IWP-ISCOxNACE: intermediate files are read from and written to $OUT (folder of this paper), never to the SMD data folder
if "$OUT" == "" global OUT "/Users/anna/Library/Mobile Documents/com~apple~CloudDocs/1. Oxford/EU-SILC/ISCOxNACE"
if "$OUT" == "/Users/anna/Library/Mobile Documents/com~apple~CloudDocs/1. Oxford/EU-SILC" | "$OUT" == "/Users/anna/Library/Mobile Documents/com~apple~CloudDocs/1. Oxford/EU-SILC/" {
    di as error "OUT points to the SMD data folder - stopped so that the SMD files are not overwritten"
    exit 198
}
capture mkdir "$OUT"


local years "2018 2019 2020 2021 2022 2023 2024"
local first_year = 1
local done ""
local skipped ""
local merge_report ""

foreach yr of local years {

    * Short year (19, 20, ...)
    local ys = substr("`yr'", 3, 2)

    * Skip year if any of the four UDB files is missing
    local complete = 1
    foreach f in H D R P {
        capture confirm file "/Users/anna/Library/Mobile Documents/com~apple~CloudDocs/1. Oxford/EU-SILC/AT_CROSS/`yr'/UDB_cAT`ys'`f'.csv"
        if _rc != 0 {
            local complete = 0
            di as error "   not found: /Users/anna/Library/Mobile Documents/com~apple~CloudDocs/1. Oxford/EU-SILC/AT_CROSS/`yr'/UDB_cAT`ys'`f'.csv"
        }
    }
    if `complete' == 0 {
        di as error "Year `yr': UDB csv files not complete in /Users/anna/Library/Mobile Documents/com~apple~CloudDocs/1. Oxford/EU-SILC/AT_CROSS/`yr' - skipped"
        local skipped "`skipped' `yr'"
        continue
    }

    di _n "=== Processing year `yr' ===" _n

    * H file (household data)
    import delimited "/Users/anna/Library/Mobile Documents/com~apple~CloudDocs/1. Oxford/EU-SILC/AT_CROSS/`yr'/UDB_cAT`ys'H.csv", delimiter(",") clear case(preserve) stringcols(_all)
    rename HB030 idhh
    replace idhh = strtrim(idhh)
    isid idhh
    tempfile household
    save `household'

    * D file (household register)
    import delimited "/Users/anna/Library/Mobile Documents/com~apple~CloudDocs/1. Oxford/EU-SILC/AT_CROSS/`yr'/UDB_cAT`ys'D.csv", delimiter(",") clear case(preserve) stringcols(_all)
    rename DB030 idhh
    replace idhh = strtrim(idhh)
    isid idhh
    tempfile hh_register
    save `hh_register'

    * R file (personal register, includes children)
    * RX030 kept as idhh_r so that it can be checked against PX030 after the merge
    import delimited "/Users/anna/Library/Mobile Documents/com~apple~CloudDocs/1. Oxford/EU-SILC/AT_CROSS/`yr'/UDB_cAT`ys'R.csv", delimiter(",") clear case(preserve) stringcols(_all)
    rename RB030 idperson
    rename RX030 idhh_r
    replace idperson = strtrim(idperson)
    replace idhh_r = strtrim(idhh_r)
    isid idperson
    tempfile p_register
    save `p_register'

    * P file (personal data, persons 16+)
    import delimited "/Users/anna/Library/Mobile Documents/com~apple~CloudDocs/1. Oxford/EU-SILC/AT_CROSS/`yr'/UDB_cAT`ys'P.csv", delimiter(",") clear case(preserve) stringcols(_all)
    rename PB030 idperson
    rename PX030 idhh
    replace idperson = strtrim(idperson)
    replace idhh = strtrim(idhh)
    isid idperson

    * Merge personal files (keeps R-only persons such as children)
    * Every P person must be in the R register (_merge == 1 would be P-only)
    merge 1:1 idperson using `p_register'
    tab _merge
    assert _merge != 1

    * Household ID must be identical in P (PX030) and R (RX030) for matched persons
    count if _merge == 3 & idhh != idhh_r
    local n_idconflict = r(N)
    if `n_idconflict' > 0 {
        di as error "Year `yr': `n_idconflict' persons with PX030 different from RX030"
        list idperson idhh idhh_r if _merge == 3 & idhh != idhh_r, noobs
    }
    assert `n_idconflict' == 0

    * R-only persons (children, persons without P record): household ID from the R register
    replace idhh = idhh_r if _merge == 2
    assert idhh != ""
    drop idhh_r _merge

    * Merge household data (H)
    merge m:1 idhh using `household'
    tab _merge
    * H-only households (no person in R) are not part of the person data -> drop instead of appending empty rows
    count if _merge == 2
    local n_honly = r(N)
    drop if _merge == 2
    * Persons with a cross-sectional weight but without H record (expected: 0)
    count if _merge == 1 & strtrim(RB050) != ""
    local n_noh = r(N)
    if `n_noh' > 0 di as error "Year `yr': `n_noh' persons with RB050 but without H record - check before analysis"
    drop _merge

    * Merge household register (D)
    merge m:1 idhh using `hh_register'
    tab _merge
    * D-only households (e.g. non-responding households in the register) -> drop
    count if _merge == 2
    local n_donly = r(N)
    drop if _merge == 2
    * Persons with a cross-sectional weight but without D record (expected: 0)
    count if _merge == 1 & strtrim(RB050) != ""
    local n_nod = r(N)
    if `n_nod' > 0 di as error "Year `yr': `n_nod' persons with RB050 but without D record - check before analysis"
    drop _merge

    local merge_report "`merge_report' `yr'|H-only_dropped=`n_honly'|D-only_dropped=`n_donly'|weighted_no_H=`n_noh'|weighted_no_D=`n_nod'"

    gen year = `yr'

    di "Year `yr' merged: " _N " observations"

    if `first_year' == 1 {
        tempfile alldata
        save `alldata'
        local first_year = 0
    }
    else {
        append using `alldata'
        save `alldata', replace
    }
    local done "`done' `yr'"
}

if `first_year' == 1 {
    di as error "No year could be processed - check path /Users/anna/Library/Mobile Documents/com~apple~CloudDocs/1. Oxford/EU-SILC/AT_CROSS"
    exit 601
}

* Stop if a year of the analysis period is missing (otherwise the paper would report the wrong period)
if "`skipped'" != "" {
    di as error "Years not processed:`skipped' - analysis period would not be 2018-2024. Stopping without saving."
    exit 601
}

use `alldata', clear

save "$OUT/SILC_CrossSec_All_Years.dta", replace

di _n "Complete! Total observations: " _N
di "Years merged: `done'"
di "Years skipped: `skipped'"
tab year

* Merge report per year (weighted_no_H / weighted_no_D should be 0)
di _n "=== Merge report ==="
foreach r of local merge_report {
    di "`r'"
}

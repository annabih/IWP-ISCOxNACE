*******************************************************************************************************************************************************************************************
*** Title: Master file - Skill or sector? In-work poverty in Austria before and after social transfers (ISCO x NACE paper)
*** Aim: Runs the complete pipeline in the order of the paper - only with a local copy of the repository (set CODE below)
***      Without a local copy: paste the scripts into the Stata do-file editor and run them in this order:
***      1.1, 1.2, 1.3, 1.4, 2.1, 2.2, 2.3, 2.4, 2.5, 3.1, 3.2, 3.3, 4.1 (every script runs on its own; paths are set at its top)
*** Data: EU-SILC cross-sectional UDB Austria, survey years 2018-2024 (income reference years 2017-2023)
*** Note: Scripts 1.1-1.3 are copies of the SMD paper (github.com/annabih/SMD-Paper, commit 6eefd4d). The only change: they read and write
***       their intermediate .dta files in $OUT (folder of this paper) instead of the SMD data folder, so this pipeline never overwrites
***       the SMD files. The raw UDB csv files are only read. Change the code in the SMD repo first and copy it over, keeping the $OUT paths.
*** Note: No line continuation (three slashes) anywhere; every command is on one line.
*** Requires: Stata 17 or newer; packages estout, khb, somersd, domin (see block below, install once)
*******************************************************************************************************************************************************************************************

clear all
set more off

* Paths: CODE = local clone of this repository, SILC = shared EU-SILC folder (raw data, SMD files: read only), OUT = results folder of this paper (outside the EU-SILC folder)
global CODE "/Users/anna/Documents/GitHub/IWP-ISCOxNACE"
global SILC "/Users/anna/Library/Mobile Documents/com~apple~CloudDocs/1. Oxford/EU-SILC"
global OUT "/Users/anna/Desktop/USB/ISCO#NACE"
if "$OUT" == "$SILC" | "$OUT" == "$SILC/" {
    di as error "OUT must not be the SMD data folder"
    exit 198
}
capture mkdir "$OUT"

* Data preparation: 1 = run the copies of 1.1-1.3 (all outputs in $OUT)
*                   0 = skip them and copy the prepared file of the SMD paper into $OUT (the SMD file is only read)
local run_prep 1

* Packages (run once)
* ssc install estout, replace
* ssc install khb, replace
* ssc install somersd, replace
* ssc install domin, replace

*** 1 Data preparation
if `run_prep' == 1 {
    do "$CODE/1_Data Preparation/1.1_Merge EU-SILC Files.do"
    do "$CODE/1_Data Preparation/1.2_Prepare EU-SILC Files.do"
    do "$CODE/1_Data Preparation/1.3_Incomes, Poverty Thresholds and Groups.do"
}
else {
    copy "$SILC/SILC_All_Years_Adjusted.dta" "$OUT/SILC_All_Years_Adjusted.dta", replace
}
do "$CODE/1_Data Preparation/1.4_ISCOxNACE Variables and Sample.do"

*** 2 Main analysis
do "$CODE/2_Main Analysis/2.1_Descriptives and Composition.do"
do "$CODE/2_Main Analysis/2.2_Main Models Pre Post.do"
do "$CODE/2_Main Analysis/2.3_Predictive Strength AUC and Dominance.do"
do "$CODE/2_Main Analysis/2.4_Stacked Pre Post Tests.do"
do "$CODE/2_Main Analysis/2.5_Three Stages Market Household State.do"

*** 3 Interaction, mechanisms (mediation) and transfer types
do "$CODE/3_Interaction and Attenuation/3.1_Skill x Sector Interaction.do"
do "$CODE/3_Interaction and Attenuation/3.2_KHB Mediation.do"
do "$CODE/3_Interaction and Attenuation/3.3_Transfer Decomposition Shapley.do"

*** 4 Robustness
do "$CODE/4_Robustness/4.1_Robustness.do"

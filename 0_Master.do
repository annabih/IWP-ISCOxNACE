*******************************************************************************************************************************************************************************************
*** Title: Master file - Skill or sector? In-work poverty in Austria before and after social transfers (ISCO x NACE paper)
*** Aim: Runs the complete pipeline in the order of the paper
*** Data: EU-SILC cross-sectional UDB Austria, survey years 2018-2024 (income reference years 2017-2023)
*** Note: Scripts 1.1-1.3 are identical copies of the SMD paper (github.com/annabih/SMD-Paper, commit 6eefd4d);
***       only the file extension .do was added. Change them there first and copy them over, so that both papers use the same data.
*** Note: No line continuation (three slashes) anywhere; every command is on one line.
*** Requires: Stata 17 or newer; packages estout, khb, somersd, domin (see block below, install once)
*******************************************************************************************************************************************************************************************

clear all
set more off

* Paths: CODE = local clone of this repository, SILC = data folder (identical to the hard-coded paths in 1.1-1.3)
global CODE "/Users/anna/Documents/GitHub/IWP-ISCOxNACE"
global SILC "/Users/anna/Library/Mobile Documents/com~apple~CloudDocs/1. Oxford/EU-SILC"
global OUT "$SILC/ISCOxNACE"
capture mkdir "$OUT"

* Packages (run once)
* ssc install estout, replace
* ssc install khb, replace
* ssc install somersd, replace
* ssc install domin, replace

*** 1 Data preparation (1.1-1.3 identical to the SMD paper)
do "$CODE/1_Data Preparation/1.1_Merge EU-SILC Files.do"
do "$CODE/1_Data Preparation/1.2_Prepare EU-SILC Files.do"
do "$CODE/1_Data Preparation/1.3_Incomes, Poverty Thresholds and Groups.do"
do "$CODE/1_Data Preparation/1.4_ISCOxNACE Variables and Sample.do"

*** 2 Main analysis
do "$CODE/2_Main Analysis/2.1_Descriptives and Composition.do"
do "$CODE/2_Main Analysis/2.2_Main Models Pre Post.do"
do "$CODE/2_Main Analysis/2.3_Predictive Strength AUC and Dominance.do"
do "$CODE/2_Main Analysis/2.4_Stacked Pre Post Tests.do"

*** 3 Interaction and attenuation
do "$CODE/3_Interaction and Attenuation/3.1_Skill x Sector Interaction.do"
do "$CODE/3_Interaction and Attenuation/3.2_KHB Attenuation.do"

*** 4 Robustness
do "$CODE/4_Robustness/4.1_Robustness.do"

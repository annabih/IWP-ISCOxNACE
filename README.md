# IWP-ISCOxNACE

Stata code for the paper on in-work poverty in Austria (with Wilfried Kisling, WU Wien). The question is whether skill level (ISCO-08) or sector (NACE) is the stronger predictor of in-work poverty, and how social transfers change the relation between the two.

**Status: the code has not been run yet.** It was written without access to the data. The first run has to be checked against the logs, especially the raw-code tables in `1.4` (ISCO coding per year, PL140/PL141, citizenship).

## Data

- EU-SILC cross-sectional UDB Austria, survey years 2018–2024. Income reference year = survey year − 1.
- Population: employees with at least 7 months of employment (PL073 + PL074) in the income reference year, age 18–64.
- Weight: RB050 (`dwt`).
- Survey design: `svyset hh_cl [pw=dwt], vce(linearized)`, with `hh_cl = group(year idhh)`. The Austrian UDB has no strata or PSU variables; the household is the cluster. Subpopulations always use `svy, subpop()`, never `if`.

## Pipeline

Paste the scripts into Stata in the order of the table below and run each one. Paths (`$SILC`, `$OUT`) are set at the top of every script.

**The pipeline never writes to the SMD data folder.** All files of this paper go to `$OUT` (`/Users/anna/Desktop/USB/ISCO#NACE`, outside the EU-SILC folder). The raw UDB csv files and, with `run_prep 0`, the prepared SMD file are only read. The master and the prep scripts stop with an error if `$OUT` points to the SMD folder.

| Script | Content |
|---|---|
| `1.1`–`1.3` | Merge, preparation, incomes, poverty thresholds. **Same code as [SMD-Paper](https://github.com/annabih/SMD-Paper) @ `6eefd4d`.** The only change: the intermediate files (`SILC_CrossSec_All_Years.dta`, `SILC_All_Years_Prepared.dta`, `SILC_All_Years_Adjusted.dta`) are read from and written to `$OUT`. Make code changes in the SMD repo first and copy them over, keeping the `$OUT` paths. With `local run_prep 0` in the master, these scripts are skipped and the SMD file `SILC_All_Years_Adjusted.dta` is copied into `$OUT` instead. |
| `1.4` | ISCO-08 from PL051/PL051A, skill level (ILO), contract (PL140/PL141), hours (PL060), full-/part-time months, citizenship (PB220A/RB290), sector groups, 50 % and 70 % thresholds, household cluster, analysis sample `s_main` |
| `2.1` | Descriptives: IWP by year, skill level and sector (pre, post, pp and %), skill × sector composition, sample characteristics |
| `2.2` | Logit models M1–M6 for both outcomes on the same sample; predictive margins by group, contrasts in pp and %, population-weighted SD and CV of the group rates; OR tables (LaTeX) for the appendix |
| `2.3` | Predictive strength: AUC (Harrell's c, `somersd`) with differences and SEs; dominance analysis of McFadden's R² (`domin`); optional cluster bootstrap |
| `2.4` | Stacked pre/post model: test of whether transfers reduce the skill dispersion more than the sector dispersion (logit and LPM); transfer effect per group |
| `3.1` | Skill × sector interaction: cell margins, second differences of the skill gap across sector groups, optional MAIHDA |
| `3.2` | KHB decomposition: how much of the skill gradient is sector composition and vice versa; mediation through job characteristics and household type |
| `4.1` | Robustness: managers, coarser categories, education instead of skill, 50 %/70 % thresholds, non-overlapping waves, without COVID years, full-time only, citizens only, men/women, LPM, by year |

Every script runs on its own, so it can be pasted from GitHub straight into the Stata do-file editor. Run them in the order of the table. The helper programs (`grp_profile`, `mg_name`, `make_stack`, `stack_change`) are included in each script that uses them (2.2, 2.4, 3.1, 4.1). `0_Master.do` runs everything at once, but only with a local copy of the repository.

## Definitions

- **Outcomes.** `iwp_pre`: equivalised household income before social transfers (HY022/HX050; pensions count as income). `iwp_post`: disposable income (HY020/HX050). Both use the same threshold, 60 % of the weighted median equivalised disposable income of the whole population, by year (Eurostat definition).
- **Skill level** (ILO mapping of ISCO-08 major groups): 1 = elementary (9), 2 = medium (4–8), 3 = skilled (3), 4 = high (2, and managers). Managers (major group 1) are assigned to skill levels 3 and 4 in ISCO-08. The main coding puts them in level 4; robustness checks use level 3 (`skill_level_m3`) or drop them. Armed forces are excluded.
- **Sector:** 13 NACE groups from script 1.2 (reference 2 = Industry B–E). `sector_g` has 6 groups, with agriculture merged into industry and construction.
- **Controls:** contract, weekly hours, full-/part-time months, age and age², sex, citizenship, region (NUTS 1; the UDB has no Bundesland), household type, year fixed effects. Missing values form their own category, so N is the same in all models.

## Why margins and dispersion instead of F statistics

Wald F statistics depend on the number of categories (skill 3 df, sector 12 df), on the sample size and on the prevalence of the outcome, which is much lower after transfers. They are therefore not comparable between skill and sector, or between pre and post.

Logit coefficients are not comparable across models or outcomes either (Mood 2010). The scripts therefore compare:

- predicted probabilities and their differences (Long and Mustillo 2021);
- the population-weighted dispersion of the group rates;
- discriminatory accuracy (AUC);
- dominance statistics.

The pre/post comparison is a formal test in a stacked model.

## Packages

Stata 17 or newer, plus `estout`, `khb`, `somersd` and `domin` (`ssc install`). There are no line continuations anywhere; every command is on one line.

## Outputs

Everything goes to `$OUT` (`/Users/anna/Desktop/USB/ISCO#NACE`):

- the paper's own copies of the intermediate files from 1.1–1.3;
- analysis file `ISCOxNACE_Analysis.dta`;
- one log per script;
- one Excel file per script (`Results_2.1_Descriptives.xlsx` etc.), one sheet per table block;
- LaTeX OR tables;
- KHB CSV files.

## Known limitations

- **Repeated households.** The cross-sectional UDB cannot link households across waves (4-year rotation). Pooled standard errors are therefore slightly too small. Robustness checks R8–R10 use only non-overlapping waves.
- **Timing.** Occupation and sector refer to the job at the interview; income refers to the previous year.
- **KHB standard errors.** `khb` does not support the `svy` prefix. It uses `[pw=dwt]` with `vce(cluster hh_cl)` instead; the point estimates are identical.

# IWP-ISCOxNACE

Stata code for the paper on in-work poverty in Austria (with Wilfried Kisling, WU Wien). The question is whether skill level (ISCO-08) or sector (NACE) is the stronger predictor of in-work poverty, and how social transfers change the relation between the two.

**Status: the code has not been fully run yet.** It was written without access to the data. The first run has to be checked against the logs, especially the raw-code tables and diagnostics in `1.4` (ISCO coding per year, PL140/PL141, citizenship, hourly wage, transfer types) and the checks printed by `3.2` and `3.3`.

## Data

- EU-SILC cross-sectional UDB Austria, survey years 2018–2024. Income reference year = survey year − 1.
- Population: employees with at least 7 months of employment (PL073 + PL074) in the income reference year, age 18–64.
- Weight: RB050 (`dwt`).
- Survey design: `svyset hh_cl [pw=dwt], vce(linearized)`, with `hh_cl = group(year idhh)`. The Austrian UDB has no strata or PSU variables; the household is the cluster. Subpopulations always use `svy, subpop()`, never `if`.
- Samples: `s_main` (analysis sample, all models) and `s_med` (`s_main` with a valid hourly wage; mediation model and three stages).

## Pipeline

Paste the scripts into Stata in the order of the table below and run each one. Paths (`$SILC`, `$OUT`) are set at the top of every script.

**The pipeline never writes to the SMD data folder.** All files of this paper go to `$OUT` (`/Users/anna/Desktop/USB/ISCO#NACE`, outside the EU-SILC folder). The raw UDB csv files and, with `run_prep 0`, the prepared SMD file are only read. The master and the prep scripts stop with an error if `$OUT` points to the SMD folder.

| Script | Content |
|---|---|
| `1.1`–`1.3` | Merge, preparation, incomes, poverty thresholds. **Same code as [SMD-Paper](https://github.com/annabih/SMD-Paper) @ `6eefd4d`.** The only change: the intermediate files (`SILC_CrossSec_All_Years.dta`, `SILC_All_Years_Prepared.dta`, `SILC_All_Years_Adjusted.dta`) are read from and written to `$OUT`. Make code changes in the SMD repo first and copy them over, keeping the `$OUT` paths. With `local run_prep 0` in the master, these scripts are skipped and the SMD file `SILC_All_Years_Adjusted.dta` is copied into `$OUT` instead. |
| `1.4` | ISCO-08 from PL051/PL051A, skill level (ILO), contract (PL140/PL141), hours (PL060), full-/part-time months, citizenship (PB220A/RB290), sector groups, 50 % and 70 % thresholds, household cluster, other earners in the household, gross hourly wage, low pay (hourly and monthly), months as employee, job change (PL160), net transfer types; samples `s_main` and `s_med` |
| `2.1` | Descriptives: IWP by year, skill level and sector (pre, post, pp and %), skill × sector composition, sample characteristics |
| `2.2` | Model ladder for both outcomes on the same sample: M1a skill, M1b sector, M1 both, M2 + demographics, **M3 + household (main model)**, M4 + job characteristics (lower bound); predictive margins by group, contrasts in pp and %, population-weighted SD and CV of the group rates; OR tables (LaTeX) for the appendix |
| `2.3` | Predictive strength: AUC (Harrell's c, `somersd`) of skill-only, sector-only, M1 and M3, net contributions within M3, with differences and SEs; dominance analysis of McFadden's R² (`domin`): gross, net of demographics and household, four sets; optional cluster bootstrap |
| `2.4` | Stacked pre/post model for M1–M4 (logit and LPM): do transfers reduce the skill dispersion more than the sector dispersion? Transfer effect per group (M1, M3) |
| `2.5` | Three stages on `s_med`: low hourly wage → low monthly earnings → IWP before transfers → IWP after transfers; profiles, AUC, dominance and stacked tests between consecutive stages |
| `3.1` | Skill × sector interaction (M1, M3): cell margins, second differences of the skill gap across sector groups, optional MAIHDA |
| `3.2` | KHB decomposition: composition (skill gradient net of sector and vice versa, `s_main`) and **mediation** of the sector and skill gradients of M3 through four blocks (hourly wage, working time, months as employee, contract) on `s_med`; variants with working time as a control and for job stayers; block contributions, shares, pp |
| `3.3` | Shapley decomposition of the pre/post change by six transfer types (family, unemployment, social assistance, housing, sickness/disability, other): overall, by group, and for the dispersion across groups; transfer amounts by group |
| `4.1` | Robustness of the stacked test with the M3 controls: M1, managers, coarser categories, education instead of skill, 50 %/70 % thresholds, non-overlapping waves, without COVID years, full-time only, citizens only, men/women, LPM (M3, M4), without other earners, mediation sample, by year |

Every script runs on its own, so it can be pasted from GitHub straight into the Stata do-file editor. Run them in the order of the table. The helper programs (`grp_profile`, `mg_name`, `make_stack`, `stack_change`) are included, identical, in each script that uses them (2.2, 2.4, 2.5, 3.1, 3.2, 4.1); change one copy, change all. `0_Master.do` runs everything at once, but only with a local copy of the repository.

## Definitions

- **Outcomes.** `iwp_pre`: equivalised household income before social transfers (HY022/HX050; pensions count as income). `iwp_post`: disposable income (HY020/HX050). Both use the same threshold, 60 % of the weighted median equivalised disposable income of the whole population, by year (Eurostat definition).
- **Skill level** (ILO mapping of ISCO-08 major groups): 1 = elementary (9), 2 = medium (4–8), 3 = skilled (3), 4 = high (2, and managers). Managers (major group 1) are assigned to skill levels 3 and 4 in ISCO-08. The main coding puts them in level 4; robustness checks use level 3 (`skill_level_m3`) or drop them. Armed forces are excluded.
- **Sector:** 13 NACE groups from script 1.2 (reference 2 = Industry B–E). `sector_g` has 6 groups, with agriculture merged into industry and construction.
- **Model ladder (by the role of the variables).** Controls that precede skill level and sector: year fixed effects; age and age², sex, citizenship, region (NUTS 1; the UDB has no Bundesland) in M2; household type and number of other earners (0/1/2+) in M3. Job characteristics (contract, weekly hours, full-/part-time months) are partly a consequence of sector and skill; they enter only M4 (lower bound) and are decomposed as mechanisms in 3.2. Education is not controlled (it precedes the skill level of the job); 4.1 uses it instead of skill level. Missing values of the controls form their own category, so N is the same in all models.
- **Low pay** (stage 1 in 2.5): `lowpay_h` = gross hourly wage below 2/3 of the median of employees; `lowpay_m` = gross monthly earnings below 60 % of the median. Hourly wage = PY010G / (months as employee × 52/12 × usual weekly hours PL060), trimmed at the weighted 1st/99th percentile per year.
- **Transfer types** (3.3): HY020 − HY022 split in proportion to the gross components HY050, HY060, HY070, PY090, PY120 + PY130, PY140, so the six net types add up exactly to the transfers in the outcome.

## Why margins and dispersion instead of F statistics

Wald F statistics depend on the number of categories (skill 3 df, sector 12 df), on the sample size and on the prevalence of the outcome, which is much lower after transfers. They are therefore not comparable between skill and sector, or between pre and post.

Logit coefficients are not comparable across models or outcomes either (Mood 2010). The scripts therefore compare:

- predicted probabilities and their differences (Long and Mustillo 2021);
- the population-weighted dispersion of the group rates;
- discriminatory accuracy (AUC);
- dominance statistics;
- KHB decompositions, which put the reduced and the full model on the same scale.

The pre/post comparison is a formal test in a stacked model.

## Packages

Stata 17 or newer, plus `estout`, `khb`, `somersd` and `domin` (`ssc install`). There are no line continuations anywhere; every command is on one line.

## Outputs

Everything goes to `$OUT` (`/Users/anna/Desktop/USB/ISCO#NACE`):

- the paper's own copies of the intermediate files from 1.1–1.3;
- analysis file `ISCOxNACE_Analysis.dta`;
- one log per script;
- one Excel file per script (`Results_2.1_Descriptives.xlsx` … `Results_3.3_Transfer_Shapley.xlsx`, `Results_4.1_Robustness.xlsx`), one sheet per table block;
- LaTeX OR tables (2.2).

## Known limitations

- **Repeated households.** The cross-sectional UDB cannot link households across waves (4-year rotation). Pooled standard errors are therefore slightly too small. Robustness checks R8–R10 use only non-overlapping waves.
- **Timing.** Occupation, sector and weekly hours refer to the job at the interview; income and months of employment refer to the previous year. 3.2 Part E repeats the mediation for job stayers (PL160).
- **Hourly wage.** Earnings enter both the hourly wage and the outcome (division bias); the wage is derived, not observed.
- **KHB standard errors.** `khb` does not support the `svy` prefix. It uses `[pw=dwt]` with `vce(cluster hh_cl)` instead; the point estimates are identical.
- **Shapley decomposition.** Descriptive (raw rates, fixed threshold); it splits the observed change, not a causal effect of each programme.

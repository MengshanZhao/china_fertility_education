# Replication code

**Paper:** "Family Plans and Planning Policy: The Role of Women's Human Capital in Shaping China's Fertility Trends"

These scripts reproduce every regression table in the paper (Tables 2–6) and its appendix (Tables A2–A6), and the regression numbers quoted in the text. They start from the raw CFPS files and province-level statistics. The descriptive tables (Tables 1 and A1) and the figures are not included.

## Software

- R 4.2.1. Packages (versions used): data.table 1.18.0, dplyr 1.1.4, tidyr 1.3.1, stringr 1.5.1, readxl 1.4.1, haven 2.5.3, fixest 0.11.1, AER 1.2.10, sandwich 3.0.2.

## How to run

Put the raw input files in `data/raw/cfps/` and `data/raw/province/`; the file names are set in scripts 01, 03 and 04.

- `data/raw/cfps/`: the CFPS 2018 and 2020 individual and family-roster files (`ecfps2018person_202012.dta`, `ecfps2018famconf_202008.dta`, `cfps2020person_202112.dta`, `cfps2020famconf_202301.dta`), available to registered users from the Institute of Social Science Survey, Peking University.
- `data/raw/province/`: provincial and city statistics (`city_control_00_20.xlsx`, `province_college_9398.xlsx`, `gdp_control_province.csv`, `graduate.csv`, `province_population_2000_2023.xlsx`) and the birth-control fine rates and policy rules from the replication files of Ebenstein (2010) (`fines.dta`).

Then, from this folder, run:

```
Rscript run_all.R
```

The full run takes about 20–30 minutes. Most of that time is spent converting the CFPS files and running the bootstrap replications. The scripts run in this order, and each can also be run on its own once the earlier steps have been run:

| Script | What it does | Main output (`data/derived/` or `output/`) |
|---|---|---|
| `code/00_setup.R` | Loads packages and defines relative paths | – |
| `code/01_convert_cfps.R` | Converts the CFPS Stata files to CSV, keeping value labels as text | `CFPS_2018*.csv`, `CFPS_2020*.csv` |
| `code/02_prepare_cfps.R` | Builds women's fertility histories from the 2018–2020 family rosters and merges the individual questionnaires | `cfps_1820_female.csv` |
| `code/03_province_panel.R` | Builds the number of higher education institutions and the population by province and year | `province_college.csv`, `province_population.csv` |
| `code/04_analysis_sample.R` | Builds the analysis sample: the instrument, outcomes, controls and the policy-strictness index | `analysis_objects.rds` |
| `code/05_tables.R` | Estimates all regression tables | `output/*.csv` |

### Output files

| Paper | File in `output/` |
|---|---|
| Table 2 | `table2_main.csv` |
| Table 3, Panels A–D | `table3_iv_diagnostics.csv` |
| Table 4, Panels A–C | `table4_robustness.csv` |
| Table 5, Panels A–D | `table5_parity.csv` |
| Table 6 | `table6_mechanisms.csv` |
| Table A2 | `tableA2_province_correlates.csv` |
| Table A3 | `tableA3_province_controls.csv` |
| Table A4 | `tableA4_strictness_direct.csv` |
| Tables A5–A6 | `tableA5_A6_strictness_interactions.csv` |
| Numbers in Section 6.3 and its footnotes (five-point items; gap between desired and actual children; Anderson–Rubin intervals for the public-sector post, gender-role and gap outcomes) | `text_numbers.csv` |

## Estimation details

- **Sample:** women born 1980–1990 who completed the individual interview in both the 2018 and 2020 CFPS waves. Records with a first birth before age 12 or after 50 are dropped. Women born in Xinjiang, Ningxia, Inner Mongolia or Hainan are excluded. Each regression also drops observations with missing values in its own variables.
- **Instrument (PCA):** the number of regular higher education institutions per 10,000 residents in the woman's birth province, measured in her college-entry year.
  - Population is the provincial year-end resident population. The official series starts in 2000; for 1990–1999 the 2000 value is projected backward with the province's 1999 natural growth rate (China Statistical Yearbook 2000, table 4-3).
  - Four province-year counts of institutions are recording errors and are replaced by the average of the adjacent years: Hunan 1998, Heilongjiang 2002, Guizhou 2003 and Yunnan 2008.
- **College-entry year:** an approximation of the actual or potential gaokao year, inferred from the year the woman completed her highest level of schooling (`kw2y`):
  - college graduates: `kw2y − 4`
  - 12–15 years of schooling: `kw2y`
  - middle-school graduates: `kw2y + 3`
  - otherwise, or if `kw2y` is missing: birth year + 17
- **Specification:** all 2SLS and OLS models include family socioeconomic status at age 14, birth-cohort fixed effects, birth-province fixed effects and province-specific linear trends. The strictness models (Tables A4–A6) include cohort and province fixed effects only.
- **Births before and after 2014:** births are dated by the child's year of birth in the 2020 family roster. Births in 2014 or earlier count as pre-2014; births in 2015–2020, including 2020, count as post-2014.
- **Standard errors** are clustered by birth province (25 clusters in the estimation samples).
- **Bootstrap:** the standard deviations reported in brackets in Tables 2 and 6 come from 300 individual-level case-resampling replications (seed 20240624).
- **Table 3:**
  - Panel B's Anderson–Rubin confidence sets invert cluster-robust Anderson–Rubin tests. With one instrument the set solves a quadratic inequality, which the code solves in closed form.
  - Panel C is a placebo test. Women born 1970–1979 are assigned the PCA of their birth province in the year they turned 27 (1997–2006). The table compares the reduced form for their children born at age 27 or later with the reduced form for the main cohorts' number of children. The difference comes from a stacked regression with sample-specific coefficients.
  - Panel D follows the union-of-confidence-intervals approach of Conley, Hansen and Rossi (2012). The assumed direct effect of PCA equals a fraction (grid step 0.05) of the reduced-form effect of PCA on the outcome. The reported breakdown point is the smallest fraction at which the 95% confidence interval for the education effect includes zero.
- **Table 5, Panel D:** births above the policy limit are births after the first among those born in 2014 or earlier, plus births of order three or higher born in 2015–2020; all other births are within the limit, so the two counts add up to the number of children.
- **Table 4:** Panel A re-estimates the main 2SLS models with region × birth-cohort fixed effects (the seven regions listed under Figure 1), with province-specific quadratic trends, and without the four municipalities. Panel B drops one birth province at a time. Panel C reports wild cluster bootstrap p-values for the reduced form: 999 replications, Webb weights, null imposed, seed 20261029.

## Variable codebook (constructed variables)

| Variable | Definition | CFPS source |
|---|---|---|
| `cfps2020eduy` | Years of schooling. Missing values are filled from the highest level completed (university 16, junior college 15, senior/vocational high school 12, middle school 9, primary 6, none 0). | `cfps2020eduy`, `cfps2020edu` |
| `provd_born` | Birth province: the reported birth province for women born in another province, otherwise the 2018 province of residence | `qa401`, `qa401a_code`, `provcd18` |
| `prov_ratio` | PCA, the instrument (see above) | Province data |
| `college_entry_y` | Year in which PCA is measured (see above) | `kw2y`, `tb1y_a_p` |
| `qv04` | Family socioeconomic status at age 14 (1–5) | `qv04` |
| `no_of_child` | Number of children ever born | Family roster, children's birth years |
| `age_first_birth` | Age at first birth (mothers only) | Mother's and oldest child's birth years |
| `dummy_no_25`, `dummy_no_30` | No child before age 25 / 30: first birth after age 25 / 30, or no child | Constructed |
| `no_of_child_after14` | Children born in 2015–2020; `before14` = children born in 2014 or earlier | Children's birth years, 2020 roster |
| `total_fert_with_intent` | Expected children: current children plus 1 if the woman plans a birth within two years | `qka205` (2020) |
| `disobey` | Births above the policy limit: equals 1 unless the woman has no child, one child, or two children with at least one born after 2014. Women born 1981–1985 who plan a birth within two years are coded 0. | Constructed |
| `ge2_before14`, `b_lt3to3`, etc. | Parity indicators before 2014 and transitions after 2014 (Table 5, Panels A–B) | Constructed |
| `u_first_post`, `u_second_post`, `u_third_post` | First, second, and third or higher-order birth in 2015–2020, all women (Table 5, Panel C) | Constructed |
| `excess_births`, `within_births` | Births above and within the policy limit (Table 5, Panel D) | Constructed |
| `n_after27` | Placebo cohorts (born 1970–1979): children born at age 27 or later (Table 3, Panel C) | Constructed |
| `q_c`, `q_c_agree` | Agreement that "a woman is complete only when she has children" (1–5); indicator for agree or strongly agree (4–5) | `qm1103` (2020) |
| `qka202` | Ideal number of children | `qka202` (2018) |
| `q_b`, `q_b_agree` | Agreement that "it is better for a woman to marry well than to work well" (1–5); indicator for agree or strongly agree (4–5) | `qm1102` (2020) |
| `q_a`, `q_a_agree` | Agreement that "men should focus on their careers and women on their families" (1–5); indicator for agree or strongly agree (4–5) | `qm1101` (2020) |
| `govern_work` | Holds an official establishment post (*bianzhi*) in government, a public institution or a state-owned enterprise | `qg2032` (2020) |
| `non_agri_work` | Works in a non-agricultural job | `qg101` (2020) |
| `be_employed` | Employee, not self-employed | `jobclass` (2020) |
| `strict` | Policy-strictness index: rule score (one-child = 2, 1.5-child = 1, two-child = 0) + urban hukou + standardized fine rate at age 10 | `qa301`; `fines.dta` |

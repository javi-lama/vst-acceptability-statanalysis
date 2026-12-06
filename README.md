# Acceptability of Video-Observed Therapy for Tuberculosis in Lima, Peru (vDOT)

Statistical analysis code and results for a cross-sectional survey of people receiving tuberculosis (TB) treatment under directly observed therapy (DOT) at 19 health facilities in 5 health jurisdictions of Metropolitan Lima and Callao, Peru (August–December 2025; N = 473). Thesis project, Universidad Peruana Cayetano Heredia (UPCH).

## Objectives

1. Estimate the prevalence of vDOT **acceptability** (`vdot_gustaria`) and **self-efficacy / willingness to comply** (`vdot_dispuesto`). Both are 5-point Likert items dichotomized at 4–5 = yes.
2. Identify factors associated with each outcome, reported as adjusted prevalence ratios (aPR).

## Status

Closed (2026). The analysis is complete. Figures were prepared for IDWeek 2026 and the Union World Conference on Lung Health 2026.

A fresh-session re-run (R 4.5.2, 2026-12-05) of the code as committed reproduced every final-model, sensitivity, prevalence and Donner result exactly (identical CSVs and model tables) and every figure byte for byte. The descriptive and bivariate tables in `06_results/tables` are the versions this code produces.

## Results

Prevalence (cluster-robust HC1 Wald 95% CI; 19 clusters):

| Outcome | Prevalence (95% CI) |
| --- | --- |
| Acceptability | 61.3% (57.0–65.9) |
| Self-efficacy / willingness | 42.3% (36.2–49.4) |

Selected adjusted prevalence ratios (modified Poisson, cluster-robust SE). The full models are in `06_results/tables/MV_vdot_*_FINAL.docx`.

| Outcome | Factor | aPR (95% CI) |
| --- | --- | --- |
| Acceptability | Can record and send videos from a phone | 2.04 (1.53–2.73) |
| Acceptability | Technical higher education (vs primary) | 2.16 (1.44–3.25) |
| Acceptability | Safe and private place for vDOT | 1.64 (1.19–2.25) |
| Acceptability | Considered discontinuing TB treatment | 0.59 (0.40–0.86) |
| Self-efficacy | Callao (vs Lima Centro) | 2.05 (1.58–2.67) |
| Self-efficacy | Likely smartphone access in the next 6 months | 1.45 (1.16–1.81) |
| Self-efficacy | Diabetes mellitus | 0.59 (0.39–0.91) |
| Self-efficacy | Illicit drug use | 0.64 (0.44–0.92) |

## Methods (summary)

- **Models.** Modified Poisson GLM (log link) with Liang–Zeger cluster-robust SE (HC1) on health facility. Backward elimination (p ≥ 0.05) on a fixed analytic sample of N = 473; age, sex and jurisdiction are forced into every model.
- **Exclusions and recoding.** Variables missing not at random (income, money spent, foregone earnings, travel time) were excluded a priori. Phone-dependent items were recoded logically when the participant had no phone access.
- **Sensitivity analyses.** Cluster-robust vs HC0 SE; an alternative Likert cut-point; four cluster-aware CI methods for prevalence (HC1 Wald, CR2 Satterthwaite, cluster bootstrap BCa, survey design); a Donner (1984) design analysis.
- **Full audit trail.** The final statistical audit and a suggested methods paragraph are in `07_reports/AUDIT_SUMMARY_v3.md`. Its execution-sequence section predates this layout; the run order below supersedes it.

## Structure

```
05_analysis/
  run_all_master.R             core pipeline: cleaning -> transformations -> Phase 0-4
  scripts/
    01_data_transformation/    raw survey -> df_clean -> df_stat (one script per domain)
    02_exploratory_bivariate/  frequency tables, bivariate tables, crude PR, 2x2 analysis
    03_multivariable_analysis/ Phase 0-4 (sample audit, df_bivar, EPV, final models, sensitivity),
                               Likert sensitivity, Donner design analysis, prevalence CIs
    04_tables_and_graphs/      Likert table, thesis and conference figures, decision algorithm
06_results/    tables (.docx) and figures (.png); logs/ and models/ are not tracked
07_reports/    final statistical audit
04_data/       RESTRICTED, not version-controlled (raw, processed)
```

## Reproduce

The scripts share objects in one R session. Run them from the project root in a fresh session with a UTF-8 locale; they need `04_data/raw/`, which is not shared.

```r
source("05_analysis/run_all_master.R")   # cleaning, transformations, Phase 0-4 (final models, SENS_*)
# then, in the same session:
source("05_analysis/scripts/03_multivariable_analysis/Prevalence_ClusterRobust_CI.R")
source("05_analysis/scripts/03_multivariable_analysis/Phase4_Sensitivity_Analysis_Likert.R")
source("05_analysis/scripts/03_multivariable_analysis/Donner_Power_Analysis.R")
# 02_exploratory_bivariate/*.R and 04_tables_and_graphs/*.R in any order;
# Freq_Table_demog.R must run before Freq_Table_tech.R.
```

- **Packages.** tidyverse (dplyr, tidyr, readr, stringr, forcats, ggplot2), janitor, naniar, labelled, gtsummary, flextable, officer, broom, sandwich, lmtest, clubSandwich, survey, boot, car, lme4, ggpubr, patchwork, scales, ragg, systemfonts, testthat.
- **Fonts.** `THEUNION_Graphs.R` and `vDOT_Decision_Algorithm.R` use the Aptos font that ships with Microsoft PowerPoint for macOS.

## Data availability

Individual-level data are not shared. They are sensitive health data of people with TB (Peru, Ley 29733) and are covered by the ethics approval. `04_data/` is excluded from version control, and only aggregate results are published.

## License

Code: [MIT](LICENSE).

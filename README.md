# Predictors-of-Wellbeing-China-2022

This repository provides the core analysis code for the revised PBICR-2022
study, *Predictors of Well-being among Older Adults in Mainland China: A
Hierarchical Regression Analysis Based on Andersen’s Behavioural Model*.

The final analytic sample contains **4,184 adults aged 60 years or older**.
Participant-level PBICR data are not included. Authorized researchers may
request access from the PBICR project team and place `总数据30505.xlsx` in a
local `data/` directory before running the code.

## Role/function of each code file

`01_build_cohort_4184.py` constructs the final cohort from the raw PBICR-2022
workbook, corrects year-only birth responses, applies the final eligibility
and data-validity rules, and exports the participant-flow table.

`02_clean_and_finalize_4184.R` cleans and codes questionnaire variables,
calculates scale scores and B-PSQI components, and writes the final analytic
dataset.

`03_descriptive_and_correlation_4184.R` generates Table 1 descriptive
statistics, skewness and kurtosis, unadjusted analyses, Cronbach’s alpha, and
Spearman correlations including Figure 3.

`04_lasso_main.py` fits the primary linear LASSO model using 10-fold
cross-validation, seed 42, and the 1-SE rule.

`04b_lasso_excluding_eq5d.py` repeats LASSO variable selection after excluding
EQ-5D-5L.

`05_main_regression_models_4184.R` fits the primary hierarchical linear
regressions and the binary logistic regression for low well-being with HC3
robust standard errors; it also writes VIF and residual diagnostics.

`06_sensitivity_analyses_4184.R` fits the EQ-5D-5L exclusion models and the
demographic/lifestyle background-block linear and logistic sensitivity models.

`07_figure_lasso.R` generates the LASSO cross-validation and coefficient-path
figure (Figure 4); with `exclude_eq5d`, it generates the sensitivity figure.

`08_figure_logistic_forest.R` generates the logistic forest plot (Figure 5);
with `exclude_eq5d`, it generates the sensitivity forest plot.

`Wellbeing_vis_Figure1_Conceptual_Model.pptx` is the editable Figure 1.

`Wellbeing_vis_Figure2_Participant_Flow.pptx` is the editable Figure 2 for the
final 4,184-person sample.

## Run order

```bash
python 01_build_cohort_4184.py
Rscript 02_clean_and_finalize_4184.R
Rscript 03_descriptive_and_correlation_4184.R
python 04_lasso_main.py
Rscript 05_main_regression_models_4184.R
python 04b_lasso_excluding_eq5d.py
Rscript 06_sensitivity_analyses_4184.R
Rscript 07_figure_lasso.R
Rscript 07_figure_lasso.R exclude_eq5d
Rscript 08_figure_logistic_forest.R
Rscript 08_figure_logistic_forest.R exclude_eq5d
```

## Software and data protection

Python packages are listed in `requirements.txt`; R packages are listed in
`R_packages.txt`. The analyses were run in Python 3 and R 4.6.2.

The `.gitignore` excludes all files under `data/`, `work/` and generated
`outputs/`. Do not remove these rules or commit participant-level data.

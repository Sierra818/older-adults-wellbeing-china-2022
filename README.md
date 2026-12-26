# Predictors of Well-being among Older Adults in Mainland China

Analysis code and editable Figures 1–2 for:

**Predictors of Well-being among Older Adults in Mainland China: A Hierarchical Regression Analysis Based on Andersen’s Behavioural Model**

## Code files

- `Wellbeing_1_data_preparation.py` — screens 30,505 PBICR-2022 records and exports the 4,087-person cohort identifiers and exclusion register.
- `Wellbeing_2_clean_code_finalize.R` — constructs and codes analysis variables and creates the 4,087-person sensitivity dataset and 3,914-person primary dataset.
- `Wellbeing_3_descriptive_spearman.R` — generates Table 1 inputs, distribution checks, univariate analyses, Cronbach’s alpha, Spearman correlations and Figure 3.
- `Wellbeing_4_impute_mi50.R` — performs predictive mean matching to generate 50 completed datasets (20 iterations; seed 42).
- `Wellbeing_5_lasso_models.py` — runs the main LASSO, the EQ-5D-5L exclusion LASSO and the 50 MI-LASSO models.
- `Wellbeing_6_ols_logistic_sensitivity.R` — runs hierarchical OLS, logistic regression, HC3 inference, sensitivity analyses and Rubin pooling.
- `Wellbeing_7_background_logistic_sensitivity.R` — runs the binary logistic sensitivity analysis with the demographic/lifestyle background block followed by the Andersen domains (Models 1–4; Supplementary Table 7 Panel B).
- `Wellbeing_vis_Figure1_Conceptual_Model.pptx` — editable native-shape conceptual framework (Figure 1).
- `Wellbeing_vis_Figure2_Participant_Flow.pptx` — editable native-shape participant-flow diagram (Figure 2).
- `Wellbeing_vis_Figure4_LASSO.R` — draws Figure 4 and Supplementary Figs. 2, 4 and 5.
- `Wellbeing_vis_Figure5_Logistic_Forest.R` — draws Figure 5 and Supplementary Figs. 3 and 6.

## Run order

```bash
python Wellbeing_1_data_preparation.py
Rscript Wellbeing_2_clean_code_finalize.R
Rscript Wellbeing_3_descriptive_spearman.R
Rscript Wellbeing_4_impute_mi50.R
python Wellbeing_5_lasso_models.py
Rscript Wellbeing_6_ols_logistic_sensitivity.R
Rscript Wellbeing_7_background_logistic_sensitivity.R
Rscript Wellbeing_vis_Figure4_LASSO.R
Rscript Wellbeing_vis_Figure5_Logistic_Forest.R
```

Figures 1 and 2 are edited directly in PowerPoint.

Install Python dependencies from `requirements.txt` and the R packages listed in `R_packages.txt`. Set `WELLBEING_PROJECT_DIR` for the repository directory and `WELLBEING_DATA_DIR` for the directory containing the authorized input datasets. Temporary files are written to `work/` and aggregate outputs to `results/`.

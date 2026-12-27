# Manifest of files created for the regression analysis

Run everything with `Rscript run_all.R` from the QT2 folder, then render `regression.Rmd`.
No existing file was edited, moved or deleted. There is no train/test split: all models are fitted and evaluated on all 8,785 complete rows; 10-fold CV is the out-of-sample check.

## Code and notebook

| File | Description |
|---|---|
| `run_all.R` | Sources R/00 to R/08 in order; runs the whole analysis end to end. |
| `R/00_setup.R` | Packages, paths, seed 2026, ggplot theme, save/skewness/kurtosis helpers, text log and hypothesis-test log helpers. |
| `R/01_prepare_data.R` | Cleaning copied from eda.R, modelling variables, dummy coding, modelling rows (all complete cases, no split), missing-data t-tests. |
| `R/02_eda_feedback.R` | Section A: variable levels table, histogram + Q-Q without density, every eda.R hypothesis test with H0/H1. |
| `R/03_model_building.R` | Sections B and C: M_full, education coding test, VIF, AIC/BIC backward elimination, partial F-tests, interactions, M1. |
| `R/04_skewness_failure.R` | Section D: skewness, partial-residual plots, curvature tests, influence, residuals by decile, top-income sensitivity, F-grade residuals, RESET; fits M2. |
| `R/05_transformations.R` | Section E: Box-Cox, M3 (Box-Cox y), M4 (log y), model comparison, residual Q-Q and income partial-residual figures. |
| `R/06_diagnostics.R` | Section F: choice of M_final, assumption tests, HC3 robust SEs, diagnostic and coefficient figures, influential-point sensitivity. |
| `R/07_validation.R` | Section G: in-sample RMSE/MAE/R2 on all rows, hand-written 10-fold CV, F vs non-F RMSE, predicted vs actual figure. |
| `R/08_logistic.R` | Section H: logistic regression for at_risk_flag, odds ratios, LR test, confusion matrices, AUC, socio-economic-only model, ROC figure; writes session_info.txt. |
| `regression.Rmd` | Notebook; each chunk reads its code from the matching R/ script, followed by the tables and figures it produced. |
| `regression.html` | Self-contained rendered notebook with floating table of contents. |

## Tables and logs (model_output/)

| File | Description |
|---|---|
| `regression_log.txt` | Full printed output: every model summary, test, VIF table and intermediate table. |
| `session_info.txt` | R sessionInfo() from the last run. |
| `regression_hypothesis_tests.csv` | Every test in sections B to H: H0, H1, statistic, df, p-value, decision at 5%. |
| `eda_hypothesis_tests.csv` | Every test used in eda.R with H0, H1, statistic, df, p, Holm p (eda.R's 4-test family and all tests), effect size. |
| `variable_levels.csv` | Each variable's type, missing count, levels or range, and level counts with percentages. |
| `dropped_pairs.csv` | Correlations behind dropping age (vs grade_level) and num_siblings (vs family_size). |
| `dummy_coding.csv` | Reference level and other levels for every factor; note on education rank coding. |
| `sample_sizes.csv` | Rows at each stage: raw, after duplicates, complete cases used for modelling. |
| `missing_data_comparison.csv` | Dropped vs kept rows: means and Welch t-tests for final grade, income, previous grade. |
| `vif_full.csv` | GVIF, Df and GVIF^(1/(2Df)) for M_full. |
| `education_income_correlations.csv` | Correlations between the two education ranks and income. |
| `selection_steps.csv` | Backward elimination paths by AIC and by BIC. |
| `interaction_tests.csv` | Partial F-tests and adjusted R-squared gains for the four interactions, with keep decision. |
| `coef_M1.csv` | M1 coefficients: estimate, SE, t, p, 95% CI, standardised beta, H0/H1. |
| `anova_M1.csv` | Type II ANOVA table for M1. |
| `skewness_table.csv` | Skewness and excess kurtosis of the response, numeric predictors and residuals of M1 to M4. |
| `curvature_tests.csv` | Partial F-tests for squared terms of income, study hours, distance, previous grade, attendance. |
| `influence_summary.csv` | Counts of high-leverage, high-Cook's and large-residual rows, and their share in variable tails and among F-grade students. |
| `top_influential.csv` | The 20 rows with the largest Cook's distance in M1, with their x values. |
| `residuals_by_decile.csv` | Mean residual, residual SD and RMSE by decile of income, study hours, distance and fitted value (M1, M2). |
| `sensitivity_top_income.csv` | Income coefficient and t-value in M1 and M2 with and without the top 1% of incomes. |
| `negative_residuals_f_grade.csv` | Share of residuals below -3 SD that belong to F-grade students. |
| `boxcox.csv` | Box-Cox lambda-hat, 95% CI and LR test of lambda = 1 for M1 and M2. |
| `model_comparison.csv` | M1 to M4: fit statistics, RMSE/MAE on the % scale, residual shape, Shapiro-Wilk, Breusch-Pagan, RESET, influence. |
| `coef_final.csv` | M_final coefficients (same columns as coef_M1.csv). |
| `coef_final_robust.csv` | M_final with HC3 robust SEs, compared with OLS SEs. |
| `sensitivity_influential.csv` | M_final coefficients with and without rows with Cook's D > 4/n. |
| `validation.csv` | In-sample RMSE/MAE/R2 on all rows, 10-fold CV RMSE, F-grade vs other RMSE for M1 to M4 and M_final. |
| `logistic_coefficients.csv` | Logistic coefficients, odds ratios with 95% CI, Wald z-tests, H0/H1. |
| `logistic_summary.csv` | AUC with 95% CI, McFadden R2 and LR test for the full and socio-economic-only logistic models; DeLong p. |
| `logistic_confusion.csv` | In-sample confusion matrices at 0.5 and at the Youden-optimal threshold. |
| `key_results.md` | Headline numbers, no prose. |
| `MANIFEST.md` | This file. |

## Figures (eda_output/, new files only)

| File | Description |
|---|---|
| `eda2_fig02_hist_qq_final_grade.png` | Count histogram and normal Q-Q plot of the final grade, no density curve. |
| `reg_fig01_partial_residuals_M1.png` | Component + residual plots for five numeric predictors in M1. |
| `reg_fig02_residual_by_income_decile.png` | Mean residual by income decile, M1 vs M2. |
| `reg_fig03_boxcox_profile.png` | Box-Cox profile log-likelihood with 95% CI, M1 and M2. |
| `reg_fig04_residual_qq_by_model.png` | Q-Q plots of standardised residuals for M1 to M4. |
| `reg_fig05_partial_residual_income_raw_vs_log.png` | Income partial-residual plots, M1 (lakh) vs M2 (log10). |
| `reg_fig06_diagnostics_final.png` | 2x2 diagnostic panel for M_final, F-grade students highlighted. |
| `reg_fig07_coefficients_final.png` | M_final coefficients with 95% CIs (standardised betas for numeric predictors). |
| `reg_fig08_pred_vs_actual_test.png` | Predicted vs actual final grade, all rows. |
| `reg_fig09_logistic_roc.png` | ROC curves for the two logistic models. |

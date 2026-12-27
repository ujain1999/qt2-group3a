# Key results (numbers only)

Generated from the files in model_output/ after `Rscript run_all.R`. p = 0 in a CSV means the value underflowed (< 1e-300).

## Data and sample sizes

- Rows: 12,025 raw; 12,000 after removing 25 exact duplicates.
- No train/test split: every model is fitted and evaluated on the same rows; 10-fold cross-validation is the out-of-sample check.
- Complete cases on all candidate variables: 8,785 rows, used by every model (M_full to M4, M_final, logistic).
- Dropped vs kept rows, final_grade_pct: mean 67.14 vs 66.87, Welch t = 1.08 (df 5,655.8), p = 0.2814.
- Dropped vs kept rows, annual_family_income_inr: mean 636,644.52 vs 643,731.91, Welch t = -0.35 (df 4,277.2), p = 0.7256.
- Dropped vs kept rows, previous_year_grade_pct: mean 62.49 vs 62.28, Welch t = 0.89 (df 4,880.4), p = 0.3709.

## Predictors

- age vs grade_level: r = 0.925; kept grade_level, dropped age.
- family_size vs num_siblings: r = 0.937; kept family_size, dropped num_siblings.
- Also excluded before modelling: student_id, survey_date, grade_class and at_risk_flag (derived from the response), grade_change, family_income_bracket (continuous income used).
- Parents' education, factor coding vs rank scores (partial F): F = 1.197, df = (10, 8736), p = 0.2871 (rank coding not rejected at 5%); rank scores kept in the main model as specified.
- VIF (M_full): maximum GVIF^(1/(2Df)) = 1.296 (father_edu_rank); maximum GVIF = 1.681 (father_edu_rank).
- r(father_edu_rank vs mother_edu_rank) = 0.540.
- r(father_edu_rank vs income_lakh) = 0.396.
- r(mother_edu_rank vs income_lakh) = 0.403.
- Backward AIC dropped (8): academic_year, mother_occupation, school_type, distance_to_school_km, grade_level, parental_involvement_score, gender, residence_type.
- Backward BIC dropped (9): mother_occupation, father_occupation, academic_year, school_type, gender, residence_type, grade_level, distance_to_school_km, parental_involvement_score. BIC model selected.
  - add back parental_involvement_score to the BIC-selected model: F = 0.728, df = (1, 8770), p = 0.3935.
  - add back distance_to_school_km to the BIC-selected model: F = 0.179, df = (1, 8770), p = 0.6725.
  - add back grade_level to the BIC-selected model: F = 0.113, df = (1, 8770), p = 0.7370.
  - add back father_occupation to the BIC-selected model: F = 2.683, df = (6, 8765), p = 0.0133.
  - add back mother_occupation to the BIC-selected model: F = 1.263, df = (7, 8764), p = 0.2646.
  - add back residence_type to the BIC-selected model: F = 1.752, df = (2, 8769), p = 0.1735.
  - add back school_type to the BIC-selected model: F = 0.082, df = (2, 8769), p = 0.9214.
  - add back gender to the BIC-selected model: F = 1.477, df = (2, 8769), p = 0.2285.
  - add back academic_year to the BIC-selected model: F = 0.113, df = (3, 8768), p = 0.9525.
  - all terms dropped by BIC, jointly: F = 1.339, df = (25, 8746), p = 0.1199.
- Interactions (rule: keep if p < 0.05 and adjusted R-squared gain >= 0.001):
  - has_internet_access:has_computer_or_laptop: F = 4.329, p = 0.0375, adj R2 gain = 0.00026, kept = FALSE.
  - previous_year_grade_pct:income_lakh: F = 4.949, p = 0.0261, adj R2 gain = 0.00030, kept = FALSE.
  - extra_tutoring:income_lakh: F = 0.013, p = 0.9103, adj R2 gain = -0.00008, kept = FALSE.
  - father_edu_rank:mother_edu_rank: F = 0.439, p = 0.5077, adj R2 gain = -0.00004, kept = FALSE.
- M1 terms (M2 = same with log10_income in place of income_lakh): previous_year_grade_pct, income_lakh, father_edu_rank, mother_edu_rank, study_hours_per_week, attendance_rate_pct, family_size, has_internet_accessYes, has_computer_or_laptopYes, extra_tutoringYes, scholarship_statusFull, scholarship_statusPartial, single_parent_householdYes.

## Model comparison (n = 8,785, in-sample)

| Model | Response | Params | R2 | Adj R2 | Resid SE | AIC | BIC | RMSE (%) | MAE (%) | R2 (% scale) | CV10 RMSE | Resid skew | Resid ex. kurt | SW W (p) | BP (p) | RESET p | abs rstudent > 3 | max Cook's D |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| M1 | final_grade_pct (untransformed) | 14 | 0.3272 | 0.3262 | 9.570 | 64,631.5 | 64,737.7 | 9.563 | 6.978 | 0.3272 | 9.579 | -1.372 | 6.402 | 0.9208 (2.29e-45) | 36.11 (0.0006) | 0.5275 | 111 | 0.0144 |
| M2 | final_grade_pct (untransformed) | 14 | 0.3283 | 0.3273 | 9.562 | 64,616.5 | 64,722.7 | 9.555 | 6.972 | 0.3283 | 9.571 | -1.387 | 6.484 | 0.9192 (1.08e-45) | 37.47 (0.0003) | 0.0420 | 107 | 0.0109 |
| M3 | Box-Cox, lambda = 2 | 14 | 0.3698 | 0.3689 | 599.421 | 137,323.8 | 137,430.0 | 9.596 | 6.975 | 0.3225 | 9.611 | -0.297 | 1.795 | 0.9799 (4.98e-26) | 176.59 (8.43e-31) | 2.01e-05 | 103 | 0.0219 |
| M4 | log(final_grade_pct) | 14 | 0.2286 | 0.2274 | 0.180 | -5,188.4 | -5,082.2 | 9.616 | 7.075 | 0.3197 | 9.636 | -4.221 | 39.221 | 0.7443 (2.55e-66) | 18.09 (0.1540) | 4.12e-05 | 113 | 0.0361 |

AIC, BIC, R2 and residual SE are comparable only between M1 and M2 (same response). RMSE, MAE, R2 (% scale) and CV metrics are on the percentage scale (M3, M4 back-transformed without bias correction; all in-sample except CV10).
- Box-Cox (M1): lambda-hat = 1.98, 95% CI [1.91, 2.04]; lambda = 1 inside CI: FALSE; LR test of lambda = 1: chi-square = 831.5, p = 7.78e-183.
- Box-Cox (M2): lambda-hat = 1.97, 95% CI [1.90, 2.04]; lambda = 1 inside CI: FALSE; LR test of lambda = 1: chi-square = 826.6, p = 8.93e-182.
- M3 uses lambda = 2  (lambda-hat rounded to nearest 0.25).

## Skewness and where M1 fails

- final_grade_pct (response): skewness -0.521, excess kurtosis 1.612.
- previous_year_grade_pct (predictor): skewness 0.050, excess kurtosis -0.035.
- annual_family_income_inr (predictor): skewness 4.780, excess kurtosis 43.971.
- log10_income (predictor): skewness 0.432, excess kurtosis 0.023.
- study_hours_per_week (predictor): skewness 2.172, excess kurtosis 18.047.
- attendance_rate_pct (predictor): skewness -0.166, excess kurtosis -0.479.
- distance_to_school_km (predictor): skewness 2.032, excess kurtosis 5.525.
- father_edu_rank (predictor): skewness 0.155, excess kurtosis -0.754.
- mother_edu_rank (predictor): skewness 0.131, excess kurtosis -0.742.
- parental_involvement_score (predictor): skewness -0.092, excess kurtosis -0.363.
- grade_level (predictor): skewness 0.015, excess kurtosis -1.233.
- family_size (predictor): skewness 0.148, excess kurtosis -0.254.
- residuals M1 (residuals): skewness -1.372, excess kurtosis 6.402.
- residuals M2 (residuals): skewness -1.387, excess kurtosis 6.484.
- residuals M3 (residuals): skewness -0.297, excess kurtosis 1.795.
- residuals M4 (residuals): skewness -4.221, excess kurtosis 39.221.
- Curvature (squared term added to M1, partial F):
  - income_lakh: F = 9.775, p = 0.0018.
  - study_hours_per_week: F = 0.026, p = 0.8731.
  - distance_to_school_km (not in M1; added with its linear term): F = 0.447, p = 0.5037.
  - previous_year_grade_pct: F = 0.042, p = 0.8382.
  - attendance_rate_pct: F = 0.641, p = 0.4234.
- hat > 2p/n: 267 rows (3.04%). Share in top 1%/5% income: 32.6%/54.7%; top 1%/5% study hours: 13.9%/24.3%; top 1%/5% distance: 1.1%/7.1%; F-grade: 0.4%.
- Cook's D > 4/n: 316 rows (3.60%). Share in top 1%/5% income: 2.8%/9.8%; top 1%/5% study hours: 3.8%/8.2%; top 1%/5% distance: 2.2%/8.9%; F-grade: 41.1%.
- |studentised residual| > 3: 111 rows (1.26%). Share in top 1%/5% income: 0%/5.4%; top 1%/5% study hours: 0%/3.6%; top 1%/5% distance: 1.8%/3.6%; F-grade: 94.6%.
- Base rates in all rows: top 1%/5% of each variable = 1%/5%; F-grade = 1.8%.
- Mean residual by income decile, M1 (deciles 1 to 10): -0.78, -0.05, -0.33, 0.23, 0.16, 0.15, -0.38, 0.27, 0.26, 0.47.
- Mean residual by income decile, M2 (deciles 1 to 10): 0.09, 0.38, -0.15, 0.22, 0.00, -0.05, -0.74, -0.18, -0.20, 0.62.
- Without the top 1% of incomes (n 8,785 -> 8,697), M1 coefficient on income_lakh: 0.0758 -> 0.0944 (24.5%); t: 5.94 -> 5.71.
- Without the top 1% of incomes (n 8,785 -> 8,697), M2 coefficient on log10_income: 2.3025 -> 2.2066 (-4.2%); t: 7.09 -> 6.59.
- M1 residuals below -3 residual SD: 110, of which 105 (95.5%) are F-grade students (final grade < 40).
- M2 residuals below -3 residual SD: 107, of which 102 (95.3%) are F-grade students (final grade < 40).
- RESET (M1): F = 0.640, df = (2, 8769), p = 0.5275.
- RESET (M2): F = 3.171, df = (2, 8769), p = 0.0420.
- RESET (M3): F = 10.830, df = (2, 8769), p = 2.01e-05.
- RESET (M4): F = 10.109, df = (2, 8769), p = 4.12e-05.
- RESET (M_final): F = 3.171, df = (2, 8769), p = 0.0420.

## Final model

- M2 chosen. Among models with the untransformed response, M2 has the lower AIC (64616.5 vs 64631.5). Neither transformed-response model beats its RMSE on the percentage scale (M2 9.555; M3 9.596; M4 9.616). 
- M_final overall F = 329.77, df = (13, 8771), p = < 1e-300. R2 = 0.3283, adjusted R2 = 0.3273, n = 8,785.
- Breusch-Pagan test: BP chi-square = 37.4700, df = 13, p = 0.0003.
- Shapiro-Wilk test on 5,000 sampled residuals: W = 0.9192, df = n/a, p = 1.08e-45.
- Ramsey RESET test (powers 2 and 3 of fitted values): RESET F = 3.1711, df = 2, 8769, p = 0.0420.
- Bonferroni outlier test (largest |studentised residual|): studentised residual = -8.1058, df = 8770, p = 5.22e-12.

| Term | Estimate | SE | t | p | 95% CI | Std beta | HC3 SE | HC3 p |
|---|---|---|---|---|---|---|---|---|
| (Intercept) | 13.4859 | 1.8197 | 7.41 | 1.37e-13 | [9.9188, 17.0529] |  | 1.7649 | 2.38e-14 |
| previous_year_grade_pct | 0.4271 | 0.0108 | 39.47 | 8.61e-314 | [0.4058, 0.4483] | 0.391 | 0.0109 | 2.71e-307 |
| log10_income | 2.3025 | 0.3246 | 7.09 | 1.41e-12 | [1.6662, 2.9389] | 0.085 | 0.3239 | 1.26e-12 |
| father_edu_rank | 0.5719 | 0.0849 | 6.74 | 1.74e-11 | [0.4054, 0.7383] | 0.075 | 0.0833 | 7.12e-12 |
| mother_edu_rank | 0.6388 | 0.0851 | 7.50 | 6.84e-14 | [0.4719, 0.8056] | 0.084 | 0.0841 | 3.47e-14 |
| study_hours_per_week | 0.1650 | 0.0217 | 7.61 | 3.12e-14 | [0.1225, 0.2076] | 0.072 | 0.0215 | 1.95e-14 |
| attendance_rate_pct | 0.0773 | 0.0134 | 5.79 | 7.22e-09 | [0.0511, 0.1035] | 0.053 | 0.0135 | 1.04e-08 |
| family_size | -0.2747 | 0.0736 | -3.73 | 0.0002 | [-0.4190, -0.1304] | -0.033 | 0.0766 | 0.0003 |
| has_internet_accessYes | 1.4056 | 0.2140 | 6.57 | 5.38e-11 | [0.9862, 1.8251] | 0.060 | 0.2138 | 5.19e-11 |
| has_computer_or_laptopYes | 1.2875 | 0.2144 | 6.00 | 1.99e-09 | [0.8672, 1.7079] | 0.054 | 0.2183 | 3.80e-09 |
| extra_tutoringYes | 0.9761 | 0.2494 | 3.91 | 9.19e-05 | [0.4871, 1.4650] | 0.035 | 0.2570 | 0.0001 |
| scholarship_statusFull | 3.2631 | 0.3974 | 8.21 | 2.50e-16 | [2.4841, 4.0421] | 0.074 | 0.4100 | 1.96e-15 |
| scholarship_statusPartial | 1.3057 | 0.3030 | 4.31 | 1.65e-05 | [0.7118, 1.8995] | 0.039 | 0.2930 | 8.42e-06 |
| single_parent_householdYes | -0.9543 | 0.2946 | -3.24 | 0.0012 | [-1.5319, -0.3768] | -0.028 | 0.2852 | 0.0008 |

- Robust (HC3) SEs: No coefficient changes significance at 5%; HC3/OLS SE ratios range 0.97 to 1.04. 
- Refit without Cook's D > 4/n (n 8,785 -> 8,464): coefficient changes range -3.4% to 14.7%; every term keeps p < 0.05: TRUE.
- All rows, in-sample (n = 8785): RMSE 9.555, MAE 6.972, R2 0.3283; 10-fold CV RMSE 9.571; RMSE for F-grade students (n = 160) 39.124 vs others 8.037.

## Logistic regression (at_risk_flag)

- At-risk students: 160 of 8785 rows 
- M_final predictors: in-sample AUC = 0.579 (95% CI 0.533 to 0.626); McFadden R2 = 0.0085; LR test vs null chi-square = 13.64, df = 13, p = 0.3994.
- Socio-economic only: in-sample AUC = 0.556 (95% CI 0.512 to 0.601); McFadden R2 = 0.0043; LR test vs null chi-square = 6.87, df = 5, p = 0.2307.
- DeLong test, full vs socio-economic-only AUC: p = 0.2183.
- Threshold 0.5 (0.5000): accuracy 0.982, sensitivity 0.000, specificity 1.000 (TP 0, FP 0, TN 8625, FN 160).
- Threshold Youden-optimal (0.0240): accuracy 0.855, sensitivity 0.294, specificity 0.866 (TP 47, FP 1159, TN 7466, FN 113).

## Hypothesis-test log

- 115 tests in regression_hypothesis_tests.csv; 22 EDA tests in eda_hypothesis_tests.csv.

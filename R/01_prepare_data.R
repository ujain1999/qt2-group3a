# =============================================================================
# 01_prepare_data.R: load and clean exactly as eda.R does, then build the
# modelling data set, dummy coding, and missing-data checks
# =============================================================================
log_section("01 DATA PREPARATION")

# ---- Cleaning, copied from eda.R sections 1.1, 1.4 and 1.5 ------------------
raw <- read.csv("student_grade_ses_dataset.csv", na.strings = c("", "NA"), stringsAsFactors = FALSE)
df <- distinct(raw)
log_line("Raw rows: ", nrow(raw), "; after removing exact duplicates: ", nrow(df))

edu_levels <- c("No Formal Education", "Primary", "Secondary", "Higher Secondary",
                "Bachelor's Degree", "Master's Degree", "Doctorate")
income_levels <- c("Low", "Lower-Middle", "Middle", "Upper-Middle", "High")

df <- df %>%
  mutate(
    survey_date            = as.Date(survey_date),
    family_income_bracket  = factor(family_income_bracket, levels = income_levels),
    father_education_level = factor(father_education_level, levels = edu_levels),
    mother_education_level = factor(mother_education_level, levels = edu_levels),
    grade_class            = factor(grade_class),
    across(c(academic_year, gender, school_type, residence_type,
             father_occupation, mother_occupation, scholarship_status), factor),
    across(c(single_parent_household, has_internet_access, has_computer_or_laptop,
             extra_tutoring, at_risk_flag),
           ~ factor(.x, levels = c(0, 1), labels = c("No", "Yes"))),
    grade_change = final_grade_pct - previous_year_grade_pct
  )

# ---- Modelling variables ------------------------------------------------------
df <- df %>%
  mutate(
    income_lakh       = annual_family_income_inr / 1e5,       # readable coefficients
    log10_income      = log10(annual_family_income_inr),
    father_edu_rank   = as.integer(father_education_level),   # 1 = no formal education ... 7 = doctorate
    mother_edu_rank   = as.integer(mother_education_level),
    school_type        = relevel(school_type, ref = "Government"),
    scholarship_status = relevel(scholarship_status, ref = "No Scholarship"),
    father_occupation  = relevel(father_occupation, ref = "Unemployed"),
    mother_occupation  = relevel(mother_occupation, ref = "Unemployed"),
    residence_type     = relevel(residence_type, ref = "Rural"),
    gender             = relevel(gender, ref = "Female"),
    academic_year      = relevel(academic_year, ref = "2021-2022"),
    f_grade            = factor(ifelse(final_grade_pct < 40, "F grade (< 40%)", "Other students"),
                                levels = c("Other students", "F grade (< 40%)"))
  )

# Near-duplicate pairs: keep grade_level and family_size
pair_cor <- data.frame(
  pair = c("age vs grade_level", "family_size vs num_siblings"),
  kept = c("grade_level", "family_size"), dropped = c("age", "num_siblings"),
  pearson_r = c(cor(df$age, df$grade_level, use = "complete.obs"),
                cor(df$family_size, df$num_siblings, use = "complete.obs")),
  n = c(sum(complete.cases(df$age, df$grade_level)), sum(complete.cases(df$family_size, df$num_siblings))))
write_out(pair_cor, "dropped_pairs.csv")
log_print(pair_cor, "Near-duplicate predictor pairs")

numeric_preds <- c("previous_year_grade_pct", "income_lakh", "father_edu_rank", "mother_edu_rank",
                   "study_hours_per_week", "attendance_rate_pct", "parental_involvement_score",
                   "distance_to_school_km", "grade_level", "family_size")
factor_preds <- c("has_internet_access", "has_computer_or_laptop", "extra_tutoring",
                  "father_occupation", "mother_occupation", "scholarship_status", "residence_type",
                  "school_type", "gender", "single_parent_household", "academic_year")
candidates <- c(numeric_preds, factor_preds)
model_vars <- c("final_grade_pct", candidates)
log_line("Candidate predictors (", length(candidates), "): ", paste(candidates, collapse = ", "))
log_line("Excluded: student_id, survey_date, grade_class, at_risk_flag, grade_change (derived from or ",
         "unrelated to the response), family_income_bracket (continuous income used), age, num_siblings")

# ---- Dummy coding -------------------------------------------------------------
dummy_coding <- do.call(rbind, lapply(factor_preds, function(v) {
  lv <- levels(df[[v]])
  data.frame(variable = v, reference_level = lv[1], other_levels = paste(lv[-1], collapse = "; "),
             n_dummies = length(lv) - 1)
}))
dummy_coding <- rbind(dummy_coding,
  data.frame(variable = c("father_education_level", "mother_education_level"),
             reference_level = "Entered as rank 1-7 (No Formal Education = 1) in the main model",
             other_levels = paste(edu_levels, collapse = " < "), n_dummies = 0))
write_out(dummy_coding, "dummy_coding.csv")

# ---- Modelling rows: all complete cases (no train/test split) ------------------
# Every model is fitted and evaluated on the same rows; 10-fold cross-validation
# in 07_validation.R is the out-of-sample check.
df$row_id <- seq_len(nrow(df))
cc_flag <- complete.cases(df[, model_vars])
model_df <- df[cc_flag, ]
sample_sizes <- data.frame(stage = c("raw rows", "after removing duplicates", "complete cases used for modelling"),
                           rows = c(nrow(raw), nrow(df), nrow(model_df)))
write_out(sample_sizes, "sample_sizes.csv")
log_print(sample_sizes, "Sample sizes (no train/test split; all complete cases used)")

# ---- Missing data: are dropped rows different from kept rows? ------------------
log_section("01 MISSING DATA COMPARISON (all 12,000 rows)")
df$cc_status <- factor(ifelse(cc_flag, "kept", "dropped"), levels = c("kept", "dropped"))
miss_cmp <- do.call(rbind, lapply(c("final_grade_pct", "annual_family_income_inr", "previous_year_grade_pct"),
  function(v) {
    k <- df[[v]][df$cc_status == "kept"]; d <- na.omit(df[[v]][df$cc_status == "dropped"])
    tt <- t.test(d, k)
    log_print(tt, paste("Welch t-test, dropped vs kept rows:", v))
    add_test("B", paste("Welch t-test: dropped vs kept rows,", v), "complete-case filter",
             paste0("H0: the mean ", v, " of rows dropped for missing data equals that of rows kept"),
             paste0("H1: the mean ", v, " differs between dropped and kept rows"),
             "t", tt$statistic, tt$parameter, tt$p.value,
             "Supports missing at random if not rejected")
    data.frame(variable = v, n_kept = length(k), mean_kept = mean(k), n_dropped = length(d),
               mean_dropped = mean(d), t = unname(tt$statistic), df = unname(tt$parameter), p_value = tt$p.value)
  }))
write_out(miss_cmp, "missing_data_comparison.csv")
log_print(miss_cmp, "Dropped vs kept rows")
save_tests()

# =============================================================================
# 02_eda_feedback.R: extra EDA outputs requested by the professor
#   A1 variable_levels.csv  A2 histogram + Q-Q without density  A3 every EDA test
# =============================================================================
log_section("02 EDA FEEDBACK")

# ---- A1. Spread of every variable --------------------------------------------
var_types <- c(
  student_id = "Identifier", academic_year = "Nominal", survey_date = "Date", age = "Discrete",
  gender = "Nominal", grade_level = "Discrete", school_type = "Nominal", residence_type = "Nominal",
  family_size = "Discrete", num_siblings = "Discrete", single_parent_household = "Binary",
  family_income_bracket = "Ordinal", annual_family_income_inr = "Continuous",
  father_education_level = "Ordinal", mother_education_level = "Ordinal",
  father_occupation = "Nominal", mother_occupation = "Nominal", has_internet_access = "Binary",
  has_computer_or_laptop = "Binary", distance_to_school_km = "Continuous", scholarship_status = "Nominal",
  extra_tutoring = "Binary", parental_involvement_score = "Ordinal (1 to 5)",
  study_hours_per_week = "Continuous", attendance_rate_pct = "Continuous",
  previous_year_grade_pct = "Continuous", final_grade_pct = "Continuous (response)",
  grade_class = "Ordinal (derived from response)", at_risk_flag = "Binary (derived from response)")
fmt_n <- function(x) format(x, big.mark = ",", trim = TRUE)
variable_levels <- do.call(rbind, lapply(names(var_types), function(v) {
  x <- df[[v]]; nm <- sum(is.na(x))
  if (is.factor(x) || v == "parental_involvement_score") {
    tab <- table(x); pct <- 100 * tab / sum(tab)
    lv <- paste(names(tab), collapse = "; ")
    counts <- paste(sprintf("%s %s (%.1f%%)", names(tab), fmt_n(as.vector(tab)), pct), collapse = "; ")
  } else if (v == "student_id") {
    lv <- sprintf("%s unique IDs", fmt_n(length(unique(x)))); counts <- ""
  } else {
    q <- if (inherits(x, "Date")) format(c(min(x, na.rm = TRUE), median(x, na.rm = TRUE), max(x, na.rm = TRUE)))
         else signif(c(min(x, na.rm = TRUE), median(x, na.rm = TRUE), max(x, na.rm = TRUE)), 6)
    lv <- sprintf("min %s; median %s; max %s", q[1], q[2], q[3])
    counts <- if (!inherits(x, "Date") && length(unique(na.omit(x))) <= 15) {
      tab <- table(x); paste(sprintf("%s: %s (%.1f%%)", names(tab), fmt_n(as.vector(tab)), 100 * tab / sum(tab)), collapse = "; ")
    } else ""
  }
  data.frame(variable = v, type = var_types[[v]], n_missing = nm, levels_or_range = lv, level_counts = counts)
}))
write_out(variable_levels, "variable_levels.csv")
log_print(variable_levels[, 1:4], "Variable levels and ranges (counts in variable_levels.csv)")

# ---- A2. Final grade: count histogram and Q-Q plot, no density curve -----------
p_hist <- ggplot(df, aes(final_grade_pct)) +
  geom_histogram(binwidth = 2.5, boundary = 0, fill = col_main, colour = "white") +
  labs(title = "Histogram of final grade", x = "Final grade (%)", y = "Number of students")
p_qq <- ggplot(df, aes(sample = final_grade_pct)) +
  stat_qq(size = 0.6, alpha = 0.4) + stat_qq_line(colour = col_line, linewidth = 0.7) +
  labs(title = "Normal Q-Q plot of final grade", x = "Theoretical quantiles", y = "Sample quantiles")
save_fig(p_hist + p_qq, "eda2_fig02_hist_qq_final_grade", 6.5, 2.9)

# ---- A3. Every hypothesis test in eda.R, with H0/H1 written out ---------------
eda_tests <- data.frame()
add_eda <- function(test_name, variables, H0, H1, statistic_name, statistic, df_, p, es_name, es, family = FALSE) {
  eda_tests <<- rbind(eda_tests, data.frame(
    test_id = sprintf("EDA%02d", nrow(eda_tests) + 1), test_name = test_name, variables = variables,
    H0 = H0, H1 = H1, statistic_name = statistic_name, statistic = signif(unname(statistic), 5),
    df = paste(round(df_, 2), collapse = ", "), p_value = unname(p), effect_size_name = es_name,
    effect_size = signif(es, 4), in_eda_holm_family = family))
}
cramers_v <- function(cs, tab) sqrt(unname(cs$statistic) / (sum(tab) * (min(dim(tab)) - 1)))
nice <- function(v) gsub("_", " ", v)

# Shapiro-Wilk exactly as eda.R section 2.2 (seed 1, 5,000 sampled grades)
set.seed(1)
sw <- shapiro.test(sample(df$final_grade_pct, min(5000, nrow(df))))
add_eda("Shapiro-Wilk normality test (5,000 sampled rows)", "final_grade_pct",
        "H0: final grades come from a normal distribution", "H1: final grades are not normally distributed",
        "W", sw$statistic, NA, sw$p.value, "", NA)

# One-way ANOVA on every grouping factor (eda.R section 2.6)
group_vars <- c("academic_year", "gender", "school_type", "residence_type", "family_income_bracket",
                "father_education_level", "mother_education_level", "father_occupation", "mother_occupation",
                "scholarship_status", "single_parent_household", "has_internet_access",
                "has_computer_or_laptop", "extra_tutoring")
for (v in group_vars) {
  d <- df[!is.na(df[[v]]), ]
  s <- summary(aov(d$final_grade_pct ~ d[[v]]))[[1]]
  add_eda("One-way ANOVA", paste("final_grade_pct by", v),
          paste0("H0: mean final grade is the same at every level of ", nice(v)),
          paste0("H1: mean final grade differs for at least one level of ", nice(v)),
          "F", s[1, "F value"], s[, "Df"], s[1, "Pr(>F)"], "eta squared", s[1, "Sum Sq"] / sum(s[, "Sum Sq"]),
          family = (v == "family_income_bracket"))
}

# Welch t-tests on the binary factors (eda.R section 2.6)
for (v in c("has_internet_access", "has_computer_or_laptop", "extra_tutoring", "single_parent_household")) {
  d <- df[!is.na(df[[v]]), ]
  yes <- d$final_grade_pct[d[[v]] == "Yes"]; no <- d$final_grade_pct[d[[v]] == "No"]
  tt <- t.test(yes, no)
  sp <- sqrt(((length(yes) - 1) * var(yes) + (length(no) - 1) * var(no)) / (length(yes) + length(no) - 2))
  add_eda("Welch two-sample t-test", paste("final_grade_pct by", v),
          paste0("H0: mean final grade is the same for students with and without ", nice(v)),
          paste0("H1: mean final grade differs between students with and without ", nice(v)),
          "t", tt$statistic, tt$parameter, tt$p.value, "Cohen's d", (mean(yes) - mean(no)) / sp,
          family = (v == "has_internet_access"))
}

# Chi-square tests of independence (eda.R sections 2.7 and 2.10)
chi_pairs <- list(c("family_income_bracket", "grade_class"), c("family_income_bracket", "at_risk_flag"),
                  c("family_income_bracket", "school_type"))
for (pr in chi_pairs) {
  tab <- table(df[[pr[1]]], df[[pr[2]]])
  cs <- suppressWarnings(chisq.test(tab))
  add_eda("Pearson chi-square test of independence", paste(pr, collapse = " x "),
          paste0("H0: ", nice(pr[1]), " and ", nice(pr[2]), " are independent"),
          paste0("H1: ", nice(pr[1]), " and ", nice(pr[2]), " are associated"),
          "X-squared", cs$statistic, cs$parameter, cs$p.value, "Cramer's V", cramers_v(cs, tab),
          family = pr[2] %in% c("at_risk_flag", "school_type"))
}

# Holm: eda.R section 2.10 adjusts H1-H4 (income ANOVA, internet t-test,
# income x school type and income x at-risk chi-square) as one family
eda_tests$p_holm <- NA
fam <- eda_tests$in_eda_holm_family
eda_tests$p_holm[fam] <- p.adjust(eda_tests$p_value[fam], method = "holm")
eda_tests$p_holm_all <- p.adjust(eda_tests$p_value, method = "holm")
eda_tests$decision_5pct <- ifelse(eda_tests$p_value < 0.05, "Reject H0", "Do not reject H0")
eda_tests <- eda_tests[, c("test_id", "test_name", "variables", "H0", "H1", "statistic_name", "statistic",
                           "df", "p_value", "p_holm", "effect_size_name", "effect_size", "decision_5pct",
                           "p_holm_all", "in_eda_holm_family")]
write_out(eda_tests, "eda_hypothesis_tests.csv")
log_print(eda_tests[, c("test_id", "variables", "statistic_name", "statistic", "df", "p_value", "p_holm", "effect_size")],
          "Hypothesis tests from eda.R")
set.seed(2026)

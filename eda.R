# =============================================================================
# Exploratory data analysis: student grades and socio-economic status
# Data: student_grade_ses_dataset.csv
# Packages: dplyr, ggplot2, patchwork (base R for everything else)
#
# Run:  Rscript eda.R
# Tables and test results print to the console. The 16 figures are saved to
# ./eda_output/ with the same numbers as in the notebook (eda.Rmd / eda.html).
# Figures 2, 4, 7, 9 and 14 are the report figures and are saved at their printed size.
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
  library(patchwork)
})

out_dir <- "eda_output"
dir.create(out_dir, showWarnings = FALSE)
# Clear figures from earlier runs so the folder always matches this script
unlink(list.files(out_dir, pattern = "\\.png$", full.names = TRUE))
theme_set(theme_minimal(base_size = 12))
# Figures 2, 4, 7, 9 and 14 are also used in the report, so they are drawn at their
# printed size (inches) with a smaller font that stays readable on an A4 page
print_theme <- theme_minimal(base_size = 10) +
  theme(plot.title = element_text(size = 10, face = "bold"),
        strip.text = element_text(size = 9.5, face = "bold"),
        axis.text = element_text(size = 8.5),
        panel.grid.minor = element_blank())

save_plot <- function(p, name, w = 8, h = 4.5) {
  ggsave(file.path(out_dir, paste0(name, ".png")), p, width = w, height = h, dpi = 120)
}
section <- function(title) cat("\n", strrep("=", 70), "\n ", title, "\n", strrep("=", 70), "\n", sep = "")
show <- function(x) print(as.data.frame(x), row.names = FALSE)
save_print <- function(p, name, size) {   # size = c(width, height) in inches as printed
  ggsave(file.path(out_dir, paste0(name, ".png")), p, width = size[1], height = size[2], dpi = 300, bg = "white")
}

# =============================================================================
# 1. DATA DESCRIPTION
# =============================================================================

# ---- 1.1 Loading the data ---------------------------------------------------
section("1.1 LOADING THE DATA")
raw <- read.csv("student_grade_ses_dataset.csv",
                na.strings = c("", "NA"), stringsAsFactors = FALSE)
cat("Rows:", nrow(raw), " Columns:", ncol(raw), "\n")

# ---- 1.2 Variables ----------------------------------------------------------
section("1.2 VARIABLES")
var_table <- data.frame(
  variable = c("final_grade_pct", "previous_year_grade_pct", "attendance_rate_pct",
               "study_hours_per_week", "annual_family_income_inr", "distance_to_school_km",
               "age", "grade_level", "family_size", "num_siblings", "parental_involvement_score",
               "family_income_bracket", "father_education_level", "mother_education_level",
               "gender", "school_type", "residence_type", "father_occupation", "mother_occupation",
               "scholarship_status", "academic_year",
               "single_parent_household", "has_internet_access", "has_computer_or_laptop",
               "extra_tutoring",
               "grade_class", "at_risk_flag", "student_id", "survey_date"),
  type = c(rep("Continuous", 6), rep("Discrete (count / integer)", 4), "Ordinal (1 to 5)",
           "Ordinal (5 levels)", "Ordinal (7 levels)", "Ordinal (7 levels)",
           "Nominal (3 levels)", "Nominal (3 levels)", "Nominal (3 levels)",
           "Nominal (7 levels)", "Nominal (8 levels)", "Nominal (3 levels)", "Nominal (4 levels)",
           rep("Binary (0/1)", 4),
           "Ordinal (A to F)", "Binary (0/1)", "Identifier", "Date"),
  role = c("Response", rep("Candidate predictor", 24),
           "Derived from response", "Derived from response", "Not used", "Not used")
)
show(var_table)

# ---- 1.3 Missing values (Figure 1) -----------------------------------------
section("1.3 MISSING VALUES")
missing <- data.frame(
  variable  = names(raw),
  n_missing = colSums(is.na(raw)),
  pct       = round(100 * colMeans(is.na(raw)), 2)
) %>% filter(n_missing > 0) %>% arrange(desc(n_missing))
show(missing)
cat("\nComplete cases:", sum(complete.cases(raw)), "of", nrow(raw),
    sprintf("(%.1f%%)\n", 100 * mean(complete.cases(raw))))

p <- ggplot(missing, aes(reorder(variable, pct), pct)) +
  geom_col(fill = "steelblue") + coord_flip() +
  labs(title = "Missing values (%)", x = NULL, y = "% missing")
save_plot(p, "fig01_missing_values")

# ---- 1.4 Duplicates and range checks ---------------------------------------
section("1.4 DUPLICATES AND RANGE CHECKS")
print(c(fully_duplicated_rows = sum(duplicated(raw)),
        duplicated_student_ids = sum(duplicated(raw$student_id))))
df <- distinct(raw)
cat("Rows after removing exact duplicates:", nrow(df), "\n\n")

show(data.frame(check = c(
  "attendance outside 0-100", "final grade outside 0-100", "previous grade outside 0-100",
  "negative income", "negative distance", "siblings >= family size", "study hours > 168/week"),
  n = c(
  sum(df$attendance_rate_pct < 0 | df$attendance_rate_pct > 100, na.rm = TRUE),
  sum(df$final_grade_pct < 0 | df$final_grade_pct > 100, na.rm = TRUE),
  sum(df$previous_year_grade_pct < 0 | df$previous_year_grade_pct > 100, na.rm = TRUE),
  sum(df$annual_family_income_inr < 0, na.rm = TRUE),
  sum(df$distance_to_school_km < 0, na.rm = TRUE),
  sum(df$num_siblings >= df$family_size, na.rm = TRUE),
  sum(df$study_hours_per_week > 168, na.rm = TRUE))))

# ---- 1.5 Type conversion ----------------------------------------------------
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

num_vars <- c("age", "grade_level", "family_size", "num_siblings", "annual_family_income_inr",
              "distance_to_school_km", "parental_involvement_score", "study_hours_per_week",
              "attendance_rate_pct", "previous_year_grade_pct", "final_grade_pct", "grade_change")
cat_vars <- names(df)[sapply(df, is.factor)]
group_vars <- setdiff(cat_vars, c("grade_class", "at_risk_flag"))

# =============================================================================
# 2. EXPLORATORY ANALYSIS
# =============================================================================

# ---- 2.1 Summary statistics -------------------------------------------------
section("2.1 SUMMARY STATISTICS")
num_summary <- do.call(rbind, lapply(num_vars, function(v) {
  x <- df[[v]]
  q <- quantile(x, c(.25, .5, .75), na.rm = TRUE)
  iqr <- q[3] - q[1]
  data.frame(
    variable = v, n = sum(!is.na(x)),
    mean = mean(x, na.rm = TRUE), sd = sd(x, na.rm = TRUE), variance = var(x, na.rm = TRUE),
    min = min(x, na.rm = TRUE), q1 = q[1], median = q[2], q3 = q[3], max = max(x, na.rm = TRUE),
    skew = mean((x - mean(x, na.rm = TRUE))^3, na.rm = TRUE) / sd(x, na.rm = TRUE)^3,
    outliers_iqr = sum(x < q[1] - 1.5 * iqr | x > q[3] + 1.5 * iqr, na.rm = TRUE),
    row.names = NULL
  )
}))
num_summary[, -1] <- signif(num_summary[, -1], 4)
show(num_summary)

# ---- 2.2 The response variable (Figure 2) ----------------------------------
section("2.2 THE RESPONSE VARIABLE")
set.seed(1)
print(shapiro.test(sample(df$final_grade_pct, min(5000, nrow(df)))))
p_hist <- ggplot(df, aes(final_grade_pct)) +
  geom_histogram(aes(y = after_stat(density)), bins = 40,
                 fill = "steelblue", colour = "white", alpha = 0.8) +
  geom_density(colour = "firebrick", linewidth = 0.7) +
  labs(title = "Distribution of the final grade", x = "Final grade (%)", y = "Density")
p_qq <- ggplot(df, aes(sample = final_grade_pct)) +
  stat_qq(size = 0.6, alpha = 0.4) +
  stat_qq_line(colour = "firebrick", linewidth = 0.7) +
  labs(title = "Normal Q-Q plot of the final grade",
       x = "Theoretical quantiles", y = "Final grade (%)")
p <- (p_hist + p_qq) & print_theme
save_print(p, "fig02_qq_final_grade", c(6.3, 2.7))

# ---- 2.3 Distributions of the numeric variables (Figures 3-4) --------------
# Integer variables with few distinct values (age, family size, scores) get one bar
# per value and no density curve; the rest get 40 bins and a kernel density curve
is_discrete <- function(x) {
  x <- x[!is.na(x)]
  all(x == round(x)) && length(unique(x)) <= 30
}
hist_binwidth <- function(x) {
  if (is_discrete(x)) 1 else diff(range(x, na.rm = TRUE)) / 40
}
long_num <- stack(df[, num_vars])
p <- ggplot(long_num, aes(values)) +
  geom_histogram(aes(y = after_stat(density)), binwidth = hist_binwidth,
                 fill = "steelblue", colour = "white", alpha = 0.7, na.rm = TRUE) +
  geom_density(data = subset(long_num, !ind %in% num_vars[sapply(df[num_vars], is_discrete)]),
               colour = "firebrick", linewidth = 0.7, na.rm = TRUE) +
  facet_wrap(~ ind, scales = "free", ncol = 3) +
  scale_x_continuous(labels = scales::label_number(scale_cut = scales::cut_short_scale())) +
  labs(title = "Distributions of numeric variables",
       subtitle = "Bars: histogram on the density scale. Red line: kernel density estimate (continuous variables only).",
       x = NULL, y = "Density")
save_plot(p, "fig03_numeric_distributions", h = 9)

inc_long <- data.frame(
  scale = rep(c("Annual family income (INR lakh)", "Annual family income (log10 INR)"),
              each = nrow(df)),
  value = c(df$annual_family_income_inr / 1e5, log10(df$annual_family_income_inr)))
inc_long$scale <- factor(inc_long$scale, levels = unique(inc_long$scale))
p <- ggplot(inc_long[!is.na(inc_long$value), ], aes(value)) +
  geom_histogram(aes(y = after_stat(density)), bins = 40,
                 fill = "darkorange", colour = "white", alpha = 0.8) +
  geom_density(colour = "firebrick", linewidth = 0.6) +
  facet_wrap(~ scale, scales = "free", ncol = 2) +
  labs(x = NULL, y = "Density") +
  print_theme
save_print(p, "fig04_income_log", c(6.3, 2.4))
cat("Correlation of final grade with log10(income):",
    round(cor(log10(df$annual_family_income_inr), df$final_grade_pct, use = "complete.obs"), 3),
    " with income in rupees:",
    round(cor(df$annual_family_income_inr, df$final_grade_pct, use = "complete.obs"), 3), "\n")

# ---- 2.4 Categorical variables (Figure 5) ----------------------------------
section("2.4 CATEGORICAL VARIABLES")
for (v in cat_vars) {
  tab <- table(df[[v]], useNA = "ifany")
  cat("\n--", v, "--\n")
  print(cbind(n = tab, pct = round(100 * prop.table(tab), 1)))
}
long_cat <- do.call(rbind, lapply(setdiff(cat_vars, c("father_occupation", "mother_occupation")),
  function(v) data.frame(variable = v, level = as.character(df[[v]]))))
long_cat$level[is.na(long_cat$level)] <- "(missing)"
p <- ggplot(long_cat, aes(level)) +
  geom_bar(fill = "seagreen") + coord_flip() +
  facet_wrap(~ variable, scales = "free", ncol = 3) +
  labs(title = "Frequencies of categorical variables", x = NULL, y = "Count")
save_plot(p, "fig05_categorical_frequencies", h = 14)

# ---- 2.5 Relationships among the numeric variables (Figures 6-8) -----------
section("2.5 CORRELATIONS")
cor_mat <- cor(df[, num_vars], use = "pairwise.complete.obs")
cat("Correlation with final_grade_pct:\n")
print(round(sort(cor_mat[, "final_grade_pct"], decreasing = TRUE), 3))

cor_long <- as.data.frame(as.table(cor_mat))
p <- ggplot(cor_long, aes(Var1, Var2, fill = Freq)) +
  geom_tile() + geom_text(aes(label = round(Freq, 2)), size = 2.8) +
  scale_fill_gradient2(low = "#b2182b", mid = "white", high = "#2166ac", limits = c(-1, 1)) +
  labs(title = "Correlation matrix (Pearson)", x = NULL, y = NULL, fill = "r") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
save_plot(p, "fig06_correlation_heatmap", w = 10, h = 8)

# Scatterplot matrix built with ggplot2 only
spm_vars <- c("final_grade_pct", "previous_year_grade_pct", "log10_income",
              "study_hours_per_week", "attendance_rate_pct", "parental_involvement_score")
spm_df <- df %>%
  mutate(log10_income = log10(annual_family_income_inr)) %>%
  select(all_of(spm_vars)) %>%
  na.omit()
set.seed(42)
spm_df <- spm_df[sample(nrow(spm_df), 2000), ]   # sample so the points stay readable

# Parental involvement is sampled with the others but not drawn: it barely relates to the final grade
show_vars <- spm_vars[1:5]
spm_labels <- c(final_grade_pct = "Final\ngrade", previous_year_grade_pct = "Previous-year\ngrade",
                log10_income = "Income\n(log10)", study_hours_per_week = "Study\nhours",
                attendance_rate_pct = "Attendance")
lv <- unname(spm_labels[show_vars])

# Every ordered pair of variables, one panel each
pairs_long <- do.call(rbind, lapply(show_vars, function(xv) do.call(rbind, lapply(show_vars, function(yv)
  data.frame(xvar = spm_labels[[xv]], yvar = spm_labels[[yv]], x = spm_df[[xv]], y = spm_df[[yv]])))))
pairs_long$xvar <- factor(pairs_long$xvar, levels = lv)
pairs_long$yvar <- factor(pairs_long$yvar, levels = lv)
off_diag <- subset(pairs_long, xvar != yvar)

# Diagonal: each variable's density, rescaled to fit that panel's y range
diag_df <- do.call(rbind, lapply(show_vars, function(v) {
  d <- density(spm_df[[v]])
  r <- range(spm_df[[v]])
  keep <- d$x >= r[1] & d$x <= r[2]
  data.frame(xvar = spm_labels[[v]], yvar = spm_labels[[v]], x = d$x[keep], ymin = r[1],
             y = r[1] + (d$y[keep] / max(d$y)) * diff(r))
}))
diag_df$xvar <- factor(diag_df$xvar, levels = lv)
diag_df$yvar <- factor(diag_df$yvar, levels = lv)

# Pearson r for each pair, printed in the corner of its panel
r_df <- do.call(rbind, lapply(show_vars, function(xv) do.call(rbind, lapply(setdiff(show_vars, xv), function(yv)
  data.frame(xvar = spm_labels[[xv]], yvar = spm_labels[[yv]], x = -Inf, y = Inf,
             label = sprintf("r = %.2f", cor(spm_df[[xv]], spm_df[[yv]])))))))
r_df$xvar <- factor(r_df$xvar, levels = lv)
r_df$yvar <- factor(r_df$yvar, levels = lv)

p <- ggplot() +
  geom_point(data = off_diag, aes(x, y), alpha = 0.12, size = 0.3) +
  geom_smooth(data = off_diag, aes(x, y), method = "lm", formula = y ~ x,
              se = FALSE, colour = "red", linewidth = 0.6) +
  geom_ribbon(data = diag_df, aes(x, ymin = ymin, ymax = y), fill = "steelblue", alpha = 0.5) +
  geom_label(data = r_df, aes(x, y, label = label), hjust = -0.05, vjust = 1.15,
             size = 3, colour = "grey10", fill = "white", alpha = 0.85, label.size = 0) +
  facet_grid(yvar ~ xvar, scales = "free", switch = "both") +
  scale_x_continuous(breaks = scales::breaks_pretty(n = 3)) +
  scale_y_continuous(breaks = scales::breaks_pretty(n = 3)) +
  labs(x = NULL, y = NULL) +
  print_theme +
  theme(strip.placement = "outside", axis.text = element_text(size = 7.5),
        panel.spacing = unit(1, "lines"),
        strip.text = element_text(size = 9, face = "bold"),
        strip.text.y.left = element_text(angle = 0, hjust = 1))
save_print(p, "fig07_scatterplot_matrix", c(6.3, 3.9))
cat("\nCorrelations in the 2,000-row scatterplot-matrix sample:\n")
print(round(cor(spm_df), 2))

pred_vars <- setdiff(num_vars, c("final_grade_pct", "grade_change"))
sc <- do.call(rbind, lapply(pred_vars, function(v) {
  x <- df[[v]]
  if (v == "annual_family_income_inr") { x <- log10(x); v <- "log10(annual_family_income_inr)" }
  data.frame(variable = v, x = x, y = df$final_grade_pct)
}))
p <- ggplot(na.omit(sc), aes(x, y)) +
  geom_point(alpha = 0.08, size = 0.5) +
  geom_smooth(method = "lm", colour = "red", formula = y ~ x) +
  facet_wrap(~ variable, scales = "free_x", ncol = 3) +
  labs(title = "Final grade against each numeric predictor", x = NULL, y = "Final grade (%)")
save_plot(p, "fig08_scatter_vs_final_grade", h = 10)

# ---- 2.6 Final grade across groups (Figures 9-10) --------------------------
section("2.6 FINAL GRADE ACROSS GROUPS")
anova_res <- do.call(rbind, lapply(group_vars, function(v) {
  d <- df[!is.na(df[[v]]), ]
  s <- summary(aov(d$final_grade_pct ~ d[[v]]))[[1]]
  data.frame(variable = v, levels = nlevels(droplevels(d[[v]])),
             F = round(s[1, "F value"], 2), p_value = signif(s[1, "Pr(>F)"], 3),
             eta_sq = round(s[1, "Sum Sq"] / sum(s[, "Sum Sq"]), 4))
}))
anova_res <- anova_res %>% arrange(desc(eta_sq))
cat("One-way ANOVA of final_grade_pct on each factor (sorted by effect size):\n")
show(anova_res)

violin_plot <- function(vars, ncol) {
  long <- do.call(rbind, lapply(vars, function(v) {
    d <- df[!is.na(df[[v]]), ]
    data.frame(variable = v, level = as.character(d[[v]]), grade = d$final_grade_pct)
  }))
  long$level <- factor(long$level, levels = unique(unlist(lapply(vars, function(v) levels(df[[v]])))))
  long$variable <- factor(long$variable, levels = vars)
  ggplot(long, aes(grade, level)) +
    geom_violin(fill = "steelblue", alpha = 0.35, colour = NA, scale = "width") +
    geom_boxplot(width = 0.25, outlier.alpha = 0.15, outlier.size = 0.5, fill = "white") +
    facet_wrap(~ variable, scales = "free_y", ncol = ncol) +
    labs(x = "Final grade (%)", y = NULL)
}
# The four factors with the largest effect sizes, with readable panel titles
top4 <- head(anova_res$variable, 4)
viol_labels <- c(family_income_bracket = "Family income bracket",
                 father_education_level = "Father's education",
                 mother_education_level = "Mother's education",
                 has_internet_access = "Internet access at home")
long <- do.call(rbind, lapply(top4, function(v) {
  d <- df[!is.na(df[[v]]), ]
  data.frame(variable = viol_labels[[v]], level = as.character(d[[v]]), grade = d$final_grade_pct)
}))
long$level <- factor(long$level, levels = unique(unlist(lapply(top4, function(v) levels(df[[v]])))))
long$variable <- factor(long$variable, levels = unname(viol_labels[top4]))
p <- ggplot(long, aes(grade, level)) +
  geom_violin(fill = "steelblue", alpha = 0.35, colour = NA, scale = "width") +
  geom_boxplot(width = 0.3, outlier.alpha = 0.15, outlier.size = 0.4, fill = "white") +
  facet_wrap(~ variable, scales = "free_y", ncol = 2) +
  labs(x = "Final grade (%)", y = NULL) +
  print_theme
save_print(p, "fig09_violins_strongest_factors", c(6.3, 3.6))

p <- violin_plot(c("gender", "school_type", "academic_year"), ncol = 3) +
  labs(title = "Factors with no detectable effect")
save_plot(p, "fig10_violins_no_effect", h = 3.5)

cat("\nWelch t-tests for the binary factors (Cohen's d uses the pooled SD):\n")
bin_vars <- c("has_internet_access", "has_computer_or_laptop", "extra_tutoring", "single_parent_household")
show(do.call(rbind, lapply(bin_vars, function(v) {
  d <- df[!is.na(df[[v]]), ]
  yes <- d$final_grade_pct[d[[v]] == "Yes"]; no <- d$final_grade_pct[d[[v]] == "No"]
  tt <- t.test(yes, no)
  sp <- sqrt(((length(yes) - 1) * var(yes) + (length(no) - 1) * var(no)) / (length(yes) + length(no) - 2))
  data.frame(variable = v, mean_yes = round(mean(yes), 2), mean_no = round(mean(no), 2),
             difference = round(mean(yes) - mean(no), 2), t = round(unname(tt$statistic), 2),
             p_value = signif(tt$p.value, 3), cohens_d = round((mean(yes) - mean(no)) / sp, 2))
})))

# ---- 2.7 Family background in more detail (Figures 11-15) ------------------
section("2.7 FAMILY BACKGROUND")

# Income bracket
inc <- df %>% filter(!is.na(family_income_bracket))
inc_means <- inc %>% group_by(family_income_bracket) %>%
  summarise(n = n(), mean_grade = mean(final_grade_pct), sd = sd(final_grade_pct), .groups = "drop")
cat("Final grade by income bracket:\n")
show(inc_means %>% mutate(across(c(mean_grade, sd), ~ round(.x, 2))))

p <- ggplot(inc, aes(final_grade_pct, colour = family_income_bracket)) +
  geom_density(linewidth = 0.8) +
  geom_vline(data = inc_means, aes(xintercept = mean_grade, colour = family_income_bracket),
             linetype = "dashed", show.legend = FALSE) +
  scale_colour_viridis_d(end = 0.9) +
  labs(title = "Final grade by income bracket", x = "Final grade (%)", y = "Density",
       colour = "Income bracket")
save_plot(p, "fig11_income_density")

tab <- table(df$family_income_bracket, df$grade_class)
cat("\nIncome bracket x grade class (row %):\n"); print(round(100 * prop.table(tab, 1), 1))
print(chisq.test(tab))
p <- ggplot(inc, aes(family_income_bracket, fill = grade_class)) +
  geom_bar(position = "fill") + scale_y_continuous(labels = scales::percent) +
  scale_fill_viridis_d(direction = -1) +
  labs(title = "Grade class mix by income bracket", x = NULL, y = "Share", fill = "Grade")
save_plot(p, "fig12_income_vs_grade_class")

tab <- table(df$family_income_bracket, df$at_risk_flag)
cat("\nIncome bracket x at-risk (row %):\n"); print(round(100 * prop.table(tab, 1), 1))
print(chisq.test(tab))

# Parents' education
pe <- df %>% filter(!is.na(father_education_level), !is.na(mother_education_level)) %>%
  group_by(father_education_level, mother_education_level) %>%
  summarise(mean_grade = mean(final_grade_pct), n = n(), .groups = "drop")
p <- ggplot(pe, aes(father_education_level, mother_education_level, fill = mean_grade)) +
  geom_tile() + geom_text(aes(label = round(mean_grade, 1)), size = 3) +
  scale_fill_viridis_c() +
  labs(title = "Mean final grade by parents' education", x = "Father", y = "Mother",
       fill = "Mean grade") +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))
save_plot(p, "fig13_parent_education_heatmap", w = 9, h = 6)
edu_cor <- cor(as.integer(df$father_education_level), as.integer(df$mother_education_level),
               use = "complete.obs")
cat("\nCorrelation between father's and mother's education ranks:", round(edu_cor, 3), "\n")
# Steps between adjacent education levels where the mean grade falls instead of rising
pe_mat <- xtabs(mean_grade ~ mother_education_level + father_education_level, pe)
steps <- c(diff(pe_mat), diff(t(pe_mat)))
edu_dips <- sum(steps < 0)
edu_max_dip <- max(-steps[steps < 0])
cat("Steps between adjacent education levels where the mean grade falls:", edu_dips,
    " largest fall:", round(edu_max_dip, 1), "points\n")

# Internet and computer access
cat("\nMean grade by internet x computer access:\n")
show(df %>% filter(!is.na(has_internet_access)) %>%
       group_by(has_internet_access, has_computer_or_laptop) %>%
       summarise(n = n(), mean_grade = round(mean(final_grade_pct), 2), .groups = "drop"))

# Previous grade and income together
cat("\nShare of students who improved on their previous-year grade:",
    round(mean(df$final_grade_pct > df$previous_year_grade_pct, na.rm = TRUE), 3), "\n")
p <- ggplot(inc %>% filter(!is.na(previous_year_grade_pct)),
            aes(previous_year_grade_pct, final_grade_pct, colour = family_income_bracket)) +
  geom_point(alpha = 0.1, size = 0.4) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, linewidth = 1) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
  scale_colour_viridis_d(end = 0.9) +
  labs(x = "Previous-year grade (%)", y = "Final grade (%)", colour = "Income bracket") +
  print_theme
save_print(p, "fig14_prev_vs_final_by_income", c(6.3, 2.8))

# Income and school type
p <- ggplot(df %>% filter(!is.na(annual_family_income_inr)),
            aes(annual_family_income_inr, final_grade_pct, colour = school_type)) +
  geom_point(alpha = 0.12, size = 0.6) +
  geom_smooth(method = "loess", se = FALSE, formula = y ~ x) +
  scale_x_log10(labels = scales::comma) +
  labs(title = "Final grade vs income by school type",
       x = "Annual income (INR, log)", y = "Final grade (%)", colour = "School type")
save_plot(p, "fig15_income_grade_by_school", w = 9, h = 5)

# ---- 2.8 Stability across academic years (Figure 16) -----------------------
section("2.8 STABILITY ACROSS ACADEMIC YEARS")
yr <- inc %>% group_by(academic_year, family_income_bracket) %>%
  summarise(mean = mean(final_grade_pct), se = sd(final_grade_pct) / sqrt(n()), .groups = "drop")
print(round(tapply(yr$mean, list(yr$academic_year, yr$family_income_bracket), identity), 1))
p <- ggplot(yr, aes(academic_year, mean, colour = family_income_bracket, group = family_income_bracket)) +
  geom_line(linewidth = 0.8) + geom_point() +
  geom_errorbar(aes(ymin = mean - 1.96 * se, ymax = mean + 1.96 * se), width = 0.1) +
  scale_colour_viridis_d(end = 0.9) +
  labs(title = "Mean final grade by academic year", x = "Academic year", y = "Mean final grade (%)",
       colour = "Income bracket")
save_plot(p, "fig16_year_trend")

# ---- 2.9 Consistency checks on the response --------------------------------
section("2.9 CONSISTENCY CHECKS ON THE RESPONSE")
cat("Final grade range within each grade class:\n")
show(df %>% group_by(grade_class) %>%
       summarise(n = n(), min = min(final_grade_pct), max = max(final_grade_pct), .groups = "drop"))
cat("\nAt-risk vs other students:\n")
show(df %>% group_by(at_risk_flag) %>%
       summarise(n = n(), min = min(final_grade_pct), max = max(final_grade_pct),
                 mean = round(mean(final_grade_pct), 2),
                 mean_previous_grade = round(mean(previous_year_grade_pct, na.rm = TRUE), 2),
                 median_income = median(annual_family_income_inr, na.rm = TRUE), .groups = "drop"))
cat("\nAge vs grade level:\n")
print(table(age = df$age, grade_level = df$grade_level))
cat("\nSurvey date range:", format(range(df$survey_date, na.rm = TRUE)), "\n")

# ---- 2.10 Hypothesis tests --------------------------------------------------
section("2.10 HYPOTHESIS TESTS")
# H1 ANOVA income -> grade; H2 Welch t internet -> grade;
# H3 chi-square income x school type; H4 chi-square income x at-risk. Holm-adjusted.
cramers_v <- function(ct) {
  cs <- suppressWarnings(chisq.test(ct))
  list(test = cs, v = sqrt(unname(cs$statistic) / (sum(ct) * (min(dim(ct)) - 1))))
}
h1 <- inc
a1 <- summary(aov(final_grade_pct ~ family_income_bracket, data = h1))[[1]]
h2 <- df[!is.na(df$has_internet_access), ]
y2 <- h2$final_grade_pct[h2$has_internet_access == "Yes"]; n2 <- h2$final_grade_pct[h2$has_internet_access == "No"]
t2 <- t.test(y2, n2)
sp2 <- sqrt(((length(y2) - 1) * var(y2) + (length(n2) - 1) * var(n2)) / (length(y2) + length(n2) - 2))
c3 <- cramers_v(table(inc$family_income_bracket, inc$school_type))
c4 <- cramers_v(table(inc$family_income_bracket, inc$at_risk_flag))
hyp <- data.frame(
  hypothesis = c("H1: mean final grade is equal across income brackets",
                 "H2: mean final grade is equal with and without internet access",
                 "H3: income bracket is independent of school type",
                 "H4: at-risk status is independent of income bracket"),
  test = c("One-way ANOVA", "Welch t-test", "Chi-square", "Chi-square"),
  statistic = c(sprintf("F(%d, %d) = %.1f", a1$Df[1], a1$Df[2], a1$`F value`[1]),
                sprintf("t(%.0f) = %.2f", t2$parameter, t2$statistic),
                sprintf("X2(%d) = %.1f", c3$test$parameter, c3$test$statistic),
                sprintf("X2(%d) = %.2f", c4$test$parameter, c4$test$statistic)),
  p_value = c(a1$`Pr(>F)`[1], t2$p.value, c3$test$p.value, c4$test$p.value),
  effect_size = c(sprintf("eta2 = %.3f", a1$`Sum Sq`[1] / sum(a1$`Sum Sq`)),
                  sprintf("d = %.2f", (mean(y2) - mean(n2)) / sp2),
                  sprintf("V = %.3f", c3$v), sprintf("V = %.3f", c4$v)))
hyp$p_holm <- p.adjust(hyp$p_value, method = "holm")
hyp$decision <- ifelse(hyp$p_holm < 0.05, "Reject H0", "Do not reject H0")
hyp$p_value <- format.pval(hyp$p_value, digits = 3, eps = 2e-16); hyp$p_holm <- format.pval(hyp$p_holm, digits = 3, eps = 2e-16)
print(hyp, right = FALSE)

cat("\nDone. Figures saved in:", normalizePath(out_dir), "\n")

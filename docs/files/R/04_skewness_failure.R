# =============================================================================
# 04_skewness_failure.R: where M1 fails because of skewed variables
# M2 (log10 income instead of income in lakh) is fitted here for comparison.
# =============================================================================
log_section("04 SKEWNESS AND MODEL FAILURE")
m2_terms <- gsub("income_lakh", "log10_income", m1_terms)
f_M2 <- reformulate(m2_terms, response = "final_grade_pct")
M2 <- lm(f_M2, data = model_df)
log_print(summary(M2), "M2: M1 with log10(income) in place of income")

# ---- D1. Skewness and excess kurtosis ---------------------------------------------
skew_vars <- c("final_grade_pct", "previous_year_grade_pct", "annual_family_income_inr", "log10_income",
               "study_hours_per_week", "attendance_rate_pct", "distance_to_school_km",
               "father_edu_rank", "mother_edu_rank", "parental_involvement_score", "grade_level", "family_size")
skew_table <- rbind(
  data.frame(quantity = skew_vars, kind = ifelse(skew_vars == "final_grade_pct", "response", "predictor"),
             skewness = sapply(skew_vars, function(v) skewness(model_df[[v]])),
             excess_kurtosis = sapply(skew_vars, function(v) ex_kurtosis(model_df[[v]]))),
  data.frame(quantity = c("residuals M1", "residuals M2"), kind = "residuals",
             skewness = c(skewness(resid(M1)), skewness(resid(M2))),
             excess_kurtosis = c(ex_kurtosis(resid(M1)), ex_kurtosis(resid(M2)))))
rownames(skew_table) <- NULL
write_out(skew_table, "skewness_table.csv")
log_print(skew_table, "Skewness and excess kurtosis (all complete rows)")

# ---- D2. Partial-residual plots and curvature tests -----------------------------
pr_vars <- c(income_lakh = "Income (INR lakh)", study_hours_per_week = "Study hours per week",
             distance_to_school_km = "Distance to school (km)", previous_year_grade_pct = "Previous-year grade (%)",
             attendance_rate_pct = "Attendance rate (%)")
partial_resid_df <- function(fit, vars, data) {
  do.call(rbind, lapply(names(vars), function(v) {
    b <- if (v %in% names(coef(fit))) coef(fit)[[v]] else 0
    data.frame(variable = vars[[v]], x = data[[v]], pr = resid(fit) + b * data[[v]], slope = b,
               in_model = v %in% names(coef(fit)))
  }))
}
pr1 <- partial_resid_df(M1, pr_vars, model_df)
pr1$variable <- factor(paste0(pr1$variable, ifelse(pr1$in_model, "", "*")),
                       levels = unique(paste0(pr1$variable, ifelse(pr1$in_model, "", "*"))))
lin1 <- pr1 %>% group_by(variable) %>% summarise(slope = first(slope), .groups = "drop")
p <- ggplot(pr1, aes(x, pr)) +
  geom_point(alpha = 0.08, size = 0.4) +
  geom_abline(data = lin1, aes(slope = slope, intercept = 0), colour = col_main, linewidth = 0.8) +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE, colour = col_line, linewidth = 0.8, span = 0.5) +
  facet_wrap(~ variable, scales = "free", ncol = 3) +
  labs(title = "Component + residual plots for M1",
       subtitle = "Blue: fitted linear term. Red: loess smooth. * Not in M1, so its slope is 0.",
       x = NULL, y = "Partial residual (grade points)") +
  theme(plot.subtitle = element_text(size = 9))
save_fig(p, "reg_fig01_partial_residuals_M1", 6.5, 5)

curv <- do.call(rbind, lapply(names(pr_vars), function(v) {
  base <- if (v %in% m1_terms) M1 else update(M1, as.formula(paste(". ~ . +", v)))
  big <- update(base, as.formula(paste0(". ~ . + I(", v, "^2)")))
  a <- partial_f(base, big, "D", paste("curvature (squared term) for", v),
                 paste0("H0: adding ", v, " squared to M1 does not improve the fit (the effect of ", v, " is linear)"),
                 paste0("H1: the squared term is non-zero (the effect of ", v, " is curved)"),
                 model = if (v %in% m1_terms) "M1 + x^2" else "M1 + x + x^2")
  data.frame(variable = v, in_M1 = v %in% m1_terms, F = a$F[2], p_value = a$`Pr(>F)`[2],
             coef_x2 = coef(big)[[paste0("I(", v, "^2)")]])
}))
write_out(curv, "curvature_tests.csv")
log_print(curv, "Curvature tests")

# ---- D3. Leverage and influence ------------------------------------------------------
infl_stats <- function(fit, data) {
  p <- length(coef(fit)); n <- nobs(fit)
  data.frame(row_id = data$row_id, hat = hatvalues(fit), cook = cooks.distance(fit), rstud = rstudent(fit),
             high_lev = hatvalues(fit) > 2 * p / n, high_cook = cooks.distance(fit) > 4 / n,
             big_rstud = abs(rstudent(fit)) > 3)
}
inf1 <- infl_stats(M1, model_df)
q <- function(v, pr) model_df[[v]] >= quantile(model_df[[v]], pr)
tails <- list(top1_income = q("income_lakh", 0.99), top5_income = q("income_lakh", 0.95),
              top1_study = q("study_hours_per_week", 0.99), top5_study = q("study_hours_per_week", 0.95),
              top1_distance = q("distance_to_school_km", 0.99), top5_distance = q("distance_to_school_km", 0.95),
              f_grade = model_df$final_grade_pct < 40)
influence_summary <- do.call(rbind, lapply(c("high_lev", "high_cook", "big_rstud"), function(flag) {
  sel <- inf1[[flag]]
  cbind(data.frame(model = "M1", criterion = c(high_lev = "hat > 2p/n", high_cook = "Cook's D > 4/n",
                                               big_rstud = "|studentised residual| > 3")[[flag]],
                   n_flagged = sum(sel), pct_of_rows = 100 * mean(sel)),
        as.data.frame(lapply(tails, function(t) round(100 * mean(t[sel]), 1))))
}))
names(influence_summary)[5:11] <- paste0("pct_flagged_in_", names(tails))
base_rates <- cbind(data.frame(model = "M1", criterion = "all rows (base rate)",
                               n_flagged = nrow(model_df), pct_of_rows = 100),
                    as.data.frame(lapply(tails, function(t) round(100 * mean(t), 1))))
names(base_rates) <- names(influence_summary)
influence_summary <- rbind(influence_summary, base_rates)
write_out(influence_summary, "influence_summary.csv")
log_print(influence_summary, "Influence summary for M1 (thresholds: 2p/n, 4/n, |r| > 3)")

top_inf <- cbind(inf1, model_df[, c("final_grade_pct", "previous_year_grade_pct", "income_lakh",
                                    "study_hours_per_week", "attendance_rate_pct", "distance_to_school_km",
                                    "father_edu_rank", "mother_edu_rank")],
                 fitted = fitted(M1), residual = resid(M1))
top_inf <- top_inf[order(-top_inf$cook), ][1:20, ]
write_out(top_inf, "top_influential.csv")
log_print(top_inf, "20 most influential rows (Cook's distance, M1)")

# ---- D4. Residuals by decile ----------------------------------------------------------
decile_tab <- function(fit, name) {
  d <- data.frame(res = resid(fit), income = model_df$income_lakh, study = model_df$study_hours_per_week,
                  distance = model_df$distance_to_school_km, fitted = fitted(fit))
  do.call(rbind, lapply(c("income", "study", "distance", "fitted"), function(v) {
    d %>% mutate(decile = ntile(.data[[v]], 10)) %>% group_by(decile) %>%
      summarise(n = n(), x_min = min(.data[[v]]), x_max = max(.data[[v]]), mean_resid = mean(res),
                sd_resid = sd(res), rmse = sqrt(mean(res^2)), .groups = "drop") %>%
      mutate(model = name, variable = c(income = "income_lakh", study = "study_hours_per_week",
                                        distance = "distance_to_school_km", fitted = "fitted value")[[v]], .before = 1)
  }))
}
resid_deciles <- rbind(decile_tab(M1, "M1"), decile_tab(M2, "M2"))
write_out(resid_deciles, "residuals_by_decile.csv")
log_print(as.data.frame(resid_deciles), "Residuals by decile (M1 and M2)")

p <- ggplot(filter(resid_deciles, variable == "income_lakh"),
            aes(factor(decile), mean_resid, colour = model, group = model)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_errorbar(aes(ymin = mean_resid - 1.96 * sd_resid / sqrt(n), ymax = mean_resid + 1.96 * sd_resid / sqrt(n)),
                width = 0.25, position = position_dodge(0.4)) +
  geom_point(size = 2, position = position_dodge(0.4)) + geom_line(position = position_dodge(0.4)) +
  scale_colour_manual(values = c(M1 = col_line, M2 = col_main),
                      labels = c(M1 = "M1: income in lakh", M2 = "M2: log10 income")) +
  labs(title = "Mean residual by income decile", x = "Income decile (1 = lowest)",
       y = "Mean residual (grade points, 95% CI)", colour = NULL) +
  theme(legend.position = "top")
save_fig(p, "reg_fig02_residual_by_income_decile", 6.5, 3.6)

# ---- D5. Sensitivity to the top 1% of incomes ------------------------------------------
keep99 <- model_df$income_lakh < quantile(model_df$income_lakh, 0.99)
sens <- do.call(rbind, lapply(list(list("M1", M1, "income_lakh"), list("M2", M2, "log10_income")), function(z) {
  refit <- update(z[[2]], data = model_df[keep99, ])
  a <- summary(z[[2]])$coefficients[z[[3]], ]; b <- summary(refit)$coefficients[z[[3]], ]
  data.frame(model = z[[1]], income_term = z[[3]], n_all = nobs(z[[2]]), n_without_top1 = nobs(refit),
             coef_all = a[[1]], coef_without_top1 = b[[1]], coef_pct_change = 100 * (b[[1]] - a[[1]]) / a[[1]],
             t_all = a[[3]], t_without_top1 = b[[3]], t_change = b[[3]] - a[[3]])
}))
write_out(sens, "sensitivity_top_income.csv")
log_print(sens, "Income coefficient with and without the top 1% of incomes")

# ---- D6. Large negative residuals and the F-grade students ---------------------------------
fshare <- do.call(rbind, lapply(list(M1 = M1, M2 = M2), function(m) {
  big_neg <- resid(m) / sigma(m) < -3
  data.frame(n_below_minus3sd = sum(big_neg), n_f_grade = sum(big_neg & model_df$final_grade_pct < 40),
             pct_f_grade = 100 * mean(model_df$final_grade_pct[big_neg] < 40))
}))
fshare <- cbind(model = rownames(fshare), fshare, row.names = NULL)
write_out(fshare, "negative_residuals_f_grade.csv")
log_print(fshare, "Residuals below -3 residual SDs that belong to F-grade students")

# ---- D7. RESET tests ------------------------------------------------------------------------
reset_test <- function(fit, name, section) {
  r <- resettest(fit, power = 2:3, type = "fitted")
  log_print(r, paste("RESET test,", name))
  add_test(section, "Ramsey RESET test (powers 2 and 3 of fitted values)", name,
           paste0("H0: ", name, " is correctly specified (squared and cubed fitted values add nothing)"),
           paste0("H1: ", name, " omits non-linear terms (functional form is misspecified)"),
           "RESET F", r$statistic, r$parameter, r$p.value)
  r
}
reset_M1 <- reset_test(M1, "M1", "D")
reset_M2 <- reset_test(M2, "M2", "D")
save_tests()

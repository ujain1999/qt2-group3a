# =============================================================================
# 05_transformations.R: log income on x (M2) vs transforming y (Box-Cox M3, log M4)
# =============================================================================
log_section("05 TRANSFORMATIONS")

# ---- Box-Cox profile likelihood for M1 and M2 ----------------------------------------
bc_profile <- function(fit, name) {
  bc <- MASS::boxcox(fit, lambda = seq(-1, 3, by = 0.01), plotit = FALSE)
  d <- data.frame(model = name, lambda = bc$x, loglik = bc$y)
  cut <- max(d$loglik) - qchisq(0.95, 1) / 2
  ci <- range(d$lambda[d$loglik >= cut])
  list(curve = d, summary = data.frame(model = name, lambda_hat = d$lambda[which.max(d$loglik)],
                                       ci_lower = ci[1], ci_upper = ci[2], lambda1_in_ci = ci[1] <= 1 & ci[2] >= 1,
                                       loglik_max = max(d$loglik), loglik_at_1 = d$loglik[which.min(abs(d$lambda - 1))]))
}
bc1 <- bc_profile(M1, "M1"); bc2 <- bc_profile(M2, "M2")
boxcox_tab <- rbind(bc1$summary, bc2$summary)
# Likelihood-ratio test of lambda = 1 (no transformation)
boxcox_tab$LR_stat_lambda1 <- 2 * (boxcox_tab$loglik_max - boxcox_tab$loglik_at_1)
boxcox_tab$p_lambda1 <- pchisq(boxcox_tab$LR_stat_lambda1, 1, lower.tail = FALSE)
for (i in 1:2)
  add_test("E", "Box-Cox likelihood-ratio test of lambda = 1", boxcox_tab$model[i],
           paste0("H0: lambda = 1, so the final grade needs no power transformation in ", boxcox_tab$model[i]),
           "H1: lambda is not 1 (a power transformation of the final grade fits better)",
           "LR chi-square", boxcox_tab$LR_stat_lambda1[i], 1, boxcox_tab$p_lambda1[i])
write_out(boxcox_tab, "boxcox.csv")
log_print(boxcox_tab, "Box-Cox: lambda-hat and 95% CI")

bc_curve <- rbind(bc1$curve, bc2$curve)
p <- ggplot(bc_curve, aes(lambda, loglik)) +
  geom_line(colour = col_main, linewidth = 0.8) +
  geom_rect(data = boxcox_tab, aes(xmin = ci_lower, xmax = ci_upper, ymin = -Inf, ymax = Inf),
            inherit.aes = FALSE, fill = col_line, alpha = 0.15) +
  geom_vline(data = boxcox_tab, aes(xintercept = lambda_hat), colour = col_line) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  facet_wrap(~ model, scales = "free_y", labeller = as_labeller(c(M1 = "M1 (income in lakh)", M2 = "M2 (log10 income)"))) +
  labs(title = "Box-Cox profile log-likelihood for the final grade",
       subtitle = "Red line: lambda-hat. Shaded: 95% CI. Dashed: lambda = 1 (no transformation).",
       x = expression(lambda), y = "Profile log-likelihood") +
  theme(plot.subtitle = element_text(size = 9))
save_fig(p, "reg_fig03_boxcox_profile", 6.5, 3.4)

# ---- M3 (Box-Cox response) and M4 (log response) ------------------------------------------
lambda_r <- round(bc1$summary$lambda_hat * 4) / 4
bc_fwd <- function(y, l) if (l == 0) log(y) else (y^l - 1) / l
bc_inv <- function(z, l) if (l == 0) exp(z) else pmax(l * z + 1, 0)^(1 / l)
model_df$y_bc <- bc_fwd(model_df$final_grade_pct, lambda_r)
model_df$y_log <- log(model_df$final_grade_pct)
M3 <- lm(reformulate(m1_terms, response = "y_bc"), data = model_df)
M4 <- lm(reformulate(m1_terms, response = "y_log"), data = model_df)
log_line("Box-Cox lambda for M3 (lambda-hat of M1 rounded to the nearest 0.25): ", lambda_r)
log_print(summary(M3), paste0("M3: M1 with Box-Cox response, lambda = ", lambda_r))
log_print(summary(M4), "M4: M1 with log(final grade)")

# Registry: how to get each model's predictions on the percentage scale
model_specs <- list(
  M1 = list(fit = M1, inv = identity, response = "final_grade_pct (untransformed)"),
  M2 = list(fit = M2, inv = identity, response = "final_grade_pct (untransformed)"),
  M3 = list(fit = M3, inv = function(z) bc_inv(z, lambda_r), response = paste0("Box-Cox, lambda = ", lambda_r)),
  M4 = list(fit = M4, inv = exp, response = "log(final_grade_pct)"))
pred_pct <- function(spec, newdata) spec$inv(predict(spec$fit, newdata = newdata))
rmse <- function(e) sqrt(mean(e^2)); mae <- function(e) mean(abs(e))

set.seed(2026)
sw_idx <- sample(nrow(model_df), 5000)
model_comparison <- do.call(rbind, lapply(names(model_specs), function(nm) {
  fit <- model_specs[[nm]]$fit; s <- summary(fit); e <- resid(fit)
  sw <- shapiro.test(e[sw_idx]); bp <- bptest(fit)
  rs <- resettest(fit, power = 2:3, type = "fitted")
  err <- model_df$final_grade_pct - pred_pct(model_specs[[nm]], model_df)
  data.frame(model = nm, response = model_specs[[nm]]$response, n = nobs(fit), n_params = length(coef(fit)),
             r_squared = s$r.squared, adj_r_squared = s$adj.r.squared, residual_se = s$sigma,
             AIC = AIC(fit), BIC = BIC(fit), rmse_pct = rmse(err), mae_pct = mae(err),
             resid_skewness = skewness(e), resid_excess_kurtosis = ex_kurtosis(e),
             shapiro_W = unname(sw$statistic), shapiro_p = sw$p.value,
             bp_stat = unname(bp$statistic), bp_p = bp$p.value, reset_p = rs$p.value,
             n_abs_rstudent_gt3 = sum(abs(rstudent(fit)) > 3), max_cooks_d = max(cooks.distance(fit)))
}))
write_out(model_comparison, "model_comparison.csv")
log_print(model_comparison, "Model comparison (AIC, BIC and R-squared comparable only within the same response: M1 vs M2)")
for (nm in c("M3", "M4")) {
  r <- model_comparison[model_comparison$model == nm, ]
  add_test("E", "Breusch-Pagan test", nm, paste0("H0: the error variance of ", nm, " is constant"),
           paste0("H1: the error variance of ", nm, " depends on the predictors"),
           "BP chi-square", r$bp_stat, length(coef(model_specs[[nm]]$fit)) - 1, r$bp_p)
  add_test("E", "Shapiro-Wilk test on 5,000 sampled residuals", nm,
           paste0("H0: the residuals of ", nm, " are normally distributed"),
           paste0("H1: the residuals of ", nm, " are not normally distributed"), "W", r$shapiro_W, NA, r$shapiro_p)
  reset_test(model_specs[[nm]]$fit, nm, "E")
}
for (nm in c("M1", "M2")) {
  r <- model_comparison[model_comparison$model == nm, ]
  add_test("E", "Breusch-Pagan test", nm, paste0("H0: the error variance of ", nm, " is constant"),
           paste0("H1: the error variance of ", nm, " depends on the predictors"),
           "BP chi-square", r$bp_stat, length(coef(model_specs[[nm]]$fit)) - 1, r$bp_p)
  add_test("E", "Shapiro-Wilk test on 5,000 sampled residuals", nm,
           paste0("H0: the residuals of ", nm, " are normally distributed"),
           paste0("H1: the residuals of ", nm, " are not normally distributed"), "W", r$shapiro_W, NA, r$shapiro_p)
}

# Add M3 and M4 residuals to the skewness table
skew_table <- rbind(skew_table, data.frame(quantity = c("residuals M3", "residuals M4"), kind = "residuals",
  skewness = c(skewness(resid(M3)), skewness(resid(M4))),
  excess_kurtosis = c(ex_kurtosis(resid(M3)), ex_kurtosis(resid(M4)))))
write_out(skew_table, "skewness_table.csv")

# ---- Figures: residual Q-Q by model; income partial residuals raw vs log ---------------------
qq_df <- do.call(rbind, lapply(names(model_specs), function(nm)
  data.frame(model = paste0(nm, ": ", model_specs[[nm]]$response), r = rstandard(model_specs[[nm]]$fit))))
p <- ggplot(qq_df, aes(sample = r)) +
  stat_qq(size = 0.4, alpha = 0.3) + stat_qq_line(colour = col_line) +
  facet_wrap(~ model, ncol = 2) +
  labs(title = "Normal Q-Q plots of standardised residuals", x = "Theoretical quantiles", y = "Standardised residual")
save_fig(p, "reg_fig04_residual_qq_by_model", 6.5, 5.2)

pr_inc <- rbind(
  data.frame(model = "M1: income in lakh (linear)", x = model_df$income_lakh,
             pr = resid(M1) + coef(M1)[["income_lakh"]] * model_df$income_lakh, slope = coef(M1)[["income_lakh"]]),
  data.frame(model = "M2: log10 income", x = model_df$log10_income,
             pr = resid(M2) + coef(M2)[["log10_income"]] * model_df$log10_income, slope = coef(M2)[["log10_income"]]))
lines_inc <- pr_inc %>% group_by(model) %>% summarise(slope = first(slope), .groups = "drop")
p <- ggplot(pr_inc, aes(x, pr)) +
  geom_point(alpha = 0.08, size = 0.4) +
  geom_abline(data = lines_inc, aes(slope = slope, intercept = 0), colour = col_main, linewidth = 0.8) +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE, colour = col_line, linewidth = 0.8, span = 0.5) +
  facet_wrap(~ model, scales = "free_x") +
  labs(title = "Income component + residual plots: M1 vs M2",
       x = "Income (left: INR lakh; right: log10 INR)", y = "Partial residual (grade points)")
save_fig(p, "reg_fig05_partial_residual_income_raw_vs_log", 6.5, 3.4)
save_tests()

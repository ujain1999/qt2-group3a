# =============================================================================
# 06_diagnostics.R: choose M_final, check its assumptions, robust SEs, figures
# =============================================================================
log_section("06 FINAL MODEL AND DIAGNOSTICS")

# Choice rule. M1 and M2 share the response, so compare them by AIC; the
# lower-AIC one is the candidate. A transformed-y model (M3, M4) replaces it
# only if it also has a lower RMSE on the percentage scale.
mc <- model_comparison
same_y <- mc[mc$model %in% c("M1", "M2"), ]
cand <- same_y$model[which.min(same_y$AIC)]
alt <- mc[mc$model %in% c("M3", "M4"), ]
alt <- alt[alt$rmse_pct < mc$rmse_pct[mc$model == cand], ]
final_name <- if (nrow(alt) > 0) alt$model[which.min(alt$rmse_pct)] else cand
M_final <- model_specs[[final_name]]$fit
final_reason <- sprintf(paste0(
  "%s chosen. Among models with the untransformed response, %s has the lower AIC (%.1f vs %.1f). ",
  "Neither transformed-response model beats its RMSE on the percentage scale (%s %.3f; M3 %.3f; M4 %.3f)."),
  final_name, cand, min(same_y$AIC), max(same_y$AIC), cand, mc$rmse_pct[mc$model == cand],
  mc$rmse_pct[mc$model == "M3"], mc$rmse_pct[mc$model == "M4"])
log_line(final_reason)
log_print(summary(M_final), paste("M_final =", final_name))
overall_f(M_final, "M_final", "F")
coef_final <- coef_table(M_final, "M_final", "F")
write_out(coef_final, "coef_final.csv")

# ---- Assumption tests ------------------------------------------------------------------
bp_f <- bptest(M_final)
add_test("F", "Breusch-Pagan test", "M_final", "H0: the error variance of M_final is constant (homoscedastic)",
         "H1: the error variance of M_final changes with the predictors (heteroscedastic)",
         "BP chi-square", bp_f$statistic, bp_f$parameter, bp_f$p.value)
set.seed(2026)
sw_f <- shapiro.test(sample(resid(M_final), 5000))
add_test("F", "Shapiro-Wilk test on 5,000 sampled residuals", "M_final",
         "H0: the residuals of M_final are normally distributed",
         "H1: the residuals of M_final are not normally distributed", "W", sw_f$statistic, NA, sw_f$p.value)
reset_f <- reset_test(M_final, "M_final", "F")
ot <- car::outlierTest(M_final, n.max = 10)
log_print(ot, "Bonferroni outlier test, M_final")
add_test("F", "Bonferroni outlier test (largest |studentised residual|)", "M_final",
         "H0: the observation with the largest absolute studentised residual is not an outlier (it fits the model)",
         "H1: that observation is an outlier", "studentised residual", ot$rstudent[1], M_final$df.residual - 1,
         ot$bonf.p[1], paste(length(ot$rstudent), "rows with Bonferroni p < 0.05 listed in the log"))
log_print(bp_f, "Breusch-Pagan, M_final"); log_print(sw_f, "Shapiro-Wilk, M_final")

# ---- HC3 robust standard errors if Breusch-Pagan rejects ----------------------------------
robust_changes <- "Breusch-Pagan did not reject; robust SEs not needed."
if (bp_f$p.value < 0.05) {
  ct <- coeftest(M_final, vcov. = vcovHC(M_final, type = "HC3"))
  log_print(ct, "M_final with HC3 robust standard errors")
  ci_r <- coefci(M_final, vcov. = vcovHC(M_final, type = "HC3"))
  coef_rob <- data.frame(term = rownames(ct), estimate = ct[, 1], se_ols = coef_final$std_error,
                         se_hc3 = ct[, 2], t_hc3 = ct[, 3], p_ols = coef_final$p_value, p_hc3 = ct[, 4],
                         ci_lower_hc3 = ci_r[, 1], ci_upper_hc3 = ci_r[, 2], row.names = NULL)
  coef_rob$se_ratio <- coef_rob$se_hc3 / coef_rob$se_ols
  coef_rob$significance_changes_5pct <- (coef_rob$p_ols < 0.05) != (coef_rob$p_hc3 < 0.05)
  write_out(coef_rob, "coef_final_robust.csv")
  for (i in seq_len(nrow(coef_rob)))
    add_test("F", paste("Robust (HC3) t-test of coefficient:", coef_rob$term[i]), "M_final (HC3)",
             coef_final$H0[i], coef_final$H1[i], "t (HC3)", coef_rob$t_hc3[i], M_final$df.residual, coef_rob$p_hc3[i])
  robust_changes <- if (any(coef_rob$significance_changes_5pct))
    paste("Significance at 5% changes for:", paste(coef_rob$term[coef_rob$significance_changes_5pct], collapse = ", "))
    else sprintf("No coefficient changes significance at 5%%; HC3/OLS SE ratios range %.2f to %.2f.",
                 min(coef_rob$se_ratio), max(coef_rob$se_ratio))
}
log_line("Robust SEs: ", robust_changes)

# ---- 2x2 diagnostic panel ------------------------------------------------------------------
p_par <- length(coef(M_final)); n_fin <- nobs(M_final)
dg <- data.frame(fitted = fitted(M_final), resid = resid(M_final), std = rstandard(M_final),
                 rstud = rstudent(M_final), hat = hatvalues(M_final), cook = cooks.distance(M_final),
                 group = model_df$f_grade)
dg <- dg[order(dg$group), ]   # draw F-grade students on top
fcols <- c("Other students" = col_main, "F grade (< 40%)" = col_fgrade)
pt <- function() geom_point(aes(colour = group), size = 0.5, alpha = 0.4)
d1 <- ggplot(dg, aes(fitted, resid)) + pt() + geom_hline(yintercept = 0, linetype = "dashed") +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE, colour = col_line, linewidth = 0.7) +
  labs(title = "Residuals vs fitted", x = "Fitted value", y = "Residual")
d2 <- ggplot(dg, aes(sample = std)) + stat_qq(aes(colour = group), size = 0.5, alpha = 0.4) +
  stat_qq_line(colour = col_line) + labs(title = "Normal Q-Q", x = "Theoretical quantiles", y = "Standardised residual")
d3 <- ggplot(dg, aes(fitted, sqrt(abs(std)))) + pt() +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE, colour = col_line, linewidth = 0.7) +
  labs(title = "Scale-location", x = "Fitted value", y = expression(sqrt("|standardised residual|")))
d4 <- ggplot(dg, aes(hat, rstud)) + geom_point(aes(colour = group, size = cook > 4 / n_fin), alpha = 0.4) +
  scale_size_manual(values = c(`FALSE` = 0.4, `TRUE` = 1.2), labels = c("Cook's D <= 4/n", "Cook's D > 4/n")) +
  geom_vline(xintercept = 2 * p_par / n_fin, linetype = "dashed") + geom_hline(yintercept = c(-3, 3), linetype = "dotted") +
  labs(title = "Studentised residuals vs leverage", x = "Leverage (hat value)", y = "Studentised residual", size = NULL)
p <- (d1 + d2 + d3 + d4) + plot_layout(guides = "collect") &
  scale_colour_manual(values = fcols, name = NULL) & theme(legend.position = "bottom") &
  guides(colour = guide_legend(override.aes = list(size = 2, alpha = 1)))
save_fig(p, "reg_fig06_diagnostics_final", 6.5, 6.2)

# ---- Coefficient plot ----------------------------------------------------------------------
cf <- coef_final[coef_final$term != "(Intercept)", ]
X <- model.matrix(M_final)
num_terms <- cf$term[sapply(cf$term, function(t) length(unique(X[, t])) > 2)]
sdx <- apply(X, 2, sd); sdy <- sd(model.response(model.frame(M_final)))
cf$panel <- ifelse(cf$term %in% num_terms, "Numeric predictors: standardised beta (SD of grade per SD of x)",
                   "Categorical predictors: grade points vs reference level")
scale_f <- ifelse(cf$term %in% num_terms, sdx[cf$term] / sdy, 1)
cf$est <- cf$estimate * scale_f; cf$lo <- cf$ci_lower * scale_f; cf$hi <- cf$ci_upper * scale_f
cf$term <- reorder(cf$term, cf$est)
p <- ggplot(cf, aes(est, term)) + geom_vline(xintercept = 0, linetype = "dashed") +
  geom_errorbar(aes(xmin = lo, xmax = hi), width = 0.25, orientation = "y", colour = col_main) + geom_point(colour = col_main, size = 2) +
  facet_wrap(~ panel, ncol = 1, scales = "free") +
  labs(title = paste0("Coefficients of M_final (", final_name, ") with 95% confidence intervals"), x = "Estimate", y = NULL)
save_fig(p, "reg_fig07_coefficients_final", 6.5, 5)

# ---- Sensitivity to influential points ----------------------------------------------------------
keep_inf <- cooks.distance(M_final) <= 4 / n_fin
M_final_noinf <- update(M_final, data = model_df[keep_inf, ])
log_print(summary(M_final_noinf), "M_final refitted without Cook's D > 4/n")
c_all <- summary(M_final)$coefficients; c_no <- summary(M_final_noinf)$coefficients
sens_inf <- data.frame(term = rownames(c_all), coef_all = c_all[, 1], coef_without_influential = c_no[, 1],
                       pct_change = 100 * (c_no[, 1] - c_all[, 1]) / c_all[, 1],
                       p_all = c_all[, 4], p_without_influential = c_no[, 4],
                       n_all = n_fin, n_without = sum(keep_inf), row.names = NULL)
write_out(sens_inf, "sensitivity_influential.csv")
log_print(sens_inf, "Coefficients with and without influential points")
save_tests()

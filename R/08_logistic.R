# =============================================================================
# 08_logistic.R: supplementary logistic regression for at_risk_flag (grade < 40)
# =============================================================================
log_section("08 LOGISTIC REGRESSION (SUPPLEMENTARY)")
final_terms <- attr(terms(M_final), "term.labels")
f_log <- reformulate(final_terms, response = "at_risk_flag")
G_full <- glm(f_log, family = binomial, data = model_df)
G_null <- glm(at_risk_flag ~ 1, family = binomial, data = model_df)
log_line("At-risk students: ", sum(model_df$at_risk_flag == "Yes"), " of ", nrow(model_df), " rows")
log_print(summary(G_full), "Logistic model: at_risk_flag on the M_final predictors")

s <- summary(G_full)$coefficients
ci <- suppressMessages(confint.default(G_full))
logistic_coef <- data.frame(term = rownames(s), estimate = s[, 1], std_error = s[, 2], z_value = s[, 3],
                            p_value = s[, 4], odds_ratio = exp(s[, 1]), or_ci_lower = exp(ci[, 1]),
                            or_ci_upper = exp(ci[, 2]), row.names = NULL)
logistic_coef$H0 <- paste0("H0: the coefficient on ", logistic_coef$term, " is zero (odds ratio = 1), holding the other predictors fixed")
logistic_coef$H1 <- paste0("H1: the coefficient on ", logistic_coef$term, " is not zero (odds ratio differs from 1)")
for (i in seq_len(nrow(logistic_coef)))
  add_test("H", paste("Wald z-test of coefficient:", logistic_coef$term[i]), "logistic (at_risk_flag)",
           logistic_coef$H0[i], logistic_coef$H1[i], "z", logistic_coef$z_value[i], NA, logistic_coef$p_value[i])
write_out(logistic_coef, "logistic_coefficients.csv")

lr <- anova(G_null, G_full, test = "LRT")
log_print(lr, "Likelihood-ratio test vs null model")
add_test("H", "Likelihood-ratio test against the intercept-only model", "logistic (at_risk_flag)",
         "H0: all slope coefficients of the logistic model are zero (the predictors do not change the odds of being at risk)",
         "H1: at least one slope coefficient is not zero", "LR chi-square", lr$Deviance[2], lr$Df[2], lr$`Pr(>Chi)`[2])
mcfadden <- 1 - as.numeric(logLik(G_full)) / as.numeric(logLik(G_null))

# Performance on the same rows the model was fitted on (no hold-out)
prob_test <- predict(G_full, newdata = model_df, type = "response")
y_test <- as.integer(model_df$at_risk_flag == "Yes")
roc_full <- roc(y_test, prob_test, quiet = TRUE, direction = "<", levels = c(0, 1))
youden <- coords(roc_full, "best", best.method = "youden", ret = "threshold", transpose = FALSE)$threshold[1]
conf_at <- function(th, label) {
  pred <- as.integer(prob_test >= th)
  tp <- sum(pred == 1 & y_test == 1); tn <- sum(pred == 0 & y_test == 0)
  fp <- sum(pred == 1 & y_test == 0); fn <- sum(pred == 0 & y_test == 1)
  data.frame(threshold_rule = label, threshold = th, TP = tp, FP = fp, TN = tn, FN = fn,
             accuracy = (tp + tn) / length(y_test), sensitivity = tp / (tp + fn), specificity = tn / (tn + fp))
}
logistic_confusion <- rbind(conf_at(0.5, "0.5"), conf_at(youden, "Youden-optimal"))
write_out(logistic_confusion, "logistic_confusion.csv")
log_print(logistic_confusion, "Confusion matrices (all rows, in-sample)")

# Socio-economic-only model
income_term <- intersect(final_terms, c("income_lakh", "log10_income"))
se_terms <- c(income_term, "father_edu_rank", "mother_edu_rank", "has_internet_access", "has_computer_or_laptop")
G_se <- glm(reformulate(se_terms, response = "at_risk_flag"), family = binomial, data = model_df)
log_print(summary(G_se), "Logistic model with socio-economic predictors only")
roc_se <- roc(y_test, predict(G_se, newdata = model_df, type = "response"), quiet = TRUE, direction = "<", levels = c(0, 1))
dl <- roc.test(roc_full, roc_se, method = "delong", paired = TRUE)
log_print(dl, "DeLong test: full vs socio-economic-only AUC")
add_test("H", "DeLong test for two correlated ROC curves", "logistic: M_final predictors vs socio-economic only",
         "H0: the two logistic models have the same test-set AUC", "H1: the AUCs differ",
         "Z", dl$statistic, NA, dl$p.value)
lr_se <- anova(glm(at_risk_flag ~ 1, family = binomial, data = model_df), G_se, test = "LRT")
add_test("H", "Likelihood-ratio test against the intercept-only model", "logistic (socio-economic only)",
         "H0: income, parents' education, internet and computer access do not change the odds of being at risk",
         "H1: at least one of these coefficients is not zero", "LR chi-square", lr_se$Deviance[2], lr_se$Df[2], lr_se$`Pr(>Chi)`[2])

auc_row <- function(r, name, g) {
  ci <- ci.auc(r)
  data.frame(model = name, predictors = paste(attr(terms(g), "term.labels"), collapse = ", "),
             auc = as.numeric(auc(r)), auc_ci_lower = ci[1], auc_ci_upper = ci[3],
             mcfadden_r2 = 1 - as.numeric(logLik(g)) / as.numeric(logLik(G_null)),
             lr_chisq = g$null.deviance - g$deviance, lr_df = g$df.null - g$df.residual,
             lr_p = pchisq(g$null.deviance - g$deviance, g$df.null - g$df.residual, lower.tail = FALSE))
}
logistic_summary <- rbind(auc_row(roc_full, "M_final predictors", G_full), auc_row(roc_se, "Socio-economic only", G_se))
logistic_summary$youden_threshold <- c(youden, NA)
logistic_summary$delong_p_vs_full <- c(NA, dl$p.value)
write_out(logistic_summary, "logistic_summary.csv")
log_print(logistic_summary, "Logistic models: AUC (95% DeLong CI), McFadden R-squared, LR test")

roc_df <- rbind(
  data.frame(model = sprintf("M_final predictors (AUC %.3f)", auc(roc_full)), fpr = 1 - roc_full$specificities, tpr = roc_full$sensitivities),
  data.frame(model = sprintf("Socio-economic only (AUC %.3f)", auc(roc_se)), fpr = 1 - roc_se$specificities, tpr = roc_se$sensitivities))
roc_df <- roc_df[order(roc_df$model, roc_df$fpr, roc_df$tpr), ]
p <- ggplot(roc_df, aes(fpr, tpr, colour = model)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey50") +
  geom_step(linewidth = 0.8) + scale_colour_manual(values = c(col_main, col_fgrade), name = NULL) +
  coord_equal() +
  labs(title = "ROC curves for predicting at-risk students (all rows, in-sample)",
       x = "False positive rate (1 - specificity)", y = "True positive rate (sensitivity)") +
  theme(legend.position = "bottom", legend.direction = "vertical")
save_fig(p, "reg_fig09_logistic_roc", 6.5, 6)
save_tests()

# Session information
writeLines(capture.output(sessionInfo()), file.path(out_dir, "session_info.txt"))

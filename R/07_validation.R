# =============================================================================
# 07_validation.R: in-sample performance on all rows and 10-fold cross-validation
# =============================================================================
log_section("07 VALIDATION")
val_specs <- c(model_specs, list(M_final = model_specs[[final_name]]))
r2_pct <- function(y, yhat) 1 - sum((y - yhat)^2) / sum((y - mean(y))^2)

# 10-fold CV on all modelling rows, written out by hand (the out-of-sample check)
set.seed(2026)
fold <- sample(rep(1:10, length.out = nrow(model_df)))
cv_rmse <- function(spec) {
  e <- numeric(0)
  for (k in 1:10) {
    fit_k <- lm(formula(spec$fit), data = model_df[fold != k, ])
    pred <- spec$inv(predict(fit_k, newdata = model_df[fold == k, ]))
    e <- c(e, model_df$final_grade_pct[fold == k] - pred)
  }
  rmse(e)
}
isF <- model_df$final_grade_pct < 40
validation <- do.call(rbind, lapply(names(val_specs), function(nm) {
  yhat <- pred_pct(val_specs[[nm]], model_df); e <- model_df$final_grade_pct - yhat
  data.frame(model = if (nm == "M_final") paste0("M_final (= ", final_name, ")") else nm,
             n = nrow(model_df), rmse_in_sample = rmse(e), mae_in_sample = mae(e),
             r_squared_pct_scale = r2_pct(model_df$final_grade_pct, yhat), cv10_rmse = cv_rmse(val_specs[[nm]]),
             rmse_f_grade = rmse(e[isF]), rmse_non_f = rmse(e[!isF]),
             n_f_grade = sum(isF))
}))
write_out(validation, "validation.csv")
log_print(validation, "In-sample (all rows) and 10-fold CV performance (percentage scale)")

pv <- data.frame(actual = model_df$final_grade_pct, pred = pred_pct(val_specs$M_final, model_df), group = model_df$f_grade)
pv <- pv[order(pv$group), ]
p <- ggplot(pv, aes(actual, pred, colour = group)) +
  geom_point(size = 0.7, alpha = 0.5) + geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
  scale_colour_manual(values = c("Other students" = col_main, "F grade (< 40%)" = col_fgrade), name = NULL) +
  coord_equal(xlim = c(0, 100), ylim = c(0, 100)) +
  labs(title = paste0("Predicted vs actual final grade, all rows (M_final = ", final_name, ")"),
       x = "Actual final grade (%)", y = "Predicted final grade (%)") +
  theme(legend.position = "bottom") + guides(colour = guide_legend(override.aes = list(size = 2, alpha = 1)))
save_fig(p, "reg_fig08_pred_vs_actual_test", 6.5, 6)

# =============================================================================
# 00_setup.R: packages, paths, seed, plot theme and helper functions
# Every later script assumes this one has been sourced first (see run_all.R).
# =============================================================================

suppressPackageStartupMessages({
  library(MASS)        # boxcox(); loaded before dplyr so dplyr::select is not masked
  library(dplyr)
  library(ggplot2)
  library(patchwork)
  library(car)         # vif(), Anova(), outlierTest()
  library(lmtest)      # bptest(), resettest(), coeftest()
  library(sandwich)    # vcovHC()
  library(broom)
  library(pROC)
})
select <- dplyr::select
recode <- dplyr::recode

fig_dir <- "eda_output"     # new figures only, prefixed reg_ or eda2_
out_dir <- "model_output"   # tables, logs and summaries
dir.create(fig_dir, showWarnings = FALSE)
dir.create(out_dir, showWarnings = FALSE)
set.seed(2026)

# Same look as eda.R's print_theme, at the report's 6.5 inch width
reg_theme <- theme_minimal(base_size = 11) +
  theme(plot.title = element_text(size = 11, face = "bold"),
        strip.text = element_text(size = 10, face = "bold"),
        axis.text = element_text(size = 9),
        panel.grid.minor = element_blank(),
        plot.background = element_rect(fill = "white", colour = NA))
theme_set(reg_theme)
col_main <- "steelblue"; col_line <- "firebrick"; col_fgrade <- "darkorange"

save_fig <- function(p, name, w = 6.5, h = 4) {
  ggsave(file.path(fig_dir, paste0(name, ".png")), p, width = w, height = h, dpi = 300, bg = "white")
}
write_out <- function(x, name) write.csv(x, file.path(out_dir, name), row.names = FALSE)

# Moment-based skewness and excess kurtosis, written in base R
skewness <- function(x) { x <- x[!is.na(x)]; m <- mean(x); mean((x - m)^3) / mean((x - m)^2)^1.5 }
ex_kurtosis <- function(x) { x <- x[!is.na(x)]; m <- mean(x); mean((x - m)^4) / mean((x - m)^2)^2 - 3 }

# Text log: full printed output of every model, test and table
log_file <- file.path(out_dir, "regression_log.txt")
cat("Regression log, written by run_all.R on", format(Sys.time()), "\n", file = log_file)
log_section <- function(title) {
  cat("\n", strrep("=", 78), "\n", title, "\n", strrep("=", 78), "\n", sep = "", file = log_file, append = TRUE)
  cat("\n==", title, "==\n")
}
log_print <- function(x, title = NULL) {
  txt <- capture.output(print(x))
  if (!is.null(title)) txt <- c(paste0("--- ", title, " ---"), txt)
  cat(txt, sep = "\n", file = log_file, append = TRUE)
  cat("\n", file = log_file, append = TRUE)
}
log_line <- function(...) {
  txt <- paste0(...)
  cat(txt, "\n", file = log_file, append = TRUE); cat(txt, "\n")
}

# Hypothesis-test log: one row per test, H0/H1 in words
htests <- data.frame()
add_test <- function(section, test_name, model, H0, H1, statistic_name, statistic, df, p_value, note = "") {
  df_txt <- if (length(df) == 0 || all(is.na(df))) "" else paste(round(df, 2), collapse = ", ")
  row <- data.frame(test_id = sprintf("%s%02d", section, sum(htests$section == section) + 1),
                    section = section, test_name = test_name, model = model, H0 = H0, H1 = H1,
                    statistic_name = statistic_name, statistic = signif(unname(statistic), 5),
                    df = df_txt, p_value = signif(unname(p_value), 4),
                    decision_5pct = ifelse(p_value < 0.05, "Reject H0", "Do not reject H0"),
                    note = note)
  htests <<- rbind(htests, row)
  invisible(row)
}
save_tests <- function() write_out(htests, "regression_hypothesis_tests.csv")

# Partial F-test between nested lm fits, logged
partial_f <- function(small, big, section, label, H0, H1, model = "", note = "") {
  a <- anova(small, big)
  log_print(a, paste("Partial F-test:", label))
  add_test(section, paste("Partial F-test:", label), model, H0, H1, "F",
           a$F[2], c(a$Df[2], a$Res.Df[2]), a$`Pr(>F)`[2], note)
  a
}

# Coefficient table with standardised betas and written-out hypotheses
coef_table <- function(fit, model_name, section) {
  s <- summary(fit)$coefficients
  ci <- confint(fit)
  X <- model.matrix(fit); y <- model.response(model.frame(fit))
  sd_x <- apply(X, 2, sd)
  out <- data.frame(term = rownames(s), estimate = s[, 1], std_error = s[, 2], t_value = s[, 3],
                    p_value = s[, 4], ci_lower = ci[, 1], ci_upper = ci[, 2],
                    std_beta = ifelse(rownames(s) == "(Intercept)", NA, s[, 1] * sd_x[rownames(s)] / sd(y)),
                    row.names = NULL)
  out$H0 <- ifelse(out$term == "(Intercept)",
                   paste0("H0: the intercept is zero in ", model_name),
                   paste0("H0: the coefficient on ", out$term, " is zero in ", model_name,
                          ", holding the other predictors fixed"))
  out$H1 <- ifelse(out$term == "(Intercept)", paste0("H1: the intercept is not zero in ", model_name),
                   paste0("H1: the coefficient on ", out$term, " is not zero in ", model_name))
  for (i in seq_len(nrow(out)))
    add_test(section, paste("t-test of coefficient:", out$term[i]), model_name, out$H0[i], out$H1[i],
             "t", out$t_value[i], fit$df.residual, out$p_value[i])
  out
}
overall_f <- function(fit, model_name, section) {
  f <- summary(fit)$fstatistic
  p <- pf(f[1], f[2], f[3], lower.tail = FALSE)
  add_test(section, "Overall F-test of the regression", model_name,
           paste0("H0: all slope coefficients in ", model_name, " are zero (the predictors explain nothing)"),
           paste0("H1: at least one slope coefficient in ", model_name, " is not zero"),
           "F", f[1], f[2:3], p)
  log_line(sprintf("%s overall F(%d, %d) = %.2f, p = %.3g", model_name, f[2], f[3], f[1], p))
}

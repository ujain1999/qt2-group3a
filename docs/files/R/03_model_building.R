# =============================================================================
# 03_model_building.R: full model, multicollinearity, selection, interactions, M1
# All models are fitted on every complete-case row (model_df).
# =============================================================================
log_section("03 MODEL BUILDING")
n_model <- nrow(model_df)
log_line("Rows with complete data on all candidate variables (all used for fitting): ", n_model)

# ---- C1. Full model -------------------------------------------------------------
f_full <- reformulate(candidates, response = "final_grade_pct")
M_full <- lm(f_full, data = model_df)
log_print(summary(M_full), "M_full: all candidate predictors, income in lakh")
overall_f(M_full, "M_full", "C")

# Parents' education: rank scores (M_full) vs factor coding, nested partial F-test
f_full_fac <- update(f_full, . ~ . - father_edu_rank - mother_edu_rank + father_education_level + mother_education_level)
M_full_fac <- lm(f_full_fac, data = model_df)
partial_f(M_full, M_full_fac, "C", "parents' education as factors vs rank scores",
          "H0: coding parents' education as 7-level factors explains no more variation than the linear rank scores (the ranks are adequate)",
          "H1: the factor coding explains additional variation (education effects are not linear in rank)",
          model = "M_full vs M_full with education factors")

# ---- C2. Multicollinearity --------------------------------------------------------
vif_full <- as.data.frame(car::vif(M_full))
vif_full <- cbind(term = rownames(vif_full), vif_full, row.names = NULL)
names(vif_full) <- c("term", "GVIF", "Df", "GVIF_adj")   # GVIF_adj = GVIF^(1/(2*Df))
vif_full <- vif_full[order(-vif_full$GVIF_adj), ]
write_out(vif_full, "vif_full.csv")
log_print(vif_full, "VIF of M_full (GVIF_adj = GVIF^(1/(2*Df)), comparable to sqrt(VIF))")
edu_cors <- data.frame(pair = c("father_edu_rank vs mother_edu_rank", "father_edu_rank vs income_lakh",
                                "mother_edu_rank vs income_lakh"),
  r = c(cor(model_df$father_edu_rank, model_df$mother_edu_rank),
        cor(model_df$father_edu_rank, model_df$income_lakh), cor(model_df$mother_edu_rank, model_df$income_lakh)))
write_out(edu_cors, "education_income_correlations.csv")
log_print(edu_cors, "Parental education and income correlations (all complete rows)")

# ---- C3. Backward elimination by AIC and BIC -----------------------------------------
M_aic <- step(M_full, direction = "backward", trace = 0)
M_bic <- step(M_full, direction = "backward", trace = 0, k = log(n_model))
path <- function(m, crit) {
  a <- as.data.frame(m$anova)
  data.frame(criterion = crit, step = seq_len(nrow(a)) - 1, removed = trimws(sub("^- ", "", a$Step)),
             df_removed = abs(a$Df), deviance_added = a$Deviance, resid_df = a$`Resid. Df`,
             resid_deviance = a$`Resid. Dev`, criterion_value = a$AIC)
}
selection_steps <- rbind(path(M_aic, "AIC (k = 2)"), path(M_bic, "BIC (k = log n)"))
selection_steps$removed[selection_steps$removed == ""] <- "(start: full model)"
write_out(selection_steps, "selection_steps.csv")
log_print(selection_steps, "Backward elimination paths")

terms_of <- function(m) attr(terms(m), "term.labels")
dropped_aic <- setdiff(candidates, terms_of(M_aic))
dropped_bic <- setdiff(candidates, terms_of(M_bic))
log_line("Dropped by AIC: ", paste(dropped_aic, collapse = ", "))
log_line("Dropped by BIC: ", paste(dropped_bic, collapse = ", "))

# The BIC model is the selected model: with ~7,000 rows AIC keeps terms whose
# effects are statistically detectable but negligible in size. Check each
# dropped group of terms (and all of them jointly) with partial F-tests.
M_sel <- M_bic
for (v in dropped_bic) {
  partial_f(M_sel, update(M_sel, as.formula(paste(". ~ . +", v))), "C",
            paste("add back", v, "to the BIC-selected model"),
            paste0("H0: ", v, " adds nothing to the BIC-selected model (all its coefficients are zero)"),
            paste0("H1: at least one coefficient of ", v, " is not zero given the selected predictors"),
            model = "M_sel vs M_sel + term")
}
if (length(dropped_bic) > 0)
  partial_f(M_sel, M_full, "C", "all terms dropped by BIC, jointly",
            "H0: the coefficients of all terms dropped by BIC are zero (the reduced model is adequate)",
            "H1: at least one dropped term has a non-zero coefficient", model = "M_sel vs M_full")
log_print(summary(M_sel), "M_sel: BIC-selected model")

# ---- C4. Interaction terms ---------------------------------------------------------------
# Rule: keep an interaction only if its partial F-test p < 0.05 AND it raises
# adjusted R-squared by at least 0.001 (0.1 percentage points).
interactions <- c("has_internet_access:has_computer_or_laptop", "previous_year_grade_pct:income_lakh",
                  "extra_tutoring:income_lakh", "father_edu_rank:mother_edu_rank")
adj_r2 <- function(m) summary(m)$adj.r.squared
int_res <- do.call(rbind, lapply(interactions, function(it) {
  mains <- strsplit(it, ":")[[1]]
  big <- update(M_sel, as.formula(paste(". ~ . +", paste(c(mains, it), collapse = " + "))))
  small <- update(M_sel, as.formula(paste(". ~ . +", paste(mains, collapse = " + "))))
  a <- partial_f(small, big, "C", paste("interaction", it),
                 paste0("H0: the interaction ", it, " has a zero coefficient (the effect of one variable does not depend on the other)"),
                 paste0("H1: the interaction ", it, " has a non-zero coefficient"), model = "M_sel + interaction")
  data.frame(interaction = it, F = a$F[2], p_value = a$`Pr(>F)`[2],
             adj_r2_without = adj_r2(small), adj_r2_with = adj_r2(big),
             gain = adj_r2(big) - adj_r2(small))
}))
int_res$keep <- int_res$p_value < 0.05 & int_res$gain >= 0.001
write_out(int_res, "interaction_tests.csv")
log_print(int_res, "Interaction tests (keep if p < 0.05 and adjusted R-squared gain >= 0.001)")

# ---- C5. M1 = selected terms + kept interactions -----------------------------------------
m1_terms <- terms_of(M_sel)
for (it in int_res$interaction[int_res$keep]) m1_terms <- union(m1_terms, c(strsplit(it, ":")[[1]], it))
f_M1 <- reformulate(m1_terms, response = "final_grade_pct")
M1 <- lm(f_M1, data = model_df)
log_print(summary(M1), "M1: selected model, income in lakh, response untransformed")
overall_f(M1, "M1", "C")
coef_M1 <- coef_table(M1, "M1", "C")
write_out(coef_M1, "coef_M1.csv")

anova_M1 <- car::Anova(M1, type = 2)
log_print(anova_M1, "Type II ANOVA for M1")
anova_M1 <- data.frame(term = rownames(anova_M1), sum_sq = anova_M1$`Sum Sq`, df = anova_M1$Df,
                       F = anova_M1$`F value`, p_value = anova_M1$`Pr(>F)`, row.names = NULL)
write_out(anova_M1, "anova_M1.csv")
for (i in which(anova_M1$term != "Residuals"))
  add_test("C", paste("Type II ANOVA F-test:", anova_M1$term[i]), "M1",
           paste0("H0: ", anova_M1$term[i], " explains no variation in the final grade once all other terms in M1 are included"),
           paste0("H1: ", anova_M1$term[i], " explains additional variation given the other terms"),
           "F", anova_M1$F[i], c(anova_M1$df[i], M1$df.residual), anova_M1$p_value[i])
save_tests()

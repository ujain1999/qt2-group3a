# Runs the whole regression analysis. From the QT2 folder:  Rscript run_all.R
for (f in sprintf("R/%s", c("00_setup.R", "01_prepare_data.R", "02_eda_feedback.R", "03_model_building.R",
                            "04_skewness_failure.R", "05_transformations.R", "06_diagnostics.R",
                            "07_validation.R", "08_logistic.R"))) {
  cat("\n>>> Running", f, "\n")
  source(f, echo = FALSE)
}
cat("\nDone. Tables and logs in model_output/, figures in eda_output/ (reg_* and eda2_*).\n")

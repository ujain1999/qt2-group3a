# =============================================================================
# build_site.R: builds the GitHub Pages site into ../docs
# Run from the QT2 folder after run_all.R and the notebooks are up to date:
#   Rscript web/build_site.R
# =============================================================================
suppressPackageStartupMessages({ library(MASS); library(dplyr) })
stopifnot(file.exists("run_all.R"))
docs <- "docs"; app_src <- "web/app"
unlink(docs, recursive = TRUE); dir.create(docs)

# ---- 1. Data for the browser app ---------------------------------------------
# Re-run only the cleaning in R/01_prepare_data.R, with the logging helpers
# stubbed out so model_output/ is left untouched.
log_section <- log_print <- log_line <- save_tests <- write_out <- function(...) invisible(NULL)
add_test <- function(...) invisible(NULL)
source("R/01_prepare_data.R")
keep <- c("final_grade_pct", "previous_year_grade_pct", "income_lakh", "log10_income", "father_edu_rank",
          "mother_edu_rank", "study_hours_per_week", "attendance_rate_pct", "family_size", "has_internet_access",
          "has_computer_or_laptop", "extra_tutoring", "scholarship_status", "single_parent_household")
write.csv(model_df[, keep], file.path(app_src, "model_data.csv"), row.names = FALSE)

# The app's model must be the final model in model_output/coef_final.csv
rhs <- c("previous_year_grade_pct", "log10_income", "father_edu_rank", "mother_edu_rank", "study_hours_per_week",
         "attendance_rate_pct", "family_size", "has_internet_access", "has_computer_or_laptop", "extra_tutoring",
         "scholarship_status", "single_parent_household")
fit <- lm(reformulate(rhs, response = "final_grade_pct"), data = model_df)
cf <- read.csv("model_output/coef_final.csv")
stopifnot(isTRUE(all.equal(unname(coef(fit)[cf$term]), cf$estimate, tolerance = 1e-8)))

bc <- boxcox(fit, lambda = seq(-1, 3, 0.02), plotit = FALSE)
write.csv(data.frame(lambda = bc$x, loglik = bc$y), file.path(app_src, "boxcox_curve.csv"), row.names = FALSE)
file.copy("model_output/selection_steps.csv", file.path(app_src, "selection_steps.csv"), overwrite = TRUE)

pfmt <- function(p) ifelse(is.na(p), "", ifelse(p < 1e-300, "< 1e-300", formatC(p, digits = 3, format = "g")))
e <- read.csv("model_output/eda_hypothesis_tests.csv", stringsAsFactors = FALSE)
r <- read.csv("model_output/regression_hypothesis_tests.csv", stringsAsFactors = FALSE)
all_tests <- rbind(
  data.frame(Source = "EDA", ID = e$test_id, Test = e$test_name, `Model / variables` = e$variables, H0 = e$H0, H1 = e$H1,
             Statistic = e$statistic_name, Value = signif(e$statistic, 5), df = e$df, `p-value` = pfmt(e$p_value),
             `Decision (5%)` = e$decision_5pct, check.names = FALSE),
  data.frame(Source = paste("Regression", r$section), ID = r$test_id, Test = r$test_name, `Model / variables` = r$model,
             H0 = r$H0, H1 = r$H1, Statistic = r$statistic_name, Value = signif(r$statistic, 5), df = r$df,
             `p-value` = pfmt(r$p_value), `Decision (5%)` = r$decision_5pct, check.names = FALSE))
write.csv(all_tests, file.path(app_src, "all_tests.csv"), row.names = FALSE)

# ---- 2. Shinylive export (R running in the browser) ---------------------------
shinylive::export(app_src, file.path(docs, "app"), quiet = TRUE)

# ---- 3. Static pages ---------------------------------------------------------------
Sys.setenv(RSTUDIO_PANDOC = "/Applications/RStudio.app/Contents/Resources/app/quarto/bin/tools/aarch64")
for (pg in c("index", "code"))
  rmarkdown::render(file.path("web/pages", paste0(pg, ".Rmd")), output_dir = docs, quiet = TRUE,
                    knit_root_dir = normalizePath("."))
# Notebook copies get a floating "Back to site" button (the originals are untouched)
back_btn <- paste0('<a href="./" style="position:fixed;right:18px;bottom:18px;z-index:9999;background:#2c3e50;',
                   'color:#fff;padding:10px 16px;border-radius:24px;font:600 15px/1 system-ui,sans-serif;',
                   'text-decoration:none;box-shadow:0 2px 8px rgba(0,0,0,.25)">&larr; Back to site</a>')
for (nb in c("eda.html", "regression.html")) {
  html <- readLines(nb, warn = FALSE)
  i <- grep("<body", html)[1]
  html[i] <- sub("(<body[^>]*>)", paste0("\\1", back_btn), html[i])
  writeLines(html, file.path(docs, nb))
}

# ---- 4. Downloadable files -----------------------------------------------------------
dl <- file.path(docs, "files"); dir.create(dl)
dir.create(file.path(dl, "R")); file.copy(list.files("R", full.names = TRUE), file.path(dl, "R"))
file.copy(c("run_all.R", "eda.R", "eda.Rmd", "regression.Rmd", "student_grade_ses_dataset.csv",
            "web/app/app.R", "web/build_site.R"), dl)
dir.create(file.path(dl, "model_output"))
file.copy(list.files("model_output", full.names = TRUE), file.path(dl, "model_output"))
old <- setwd(dl); zip("qt2_group3_analysis.zip", c("R", "run_all.R", "eda.R", "eda.Rmd", "regression.Rmd",
                                               "student_grade_ses_dataset.csv", "model_output"), flags = "-rq"); setwd(old)

writeLines("qt2-group3a.isalive.win", file.path(docs, "CNAME"))
file.create(file.path(docs, ".nojekyll"))
cat("Site built in", normalizePath(docs), "\n")

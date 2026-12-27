# Interactive companion to the QT2 Group 3 regression analysis.
# Runs entirely in the browser through Shinylive (webR). Data files in this folder
# are written by web/build_site.R from the cleaned modelling rows.
library(shiny)
library(bslib)
library(ggplot2)
library(DT)

d <- read.csv("model_data.csv", stringsAsFactors = FALSE)
for (v in c("has_internet_access", "has_computer_or_laptop", "extra_tutoring", "single_parent_household"))
  d[[v]] <- factor(d[[v]], levels = c("No", "Yes"))
d$scholarship_status <- relevel(factor(d$scholarship_status), ref = "No Scholarship")
d$f_grade <- factor(ifelse(d$final_grade_pct < 40, "F grade (< 40%)", "Other students"),
                    levels = c("Other students", "F grade (< 40%)"))
steps <- read.csv("selection_steps.csv", stringsAsFactors = FALSE)
bc_curve <- read.csv("boxcox_curve.csv")
tests <- read.csv("all_tests.csv", stringsAsFactors = FALSE, check.names = FALSE)

edu_levels <- c("No Formal Education", "Primary", "Secondary", "Higher Secondary",
                "Bachelor's Degree", "Master's Degree", "Doctorate")
rhs <- c("previous_year_grade_pct", "log10_income", "father_edu_rank", "mother_edu_rank",
         "study_hours_per_week", "attendance_rate_pct", "family_size", "has_internet_access",
         "has_computer_or_laptop", "extra_tutoring", "scholarship_status", "single_parent_household")
f_final <- reformulate(rhs, response = "final_grade_pct")
M_final <- lm(f_final, data = d)
M_raw <- lm(reformulate(sub("log10_income", "income_lakh", rhs), response = "final_grade_pct"), data = d)

col_main <- "steelblue"; col_line <- "firebrick"; col_f <- "darkorange"
theme_set(theme_minimal(base_size = 14) + theme(panel.grid.minor = element_blank(),
                                                plot.title = element_text(face = "bold")))
fmt <- function(x, k = 2) formatC(x, digits = k, format = "f", big.mark = ",")
note <- function(...) p(class = "text-muted small", ...)

# ---------------------------------------------------------------------------
ui <- page_navbar(
  title = "QT-II · Group 3A",
  window_title = "QT2 Group 3: what predicts a student's final grade?",
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  nav_panel("Predict a student",
    layout_sidebar(
      sidebar = sidebar(width = 320,
        sliderInput("prev", "Previous-year grade (%)", 20, 100, 62, step = 1),
        sliderInput("inc", "Annual family income (INR lakh, log scale)", 0, 2.3, log10(5), step = 0.05, ticks = FALSE),
        textOutput("inc_lbl"),
        selectInput("fedu", "Father's education", edu_levels, "Secondary"),
        selectInput("medu", "Mother's education", edu_levels, "Secondary"),
        sliderInput("study", "Study hours per week", 0, 60, 12),
        sliderInput("att", "Attendance rate (%)", 50, 100, 88),
        sliderInput("fam", "Family size", 2, 12, 5),
        checkboxInput("net", "Internet at home", TRUE),
        checkboxInput("pc", "Computer or laptop at home", FALSE),
        checkboxInput("tut", "Extra tutoring", FALSE),
        checkboxInput("single", "Single-parent household", FALSE),
        radioButtons("sch", "Scholarship", c("No Scholarship", "Partial", "Full"), inline = TRUE)),
      card(card_header("Predicted final grade"), uiOutput("pred_text"), plotOutput("pred_plot", height = 260)),
      card(card_header("How this student differs from the average student"), plotOutput("contrib_plot", height = 380),
           note("Each bar is the coefficient times (this student's value minus the sample average). ",
                "Bars add up to the gap between this prediction and the average prediction."))
    )),
  nav_panel("Income: raw vs log",
    layout_sidebar(
      sidebar = sidebar(width = 300,
        radioButtons("inc_form", "Income enters the model as", c("Rupees (lakh), M1" = "raw", "log10 rupees, M2" = "log")),
        checkboxInput("drop1", "Drop the top 1% of incomes and refit", FALSE),
        note("Points: partial residuals (residual + income term). Blue: the straight line the model fits. ",
             "Red: the actual pattern (LOESS smooth). Where red bends away from blue, the straight line misfits. ",
             "Tick the box to refit without the richest 1% of families; the dashed line is the fit on all rows.")),
      card(plotOutput("inc_plot", height = 480)),
      card(card_header("Income coefficient"), tableOutput("inc_tab"))
    )),
  nav_panel("Variable selection",
    layout_sidebar(
      sidebar = sidebar(width = 300,
        radioButtons("crit", "Criterion", c("BIC (k = log n)", "AIC (k = 2)")),
        uiOutput("step_ui"),
        note("Backward elimination starts from all 21 candidate predictors and removes, at each step, ",
             "the term whose removal lowers the criterion most. It stops when every removal would raise it. ",
             "Forward and stepwise searches end at the same models.")),
      card(plotOutput("step_plot", height = 330)),
      layout_columns(card(card_header("Removed so far"), tableOutput("removed_tab")),
                     card(card_header("Still in the model"), uiOutput("kept_list")))
    )),
  nav_panel("Where the model fails",
    layout_sidebar(
      sidebar = sidebar(width = 300,
        checkboxInput("dropF", "Refit without F-grade students", FALSE),
        uiOutput("fail_stats"),
        note("About 2% of students score below 40%. Their grades are not explained by any variable in the data, ",
             "so they produce most of the large negative residuals.")),
      layout_columns(card(plotOutput("fail_scatter", height = 380)), card(plotOutput("fail_hist", height = 380)))
    )),
  nav_panel("Transforming the grade (Box-Cox)",
    layout_sidebar(
      sidebar = sidebar(width = 300,
        sliderInput("lambda", HTML("&lambda; (power applied to the final grade)"), -1, 3, 1, step = 0.25),
        uiOutput("bc_stats"),
        note("Box-Cox transforms y to (y^λ − 1)/λ (log y when λ = 0) and refits the same predictors. ",
             "λ = 1 is no transformation. The likelihood is highest near λ = 1.97.")),
      card(plotOutput("bc_profile", height = 240)),
      layout_columns(card(plotOutput("bc_qq", height = 320)), card(plotOutput("bc_hist", height = 320)))
    )),
  nav_panel("Hypothesis tests",
    card(note("Every hypothesis test in the EDA and the regression, with the null and alternative hypotheses, ",
              "test statistic, degrees of freedom and p-value. Use the search box or the column filters."),
         DTOutput("tests_tab"))),
  nav_spacer(),
  nav_item(tags$a(HTML("&larr; Back to site"), href = "https://qt2-group3a.isalive.win/", target = "_top",
                  class = "btn btn-sm btn-light", style = "font-weight: 600;"))
)

# ---------------------------------------------------------------------------
server <- function(input, output, session) {
  # ---- Predict ----
  newx <- reactive({
    data.frame(previous_year_grade_pct = input$prev, log10_income = log10(10^input$inc * 1e5),
               father_edu_rank = match(input$fedu, edu_levels), mother_edu_rank = match(input$medu, edu_levels),
               study_hours_per_week = input$study, attendance_rate_pct = input$att, family_size = input$fam,
               has_internet_access = factor(ifelse(input$net, "Yes", "No"), levels = c("No", "Yes")),
               has_computer_or_laptop = factor(ifelse(input$pc, "Yes", "No"), levels = c("No", "Yes")),
               extra_tutoring = factor(ifelse(input$tut, "Yes", "No"), levels = c("No", "Yes")),
               scholarship_status = factor(input$sch, levels = levels(d$scholarship_status)),
               single_parent_household = factor(ifelse(input$single, "Yes", "No"), levels = c("No", "Yes")))
  })
  output$inc_lbl <- renderText(sprintf("= INR %s lakh a year", fmt(10^input$inc, 1)))
  pred <- reactive(predict(M_final, newx(), interval = "prediction"))
  output$pred_text <- renderUI({
    p <- pred()
    tagList(h2(sprintf("%.1f%%", p[1])),
            p(sprintf("95%% prediction interval: %.1f%% to %.1f%%. The model explains about a third of the variation in grades (R² = %.2f), so individual outcomes vary widely around the prediction.",
                      max(p[2], 0), min(p[3], 100), summary(M_final)$r.squared)))
  })
  output$pred_plot <- renderPlot({
    p <- pred()
    ggplot(d, aes(final_grade_pct)) +
      geom_histogram(binwidth = 2.5, boundary = 0, fill = "grey80", colour = "white") +
      annotate("rect", xmin = max(p[2], 0), xmax = min(p[3], 100), ymin = -Inf, ymax = Inf, fill = col_main, alpha = 0.15) +
      geom_vline(xintercept = p[1], colour = col_main, linewidth = 1.2) +
      labs(x = "Final grade (%)", y = "Students", subtitle = "Grey: all students. Blue: this prediction and its 95% interval.")
  })
  output$contrib_plot <- renderPlot({
    X <- model.matrix(f_final, data = d); x0 <- model.matrix(delete.response(terms(M_final)), newx())
    b <- coef(M_final)
    contrib <- (x0[1, -1] - colMeans(X)[-1]) * b[-1]
    lab <- c(previous_year_grade_pct = "Previous grade", log10_income = "Income (log)", father_edu_rank = "Father's education",
             mother_edu_rank = "Mother's education", study_hours_per_week = "Study hours", attendance_rate_pct = "Attendance",
             family_size = "Family size", has_internet_accessYes = "Internet", has_computer_or_laptopYes = "Computer",
             extra_tutoringYes = "Tutoring", scholarship_statusFull = "Full scholarship", scholarship_statusPartial = "Partial scholarship",
             single_parent_householdYes = "Single parent")
    cd <- data.frame(term = lab[names(contrib)], value = contrib)
    cd$term <- reorder(cd$term, cd$value)
    ggplot(cd, aes(value, term, fill = value > 0)) + geom_col() + geom_vline(xintercept = 0) +
      scale_fill_manual(values = c(`TRUE` = col_main, `FALSE` = col_line), guide = "none") +
      labs(x = "Grade points above (+) or below (−) the average student", y = NULL)
  })

  # ---- Income ----
  inc_fit <- reactive({
    dd <- if (input$drop1) d[d$income_lakh < quantile(d$income_lakh, 0.99), ] else d
    term <- if (input$inc_form == "raw") "income_lakh" else "log10_income"
    form <- reformulate(c(setdiff(rhs, "log10_income"), term), response = "final_grade_pct")
    list(fit = lm(form, data = dd), data = dd, term = term)
  })
  output$inc_plot <- renderPlot({
    z <- inc_fit(); b <- coef(z$fit)[[z$term]]; x <- z$data[[z$term]]
    pr <- data.frame(x = x, pr = resid(z$fit) + b * x)
    lines <- data.frame(slope = b, what = "Fitted straight line")
    if (input$drop1) {
      form <- reformulate(c(setdiff(rhs, "log10_income"), z$term), response = "final_grade_pct")
      lines <- rbind(lines, data.frame(slope = coef(lm(form, d))[[z$term]], what = "Fitted line, all rows"))
    }
    raw <- z$term == "income_lakh"
    ggplot(pr, aes(x, pr)) +
      geom_point(alpha = 0.12, size = 0.8) +
      geom_abline(data = lines, aes(slope = slope, intercept = 0, colour = what, linetype = what), linewidth = 1.2) +
      geom_smooth(aes(colour = "Actual pattern (LOESS)", linetype = "Actual pattern (LOESS)"),
                  method = "loess", formula = y ~ x, se = FALSE, span = 0.5, linewidth = 1.3) +
      scale_colour_manual(NULL, values = c("Actual pattern (LOESS)" = col_line, "Fitted straight line" = col_main,
                                           "Fitted line, all rows" = "grey45")) +
      scale_linetype_manual(NULL, values = c("Actual pattern (LOESS)" = "solid", "Fitted straight line" = "solid",
                                             "Fitted line, all rows" = "dashed")) +
      coord_cartesian(ylim = quantile(pr$pr, c(0.003, 0.997))) +
      labs(x = if (raw) "Income (INR lakh)" else "log10 income (INR)", y = "Partial residual (points)",
           title = paste0(if (raw) "M1: raw income" else "M2: log income",
                          if (input$drop1) sprintf(" (top 1%% dropped, n = %s)", fmt(nrow(z$data), 0)) else ""),
           subtitle = sprintf("Income coefficient: %s %s", fmt(b, 3), if (raw) "points per lakh" else "points per tenfold income")) +
      theme(legend.position = "bottom", legend.key.width = unit(2.2, "lines"), plot.subtitle = element_text(size = 13))
  })
  output$inc_tab <- renderTable({
    rows <- lapply(c("income_lakh", "log10_income"), function(term) {
      form <- reformulate(c(setdiff(rhs, "log10_income"), term), response = "final_grade_pct")
      a <- summary(lm(form, d))$coefficients[term, ]
      bq <- summary(lm(form, d[d$income_lakh < quantile(d$income_lakh, 0.99), ]))$coefficients[term, ]
      data.frame(Model = if (term == "income_lakh") "M1 (per lakh)" else "M2 (per tenfold income)",
                 `All rows` = fmt(a[[1]], 3), `Without top 1%` = fmt(bq[[1]], 3),
                 `Change` = paste0(fmt(100 * (bq[[1]] - a[[1]]) / a[[1]], 1), "%"),
                 `t (all)` = fmt(a[[3]], 2), check.names = FALSE)
    })
    do.call(rbind, rows)
  })

  # ---- Selection ----
  path <- reactive(steps[steps$criterion == input$crit, ])
  output$step_ui <- renderUI(sliderInput("step", "Step", 0, max(path()$step), max(path()$step), step = 1, animate = animationOptions(900)))
  output$step_plot <- renderPlot({
    req(input$step); pth <- path()
    ggplot(pth, aes(step, criterion_value)) + geom_line(colour = col_main) + geom_point(colour = col_main, size = 3) +
      geom_point(data = pth[pth$step == input$step, ], colour = col_line, size = 6) +
      geom_text(aes(label = ifelse(step == 0, "full", removed)), angle = 35, hjust = -0.1, vjust = -0.3, size = 3.4) +
      scale_x_continuous(breaks = pth$step, expand = expansion(mult = c(0.03, 0.2))) +
      scale_y_continuous(expand = expansion(mult = c(0.05, 0.3))) +
      labs(x = "Step", y = sub(" .*", "", input$crit), title = "Criterion after each removal (lower is better)")
  })
  output$removed_tab <- renderTable({
    req(input$step); pth <- path(); pth <- pth[pth$step > 0 & pth$step <= input$step, ]
    if (!nrow(pth)) return(data.frame(Note = "Full model: nothing removed yet"))
    data.frame(Step = pth$step, Removed = pth$removed, `Df` = pth$df_removed, Criterion = fmt(pth$criterion_value, 1), check.names = FALSE)
  })
  output$kept_list <- renderUI({
    req(input$step)
    cands <- c("previous_year_grade_pct", "income_lakh", "father_edu_rank", "mother_edu_rank", "study_hours_per_week",
               "attendance_rate_pct", "parental_involvement_score", "distance_to_school_km", "grade_level", "family_size",
               "has_internet_access", "has_computer_or_laptop", "extra_tutoring", "father_occupation", "mother_occupation",
               "scholarship_status", "residence_type", "school_type", "gender", "single_parent_household", "academic_year")
    pth <- path(); gone <- pth$removed[pth$step > 0 & pth$step <= input$step]
    tags$ul(lapply(setdiff(cands, gone), tags$li))
  })

  # ---- Failure ----
  fail_fit <- reactive({ dd <- if (input$dropF) d[d$final_grade_pct >= 40, ] else d; list(fit = lm(f_final, dd), data = dd) })
  output$fail_stats <- renderUI({
    f <- fail_fit()$fit
    tagList(h4(sprintf("R² = %.3f", summary(f)$r.squared)),
            p(sprintf("Residual SE = %.2f grade points, n = %s", sigma(f), fmt(nobs(f), 0))))
  })
  output$fail_scatter <- renderPlot({
    z <- fail_fit(); pd <- data.frame(fitted = fitted(z$fit), resid = resid(z$fit), g = z$data$f_grade)
    pd <- pd[order(pd$g), ]
    ggplot(pd, aes(fitted, resid, colour = g)) + geom_point(alpha = 0.45, size = 1) + geom_hline(yintercept = 0, linetype = "dashed") +
      scale_colour_manual(values = c("Other students" = col_main, "F grade (< 40%)" = col_f), name = NULL, drop = FALSE) +
      labs(title = "Residuals vs fitted", x = "Fitted grade", y = "Residual") + theme(legend.position = "bottom")
  })
  output$fail_hist <- renderPlot({
    z <- fail_fit(); pd <- data.frame(resid = resid(z$fit), g = z$data$f_grade)
    ggplot(pd, aes(resid, fill = g)) + geom_histogram(binwidth = 2, colour = "white") +
      scale_fill_manual(values = c("Other students" = col_main, "F grade (< 40%)" = col_f), name = NULL, drop = FALSE) +
      labs(title = "Distribution of residuals", x = "Residual", y = "Students") + theme(legend.position = "bottom")
  })

  # ---- Box-Cox ----
  bc <- reactive({
    l <- input$lambda; y <- d$final_grade_pct
    d$ybc <- if (l == 0) log(y) else (y^l - 1) / l
    fit <- lm(reformulate(rhs, response = "ybc"), d)
    back <- if (l == 0) exp(fitted(fit)) else pmax(l * fitted(fit) + 1, 0)^(1 / l)
    e <- resid(fit); m <- mean(e)
    list(fit = fit, skew = mean((e - m)^3) / mean((e - m)^2)^1.5, rmse = sqrt(mean((y - back)^2)))
  })
  output$bc_stats <- renderUI({
    z <- bc(); tagList(p(strong("Residual skewness: "), fmt(z$skew, 2)),
                       p(strong("RMSE back on the % scale: "), fmt(z$rmse, 3)),
                       note("λ = 1 gives RMSE 9.555. No λ predicts grades better, even though λ near 2 makes residuals more symmetric."))
  })
  output$bc_profile <- renderPlot({
    ggplot(bc_curve, aes(lambda, loglik)) + geom_line(colour = col_main, linewidth = 1) +
      geom_vline(xintercept = input$lambda, colour = col_line, linewidth = 1) + geom_vline(xintercept = 1, linetype = "dashed") +
      labs(x = "λ", y = "Profile log-likelihood", title = "Box-Cox profile likelihood (red: your λ, dashed: no transformation)")
  })
  output$bc_qq <- renderPlot({
    ggplot(data.frame(r = rstandard(bc()$fit)), aes(sample = r)) + stat_qq(size = 0.6, alpha = 0.3) + stat_qq_line(colour = col_line) +
      labs(title = "Normal Q-Q of standardised residuals", x = "Theoretical quantiles", y = "Standardised residual")
  })
  output$bc_hist <- renderPlot({
    ggplot(data.frame(r = rstandard(bc()$fit)), aes(r)) + geom_histogram(bins = 60, fill = col_main, colour = "white") +
      labs(title = "Standardised residuals", x = "Standardised residual", y = "Students")
  })

  # ---- Tests ----
  output$tests_tab <- renderDT(datatable(tests, filter = "top", rownames = FALSE,
    options = list(pageLength = 15, scrollX = TRUE, autoWidth = FALSE)))
}

shinyApp(ui, server)

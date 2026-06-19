# app.R -- self-contained survival dashboard for Posit Connect Cloud
# Deps: shiny, bslib, ggplot2, DT, survival  (all on CRAN)
# No external data files -- a synthetic two-arm trial is generated at startup.

library(shiny)
library(bslib)
library(ggplot2)
library(DT)
library(survival)

# ---- Synthetic data (generated once at startup) -----------------------------
set.seed(2026)
n <- 400
trial <- local({
  arm  <- factor(sample(c("Control", "Treatment"), n, replace = TRUE))
  age  <- round(rnorm(n, mean = 62, sd = 11))
  sex  <- factor(sample(c("F", "M"), n, replace = TRUE))
  # Treatment lowers the hazard; older age raises it
  lp   <- 0.03 * (age - 62) - 0.45 * (arm == "Treatment")
  ttime <- rexp(n, rate = 0.04 * exp(lp))          # event time
  ctime <- rexp(n, rate = 0.02)                    # censoring time
  time  <- pmin(ttime, ctime)
  event <- as.integer(ttime <= ctime)
  data.frame(id = seq_len(n), arm, age, sex,
             time = round(time, 1), event)
})

# ---- UI ----------------------------------------------------------------------
ui <- page_sidebar(
  title = "Survival Dashboard — Connect Cloud demo",
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  sidebar = sidebar(
    title = "Filters",
    selectInput("group", "Stratify Kaplan–Meier by:",
                choices = c("Treatment arm" = "arm", "Sex" = "sex"),
                selected = "arm"),
    sliderInput("age", "Age range (years):",
                min = min(trial$age), max = max(trial$age),
                value = range(trial$age), step = 1),
    checkboxGroupInput("arm_keep", "Include arms:",
                       choices = levels(trial$arm),
                       selected = levels(trial$arm))
  ),
  layout_columns(
    fill = FALSE,
    value_box("Patients", textOutput("n_pts"), theme = "primary"),
    value_box("Events observed", textOutput("n_events"), theme = "secondary"),
    value_box("Median follow-up", textOutput("med_fu"), theme = "secondary")
  ),
  layout_columns(
    card(card_header("Kaplan–Meier estimate"), plotOutput("km", height = 360)),
    card(card_header("Patient-level data"), DTOutput("tbl"))
  )
)

# ---- Server ------------------------------------------------------------------
server <- function(input, output, session) {
  
  filtered <- reactive({
    d <- trial
    d <- d[d$age >= input$age[1] & d$age <= input$age[2], ]
    d <- d[d$arm %in% input$arm_keep, ]
    d$arm <- droplevels(d$arm)
    d
  })
  
  output$n_pts    <- renderText(nrow(filtered()))
  output$n_events <- renderText(sum(filtered()$event))
  output$med_fu   <- renderText(sprintf("%.1f mo", median(filtered()$time)))
  
  output$km <- renderPlot({
    d <- filtered()
    req(nrow(d) > 1)
    f <- as.formula(paste("Surv(time, event) ~", input$group))
    fit <- survfit(f, data = d)
    
    # Build a tidy step-function frame (no survminer dependency)
    strat <- if (is.null(fit$strata)) length(fit$time) else fit$strata
    labs  <- if (is.null(fit$strata)) "All" else names(fit$strata)
    km <- data.frame(time   = fit$time,
                     surv   = fit$surv,
                     strata = rep(labs, strat))
    # prepend t = 0, S = 1 for each stratum
    zero <- data.frame(time = 0, surv = 1, strata = unique(km$strata))
    km <- rbind(zero, km)
    
    ggplot(km, aes(time, surv, colour = strata)) +
      geom_step(linewidth = 1) +
      coord_cartesian(ylim = c(0, 1)) +
      labs(x = "Time (months)", y = "Survival probability", colour = NULL) +
      theme_minimal(base_size = 14) +
      theme(legend.position = "top")
  })
  
  output$tbl <- renderDT({
    datatable(filtered(),
              rownames = FALSE,
              options = list(pageLength = 8, scrollX = TRUE))
  })
}

shinyApp(ui, server)

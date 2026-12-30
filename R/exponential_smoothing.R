library(shiny)
library(readxl)

exponential_smoothing_ui <- function(id) {
  ns <- NS(id)
  tagList(
    sidebarLayout(
      sidebarPanel(
        fileInput(ns("file"), "Upload Excel or CSV file", accept = c(".xlsx", ".xls", ".csv")),
        uiOutput(ns("col_selector")),
        radioButtons(
          ns("alpha_mode"), "Alpha Selection:",
          choices = c("Manual" = "manual", "Auto-search (Best Alpha)" = "auto"),
          selected = "manual"
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'manual'", ns("alpha_mode")),
          sliderInput(ns("alpha"), "Smoothing parameter (Alpha):", min = 0.01, max = 0.99, value = 0.2, step = 0.01)
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'auto'", ns("alpha_mode")),
          selectInput(ns("kriter"), "Optimization Criterion:", choices = c("MAD", "MSE", "MAPE"), selected = "MSE")
        ),
        radioButtons(
          ns("init_type"), "Initial Level (F1 / L0):",
          choices = c("Regression Intercept" = "regression",
                      "Manual Entry" = "manual",
                      "First Period Actual (D1)" = "d1"),
          selected = "regression"
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'manual'", ns("init_type")),
          numericInput(ns("manual_l0"), "Initial Level (L0):", value = 100)
        )
      ),
      mainPanel(
        h3(textOutput(ns("forecast_title"))),
        plotOutput(ns("forecast_plot")),
        hr(),
        h4("Parameters & Initial Value"),
        tableOutput(ns("params_table")),
        hr(),
        h4("Error Measures"),
        tableOutput(ns("error_measures_table")),
        hr(),
        h4("Forecasts by Period"),
        tableOutput(ns("period_table"))
      )
    )
  )
}

exponential_smoothing_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    raw_data <- reactive({
      req(input$file)
      ext <- tolower(tools::file_ext(input$file$name))
      if (ext == "csv") read.csv(input$file$datapath, stringsAsFactors = FALSE)
      else read_excel(input$file$datapath)
    })
    
    output$col_selector <- renderUI({
      req(raw_data())
      cols <- names(raw_data())
      selected_col <- grep("demand|talep|satis", cols, ignore.case = TRUE, value = TRUE)
      if (length(selected_col) == 0) selected_col <- cols[1]
      selectInput(session$ns("demand_col"), "Select Series (Column):", choices = cols, selected = selected_col[1])
    })
    
    demand_vector <- reactive({
      req(raw_data(), input$demand_col)
      na.omit(as.numeric(raw_data()[[input$demand_col]]))
    })
    
    init_level <- reactive({
      req(demand_vector())
      d <- demand_vector()
      if (input$init_type == "regression") as.numeric(coef(lm(d ~ seq_along(d)))[1])
      else if (input$init_type == "manual") input$manual_l0
      else d[1]
    })
    
    run_ses <- function(d, alpha, L0) {
      N_len <- length(d)
      F_vals <- numeric(N_len)
      F_vals[1] <- L0
      for (t in 2:N_len) F_vals[t] <- alpha * d[t - 1] + (1 - alpha) * F_vals[t - 1]
      next_f <- alpha * d[N_len] + (1 - alpha) * F_vals[N_len]
      list(F_vals = F_vals, next_f = next_f)
    }
    
    effective_alpha <- reactive({
      req(demand_vector(), init_level())
      if (input$alpha_mode == "manual") return(input$alpha)
      d <- demand_vector(); L0 <- init_level()
      obj_fn <- function(a) {
        F_vals <- run_ses(d, a, L0)$F_vals
        e <- F_vals - d
        if (input$kriter == "MAD") mean(abs(e))
        else if (input$kriter == "MSE") mean(e^2)
        else mean(abs(e / d)) * 100
      }
      optimize(obj_fn, interval = c(0.01, 0.99))$minimum
    })
    
    sonuc <- reactive({
      req(demand_vector(), effective_alpha(), init_level())
      d <- demand_vector(); alpha <- effective_alpha(); L0 <- init_level()
      res <- run_ses(d, alpha, L0)
      list(d = d, F_vals = res$F_vals, next_f = res$next_f, alpha = alpha, L0 = L0)
    })
    
    output$forecast_title <- renderText({
      req(sonuc())
      s <- sonuc()
      paste0("Simple Exponential Smoothing (Alpha = ", round(s$alpha, 3), ") - Next-Period Forecast: ", sprintf("%.2f", s$next_f))
    })
    
    output$params_table <- renderTable({
      req(sonuc())
      s <- sonuc()
      data.frame(Parameter = c("Alpha", "Initial Level (L0)"), Value = round(c(s$alpha, s$L0), 4))
    })
    
    output$forecast_plot <- renderPlot({
      req(sonuc())
      s <- sonuc(); d <- s$d; F_vals <- s$F_vals; n_total <- length(d)
      y_min <- min(c(d, F_vals, s$next_f), na.rm = TRUE) * 0.95
      y_max <- max(c(d, F_vals, s$next_f), na.rm = TRUE) * 1.05
      plot(1:n_total, d, type = "o", pch = 16, col = "#555555",
           xlab = "Period", ylab = "Demand", ylim = c(y_min, y_max),
           main = paste0("Actual Demand and SES (Alpha = ", round(s$alpha, 3), ") Forecast"), xlim = c(1, n_total + 1))
      lines(1:n_total, F_vals, type = "o", pch = 17, col = "#2b7bba", lty = 2)
      points(n_total + 1, s$next_f, pch = 17, col = "#b85324", cex = 1.6)
      legend("topleft", legend = c("Actual Demand", "Forecast", "Next-Period Forecast"),
             col = c("#555555", "#2b7bba", "#b85324"), pch = c(16, 17, 17), lty = c(1, 2, NA), bty = "n")
    })
    
    output$error_measures_table <- renderTable({
      req(sonuc())
      s <- sonuc(); d <- s$d; F_vals <- s$F_vals; e <- F_vals - d
      data.frame(
        Measure = c("MAD", "MSE", "MAPE (%)"),
        Value = round(c(mean(abs(e)), mean(e^2), mean(abs(e / d)) * 100), 2),
        "Periods Evaluated" = rep(paste0("1-", length(d)), 3),
        check.names = FALSE
      )
    })
    
    output$period_table <- renderTable({
      req(sonuc())
      d <- sonuc()$d; F_vals <- sonuc()$F_vals; e <- F_vals - d
      data.frame(
        Period = 1:length(d),
        "Demand (D)" = sprintf("%.2f", d),
        "Forecast (F)" = sprintf("%.2f", F_vals),
        "Error (e = F - D)" = sprintf("%.2f", e),
        check.names = FALSE
      )
    })
  })
}


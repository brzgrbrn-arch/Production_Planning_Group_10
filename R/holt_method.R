library(shiny)
library(readxl)

holt_method_ui <- function(id) {
  ns <- NS(id)
  tagList(
    sidebarLayout(
      sidebarPanel(
        fileInput(ns("file"), "Upload Excel or CSV file", accept = c(".xlsx", ".xls", ".csv")),
        uiOutput(ns("col_selector")),
        radioButtons(
          ns("param_mode"), "Parameter Selection:",
          choices = c("Manual" = "manual", "Auto-search (Best Alpha & Beta)" = "auto"),
          selected = "manual"
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'manual'", ns("param_mode")),
          sliderInput(ns("alpha"), "Level smoothing (Alpha):", min = 0.01, max = 0.99, value = 0.3, step = 0.01),
          sliderInput(ns("beta"), "Trend smoothing (Beta):", min = 0.01, max = 0.99, value = 0.2, step = 0.01)
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'auto'", ns("param_mode")),
          selectInput(ns("kriter"), "Optimization Criterion:", choices = c("MAD", "MSE", "MAPE"), selected = "MSE")
        ),
        radioButtons(
          ns("init_mode"), "Initialization Method:",
          choices = c("Regression (Linear Fit)" = "regression",
                      "Manual Entry (L0 & T0)" = "manual"),
          selected = "regression"
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'manual'", ns("init_mode")),
          numericInput(ns("manual_l0"), "Initial Level (L0):", value = 100),
          numericInput(ns("manual_t0"), "Initial Slope / Trend (T0):", value = 5)
        ),
        numericInput(ns("horizon"), "Forecast periods ahead (m):", value = 1, min = 1, max = 12, step = 1)
      ),
      mainPanel(
        h3(textOutput(ns("forecast_title"))),
        plotOutput(ns("forecast_plot")),
        hr(),
        h4("Initial Values & Parameters"),
        tableOutput(ns("params_table")),
        hr(),
        h4("Error Measures"),
        tableOutput(ns("error_measures_table")),
        hr(),
        h4("Components & Forecasts by Period"),
        tableOutput(ns("period_table"))
      )
    )
  )
}

holt_method_server <- function(id) {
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
    
    init_vals <- reactive({
      req(demand_vector())
      d <- demand_vector()
      if (input$init_mode == "regression") {
        fit <- lm(d ~ seq_along(d))
        list(L0 = as.numeric(coef(fit)[1]), T0 = as.numeric(coef(fit)[2]))
      } else {
        list(L0 = input$manual_l0, T0 = input$manual_t0)
      }
    })
    
    run_holt <- function(d, alpha, beta, L0, T0) {
      N_len <- length(d)
      L <- numeric(N_len); T_trend <- numeric(N_len); F_vals <- numeric(N_len)
      F_vals[1] <- L0 + T0
      L[1] <- alpha * d[1] + (1 - alpha) * (L0 + T0)
      T_trend[1] <- beta * (L[1] - L0) + (1 - beta) * T0
      if (N_len >= 2) {
        for (t in 2:N_len) {
          F_vals[t] <- L[t - 1] + T_trend[t - 1]
          L[t] <- alpha * d[t] + (1 - alpha) * (L[t - 1] + T_trend[t - 1])
          T_trend[t] <- beta * (L[t] - L[t - 1]) + (1 - beta) * T_trend[t - 1]
        }
      }
      list(L = L, T_trend = T_trend, F_vals = F_vals)
    }
    
    effective_params <- reactive({
      req(demand_vector(), init_vals())
      if (input$param_mode == "manual") return(list(alpha = input$alpha, beta = input$beta))
      d <- demand_vector(); iv <- init_vals()
      obj_fn <- function(par) {
        res <- run_holt(d, par[1], par[2], iv$L0, iv$T0)
        e <- res$F_vals - d
        if (input$kriter == "MAD") mean(abs(e))
        else if (input$kriter == "MSE") mean(e^2)
        else mean(abs(e / d)) * 100
      }
      opt <- optim(c(0.3, 0.2), obj_fn, method = "L-BFGS-B", lower = c(0.01, 0.01), upper = c(0.99, 0.99))
      list(alpha = opt$par[1], beta = opt$par[2])
    })
    
    sonuc <- reactive({
      req(demand_vector(), effective_params(), init_vals())
      d <- demand_vector(); ep <- effective_params(); iv <- init_vals(); m <- input$horizon
      res <- run_holt(d, ep$alpha, ep$beta, iv$L0, iv$T0)
      N_len <- length(d)
      future_forecasts <- res$L[N_len] + (1:m) * res$T_trend[N_len]
      list(d = d, L = res$L, T_trend = res$T_trend, F_vals = res$F_vals,
           future_forecasts = future_forecasts, L0 = iv$L0, T0 = iv$T0,
           alpha = ep$alpha, beta = ep$beta, m = m)
    })
    
    output$forecast_title <- renderText({
      req(sonuc())
      s <- sonuc()
      paste0("Holt's Method - Next-Period Forecast: ", sprintf("%.2f", s$future_forecasts[1]))
    })
    
    output$params_table <- renderTable({
      req(sonuc())
      s <- sonuc()
      data.frame(
        Parameter = c("Alpha (Level)", "Beta (Trend)", "Initial Level (L0)", "Initial Slope (T0)"),
        Value = round(c(s$alpha, s$beta, s$L0, s$T0), 4)
      )
    })
    
    output$forecast_plot <- renderPlot({
      req(sonuc())
      s <- sonuc(); d <- s$d; F_vals <- s$F_vals; m <- s$m; N_len <- length(d); future_f <- s$future_forecasts
      all_vals <- c(d, F_vals, future_f)
      plot(1:N_len, d, type = "o", pch = 16, col = "#555555",
           xlab = "Period", ylab = "Demand",
           ylim = c(min(all_vals, na.rm = TRUE) * 0.95, max(all_vals, na.rm = TRUE) * 1.05),
           xlim = c(1, N_len + m), main = "Holt's Linear Trend Forecast")
      lines(1:N_len, F_vals, type = "o", pch = 17, col = "#2b7bba", lty = 2)
      points((N_len + 1):(N_len + m), future_f, pch = 17, col = "#b85324", cex = 1.4)
      lines(N_len:(N_len + m), c(F_vals[N_len], future_f), col = "#b85324", lty = 3, lwd = 1.8)
      legend("topleft", legend = c("Actual Demand", "In-Sample Forecast", "Future Forecast"),
             col = c("#555555", "#2b7bba", "#b85324"), pch = c(16, 17, 17), lty = c(1, 2, 3), bty = "n")
    })
    
    output$error_measures_table <- renderTable({
      req(sonuc())
      s <- sonuc(); d <- s$d; e <- s$F_vals - d
      data.frame(
        Measure = c("MAD", "MSE", "MAPE (%)"),
        Value = round(c(mean(abs(e)), mean(e^2), mean(abs(e / d)) * 100), 2),
        "Periods Evaluated" = rep(paste0("1-", length(d)), 3),
        check.names = FALSE
      )
    })
    
    output$period_table <- renderTable({
      req(sonuc())
      s <- sonuc(); d <- s$d; e <- s$F_vals - d
      data.frame(
        Period = 1:length(d),
        "Demand (D)" = sprintf("%.2f", d),
        "Level (L)" = sprintf("%.2f", s$L),
        "Trend (T)" = sprintf("%.2f", s$T_trend),
        "Forecast (F)" = sprintf("%.2f", s$F_vals),
        "Error (e)" = sprintf("%.2f", e),
        check.names = FALSE
      )
    })
  })
}

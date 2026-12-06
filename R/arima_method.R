library(shiny)
library(readxl)
library(forecast)

arima_method_ui <- function(id) {
  ns <- NS(id)
  tagList(
    sidebarLayout(
      sidebarPanel(
        fileInput(ns("file"), "Upload Excel or CSV file", accept = c(".xlsx", ".xls", ".csv")),
        uiOutput(ns("col_selector")),
        numericInput(ns("freq"), "Time Series Frequency (1 = Non-seasonal, 4 = Quarterly, 12 = Monthly):",
                     value = 4, min = 1, max = 52, step = 1),
        radioButtons(
          ns("model_mode"), "Model Selection:",
          choices = c("Auto-search (auto.arima)" = "auto",
                      "Manual (AR / MA / ARMA / ARIMA)" = "manual"),
          selected = "auto"
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'auto'", ns("model_mode")),
          checkboxInput(ns("seasonal_chk"), "Include Seasonal ARIMA search", value = TRUE)
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'manual'", ns("model_mode")),
          selectInput(ns("bj_type"), "Box-Jenkins Model Type:",
                      choices = c("AR(p)" = "ar", "MA(q)" = "ma", "ARMA(p,q)" = "arma", "ARIMA(p,d,q)" = "arima")),
          conditionalPanel(
            condition = sprintf("input['%s'] == 'ar' || input['%s'] == 'arma' || input['%s'] == 'arima'", ns("bj_type"), ns("bj_type"), ns("bj_type")),
            numericInput(ns("p_val"), "AR order (p):", value = 1, min = 0, max = 5, step = 1)
          ),
          conditionalPanel(
            condition = sprintf("input['%s'] == 'arima'", ns("bj_type")),
            numericInput(ns("d_val"), "Differencing order (d):", value = 1, min = 0, max = 2, step = 1)
          ),
          conditionalPanel(
            condition = sprintf("input['%s'] == 'ma' || input['%s'] == 'arma' || input['%s'] == 'arima'", ns("bj_type"), ns("bj_type"), ns("bj_type")),
            numericInput(ns("q_val"), "MA order (q):", value = 1, min = 0, max = 5, step = 1)
          )
        ),
        numericInput(ns("horizon"), "Periods ahead to forecast (h):", value = 4, min = 1, max = 24, step = 1)
      ),
      mainPanel(
        h3(textOutput(ns("forecast_title"))),
        plotOutput(ns("forecast_plot")),
        hr(),
        h4("ACF and PACF Correlograms"),
        fluidRow(
          column(6, plotOutput(ns("acf_plot"))),
          column(6, plotOutput(ns("pacf_plot")))
        ),
        hr(),
        h4("Model Summary & Parameter Estimates"),
        verbatimTextOutput(ns("model_summary")),
        hr(),
        h4("Error Measures"),
        tableOutput(ns("error_measures_table")),
        hr(),
        h4("Future Forecasts (with 80% and 95% Confidence Intervals)"),
        tableOutput(ns("future_table")),
        hr(),
        h4("In-Sample Fits and Residuals by Period"),
        tableOutput(ns("period_table"))
      )
    )
  )
}

arima_method_server <- function(id) {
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
    
    ts_data <- reactive({
      req(demand_vector(), input$freq)
      ts(demand_vector(), frequency = input$freq)
    })
    
    sonuc <- reactive({
      req(ts_data(), input$horizon)
      y_ts <- ts_data(); d <- as.numeric(y_ts); h <- input$horizon
      
      if (input$model_mode == "auto") {
        fit <- auto.arima(y_ts, seasonal = input$seasonal_chk)
      } else {
        p <- if (input$bj_type %in% c("ar", "arma", "arima")) input$p_val else 0
        d_ord <- if (input$bj_type == "arima") input$d_val else 0
        q <- if (input$bj_type %in% c("ma", "arma", "arima")) input$q_val else 0
        fit <- Arima(y_ts, order = c(p, d_ord, q))
      }
      
      fc <- forecast(fit, h = h)
      list(d = d, y_ts = y_ts, fit = fit, fc = fc,
           F_vals = as.numeric(fitted(fit)), future_f = as.numeric(fc$mean), h = h)
    })
    
    output$forecast_title <- renderText({
      req(sonuc())
      s <- sonuc()
      paste0("Model: ", forecast:::arima.string(s$fit), " - Next Period Forecast: ", sprintf("%.2f", s$future_f[1]))
    })
    
    output$forecast_plot <- renderPlot({
      req(sonuc())
      s <- sonuc(); d <- s$d; F_vals <- s$F_vals; h <- s$h; N_len <- length(d); future_f <- s$future_f
      all_vals <- c(d, F_vals, future_f)
      plot(1:N_len, d, type = "o", pch = 16, col = "#555555",
           xlab = "Period", ylab = "Demand",
           ylim = c(min(all_vals, na.rm = TRUE) * 0.92, max(all_vals, na.rm = TRUE) * 1.08),
           xlim = c(1, N_len + h),
           main = paste0("Box-Jenkins Forecast (", forecast:::arima.string(s$fit), ")"))
      lines(1:N_len, F_vals, type = "o", pch = 17, col = "#2b7bba", lty = 2)
      points((N_len + 1):(N_len + h), future_f, pch = 17, col = "#b85324", cex = 1.4)
      lines(N_len:(N_len + h), c(F_vals[N_len], future_f), col = "#b85324", lty = 3, lwd = 1.8)
      legend("topleft", legend = c("Actual Demand", "Fitted", "Future Forecast"),
             col = c("#555555", "#2b7bba", "#b85324"), pch = c(16, 17, 17), lty = c(1, 2, 3), bty = "n")
    })
    
    output$acf_plot <- renderPlot({
      req(ts_data())
      acf(as.numeric(ts_data()), main = "ACF (Autocorrelation Function)")
    })
    
    output$pacf_plot <- renderPlot({
      req(ts_data())
      pacf(as.numeric(ts_data()), main = "PACF (Partial Autocorrelation)")
    })
    
    output$model_summary <- renderPrint({
      req(sonuc())
      summary(sonuc()$fit)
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
    
    output$future_table <- renderTable({
      req(sonuc())
      s <- sonuc(); N_len <- length(s$d); h <- s$h; fc <- s$fc
      data.frame(
        Period = (N_len + 1):(N_len + h),
        "Point Forecast" = round(as.numeric(fc$mean), 2),
        "Lo 80" = round(as.numeric(fc$lower[, 1]), 2),
        "Hi 80" = round(as.numeric(fc$upper[, 1]), 2),
        "Lo 95" = round(as.numeric(fc$lower[, 2]), 2),
        "Hi 95" = round(as.numeric(fc$upper[, 2]), 2),
        check.names = FALSE
      )
    })
    
    output$period_table <- renderTable({
      req(sonuc())
      s <- sonuc(); d <- s$d; e <- s$F_vals - d
      data.frame(
        Period = 1:length(d),
        "Demand (D)" = sprintf("%.2f", d),
        "Fitted (F)" = sprintf("%.2f", s$F_vals),
        "Error (e)" = sprintf("%.2f", e),
        check.names = FALSE
      )
    })
  })
}
library(shiny)
library(readxl)

weighted_moving_average_ui <- function(id) {
  ns <- NS(id)
  tagList(
    sidebarLayout(
      sidebarPanel(
        fileInput(ns("file"), "Upload Excel or CSV file", accept = c(".xlsx", ".xls", ".csv")),
        uiOutput(ns("col_selector")),
        numericInput(ns("n_val"), "N (Number of periods):", value = 3, min = 2, max = 10, step = 1),
        radioButtons(
          ns("w_mode"),
          "Weight Selection:",
          choices = c("Manual weights" = "manual", "Auto-search (optimize weights)" = "auto"),
          selected = "manual"
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'manual'", ns("w_mode")),
          uiOutput(ns("weights_ui")),
          helpText("Weights are automatically normalized so their sum equals 1.")
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'auto'", ns("w_mode")),
          selectInput(ns("kriter"), "Optimization Criterion:", choices = c("MAD", "MSE", "MAPE"), selected = "MSE")
        )
      ),
      mainPanel(
        h3(textOutput(ns("forecast_title"))),
        plotOutput(ns("forecast_plot")),
        hr(),
        h4("Used Weights (Oldest t-N to Most Recent t-1)"),
        tableOutput(ns("weights_table")),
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

weighted_moving_average_server <- function(id) {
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
    
    output$weights_ui <- renderUI({
      req(input$n_val)
      n <- input$n_val; ns <- session$ns
      tagList(
        h5("Weights (from oldest t-N to most recent t-1):"),
        lapply(1:n, function(i) {
          numericInput(ns(paste0("w_", i)), paste0("Weight for t-", n - i + 1, ":"),
                       value = round(i / sum(1:n), 2), min = 0, step = 0.05)
        })
      )
    })
    
    demand_vector <- reactive({
      req(raw_data(), input$demand_col)
      na.omit(as.numeric(raw_data()[[input$demand_col]]))
    })
    
    parsed_weights <- reactive({
      req(demand_vector(), input$n_val)
      d <- demand_vector(); n <- input$n_val; N_len <- length(d)
      
      if (input$w_mode == "manual") {
        w <- sapply(1:n, function(i) {
          val <- input[[paste0("w_", i)]]
          if (is.null(val)) 1 / n else as.numeric(val)
        })
        if (sum(w) == 0) rep(1 / n, n) else w / sum(w)
      } else {
        if (n >= N_len) return(rep(1 / n, n))
        obj_fn <- function(par) {
          w <- exp(par) / sum(exp(par))
          F_vals <- sapply((n + 1):N_len, function(t) sum(d[(t - n):(t - 1)] * w))
          e <- F_vals - d[(n + 1):N_len]
          if (input$kriter == "MAD") mean(abs(e))
          else if (input$kriter == "MSE") mean(e^2)
          else mean(abs(e / d[(n + 1):N_len])) * 100
        }
        opt <- optim(rep(0, n), obj_fn, method = "Nelder-Mead")
        exp(opt$par) / sum(exp(opt$par))
      }
    })
    
    sonuc <- reactive({
      req(demand_vector(), input$n_val, parsed_weights())
      d <- demand_vector(); n <- input$n_val; w <- parsed_weights(); N_len <- length(d)
      F_vals <- rep(NA, N_len)
      if (n < N_len) {
        for (t in (n + 1):N_len) F_vals[t] <- sum(d[(t - n):(t - 1)] * w)
      }
      next_f <- sum(tail(d, n) * w)
      list(d = d, F_vals = F_vals, next_f = next_f, n = n, w = w)
    })
    
    output$forecast_title <- renderText({
      req(sonuc())
      s <- sonuc()
      paste0("WMA(", s$n, ") - Next-Period Forecast: ", sprintf("%.2f", s$next_f))
    })
    
    output$weights_table <- renderTable({
      req(sonuc())
      s <- sonuc()
      data.frame(
        Lag = paste0("t-", s$n:1),
        Weight = round(s$w, 4)
      )
    })
    
    output$forecast_plot <- renderPlot({
      req(sonuc())
      s <- sonuc(); d <- s$d; F_vals <- s$F_vals; n_total <- length(d)
      y_min <- min(c(d, F_vals, s$next_f), na.rm = TRUE) * 0.95
      y_max <- max(c(d, F_vals, s$next_f), na.rm = TRUE) * 1.05
      plot(1:n_total, d, type = "o", pch = 16, col = "#555555",
           xlab = "Period", ylab = "Demand", ylim = c(y_min, y_max),
           main = paste0("Actual Demand and WMA(", s$n, ") Forecast"), xlim = c(1, n_total + 1))
      lines(1:n_total, F_vals, type = "o", pch = 17, col = "#2b7bba", lty = 2)
      points(n_total + 1, s$next_f, pch = 17, col = "#b85324", cex = 1.6)
      legend("topleft", legend = c("Actual Demand", "Forecast", "Next-Period Forecast"),
             col = c("#555555", "#2b7bba", "#b85324"), pch = c(16, 17, 17), lty = c(1, 2, NA), bty = "n")
    })
    
    output$error_measures_table <- renderTable({
      req(sonuc())
      s <- sonuc(); d <- s$d; F_vals <- s$F_vals; n_val <- s$n; N_len <- length(d)
      if (n_val >= N_len) return(NULL)
      idx <- (n_val + 1):N_len; e <- F_vals[idx] - d[idx]
      data.frame(
        Measure = c("MAD", "MSE", "MAPE (%)"),
        Value = round(c(mean(abs(e)), mean(e^2), mean(abs(e / d[idx])) * 100), 2),
        "Periods Evaluated" = rep(paste0(n_val + 1, "-", N_len), 3),
        check.names = FALSE
      )
    })
    
    output$period_table <- renderTable({
      req(sonuc())
      d <- sonuc()$d; F_vals <- sonuc()$F_vals; e <- F_vals - d
      data.frame(
        Period = 1:length(d),
        "Demand (D)" = sprintf("%.2f", d),
        "Forecast (F)" = ifelse(is.na(F_vals), "", sprintf("%.2f", F_vals)),
        "Error (e = F - D)" = ifelse(is.na(e), "", sprintf("%.2f", e)),
        check.names = FALSE
      )
    })
  })
}

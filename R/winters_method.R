library(shiny)
library(readxl)

winters_method_ui <- function(id) {
  ns <- NS(id)
  tagList(
    sidebarLayout(
      sidebarPanel(
        fileInput(ns("file"), "Upload Excel or CSV file", accept = c(".xlsx", ".xls", ".csv")),
        uiOutput(ns("col_selector")),
        numericInput(ns("season_len"), "Season length (m - e.g., 4 or 12):", value = 4, min = 2, max = 52, step = 1),
        radioButtons(
          ns("param_mode"), "Parameter Selection:",
          choices = c("Manual" = "manual", "Auto-search (Best Alpha, Beta, Gamma)" = "auto"),
          selected = "manual"
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'manual'", ns("param_mode")),
          sliderInput(ns("alpha"), "Level smoothing (Alpha):", min = 0.01, max = 0.99, value = 0.2, step = 0.01),
          sliderInput(ns("beta"), "Trend smoothing (Beta):", min = 0.01, max = 0.99, value = 0.1, step = 0.01),
          sliderInput(ns("gamma"), "Seasonal smoothing (Gamma):", min = 0.01, max = 0.99, value = 0.1, step = 0.01)
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'auto'", ns("param_mode")),
          selectInput(ns("kriter"), "Optimization Criterion:", choices = c("MAD", "MSE", "MAPE"), selected = "MSE")
        ),
        radioButtons(
          ns("init_mode"), "Initial Level & Slope:",
          choices = c("Regression (Linear Fit)" = "regression",
                      "Manual Entry (L0 & T0)" = "manual"),
          selected = "regression"
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'manual'", ns("init_mode")),
          numericInput(ns("manual_l0"), "Initial Level (L0):", value = 100),
          numericInput(ns("manual_t0"), "Initial Slope / Trend (T0):", value = 5)
        ),
        numericInput(ns("horizon"), "Periods ahead to forecast:", value = 4, min = 1, max = 24, step = 1)
      ),
      mainPanel(
        h3(textOutput(ns("forecast_title"))),
        plotOutput(ns("forecast_plot")),
        hr(),
        h4("Parameters & Initial Values"),
        tableOutput(ns("init_table")),
        hr(),
        h4("Error Measures"),
        tableOutput(ns("error_measures_table")),
        hr(),
        h4("Winter's Components & Forecasts by Period"),
        tableOutput(ns("period_table"))
      )
    )
  )
}

winters_method_server <- function(id) {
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
      req(demand_vector(), input$season_len)
      d <- demand_vector(); m <- input$season_len; N_len <- length(d); t_vec <- 1:N_len
      if (input$init_mode == "regression") {
        fit <- lm(d ~ t_vec)
        L0 <- as.numeric(coef(fit)[1])
        T0 <- as.numeric(coef(fit)[2])
      } else {
        L0 <- input$manual_l0
        T0 <- input$manual_t0
      }
      trend_init <- pmax(L0 + T0 * t_vec, 1e-6)
      raw_ratios <- d / trend_init
      season_idx <- ((0:(N_len - 1)) %% m) + 1
      S_init <- numeric(m)
      for (s in 1:m) S_init[s] <- mean(raw_ratios[season_idx == s], na.rm = TRUE)
      S_init <- S_init * (m / sum(S_init))
      list(L0 = L0, T0 = T0, S_init = S_init)
    })
    
    run_winters <- function(d, m, alpha, beta, gamma, L0, T0, S_init) {
      N_len <- length(d)
      L <- numeric(N_len); Tr <- numeric(N_len); F_vals <- numeric(N_len)
      S_vec <- numeric(N_len + m); S_vec[1:m] <- S_init
      for (t in 1:N_len) {
        prev_L <- if (t == 1) L0 else L[t - 1]
        prev_T <- if (t == 1) T0 else Tr[t - 1]
        prev_S <- S_vec[t]
        F_vals[t] <- (prev_L + prev_T) * prev_S
        L[t] <- alpha * (d[t] / prev_S) + (1 - alpha) * (prev_L + prev_T)
        Tr[t] <- beta * (L[t] - prev_L) + (1 - beta) * prev_T
        S_vec[t + m] <- gamma * (d[t] / pmax(L[t], 1e-6)) + (1 - gamma) * prev_S
      }
      list(L = L, Tr = Tr, S_vec = S_vec, F_vals = F_vals)
    }
    
    effective_params <- reactive({
      req(demand_vector(), input$season_len, init_vals())
      if (input$param_mode == "manual") {
        return(list(alpha = input$alpha, beta = input$beta, gamma = input$gamma))
      }
      d <- demand_vector(); m <- input$season_len; iv <- init_vals()
      obj_fn <- function(par) {
        res <- run_winters(d, m, par[1], par[2], par[3], iv$L0, iv$T0, iv$S_init)
        e <- res$F_vals - d
        if (input$kriter == "MAD") mean(abs(e))
        else if (input$kriter == "MSE") mean(e^2)
        else mean(abs(e / d)) * 100
      }
      opt <- optim(c(0.2, 0.1, 0.1), obj_fn, method = "L-BFGS-B",
                   lower = c(0.01, 0.01, 0.01), upper = c(0.99, 0.99, 0.99))
      list(alpha = opt$par[1], beta = opt$par[2], gamma = opt$par[3])
    })
    
    sonuc <- reactive({
      req(demand_vector(), input$season_len, effective_params(), init_vals())
      d <- demand_vector(); m <- input$season_len; h <- input$horizon; N_len <- length(d)
      ep <- effective_params(); iv <- init_vals()
      res <- run_winters(d, m, ep$alpha, ep$beta, ep$gamma, iv$L0, iv$T0, iv$S_init)
      
      future_forecasts <- numeric(h)
      for (k in 1:h) {
        season_pos <- N_len + ((k - 1) %% m) + 1
        future_forecasts[k] <- (res$L[N_len] + k * res$Tr[N_len]) * res$S_vec[season_pos]
      }
      
      list(d = d, L = res$L, Tr = res$Tr, S_used = res$S_vec[1:N_len],
           F_vals = res$F_vals, future_forecasts = future_forecasts,
           L0 = iv$L0, T0 = iv$T0, S_init = iv$S_init,
           alpha = ep$alpha, beta = ep$beta, gamma = ep$gamma, m = m, h = h)
    })
    
    output$forecast_title <- renderText({
      req(sonuc())
      s <- sonuc()
      paste0("Winter's Method - Next Period Forecast: ", sprintf("%.2f", s$future_forecasts[1]))
    })
    
    output$init_table <- renderTable({
      req(sonuc())
      s <- sonuc()
      data.frame(
        Parameter = c("Alpha (Level)", "Beta (Trend)", "Gamma (Seasonal)",
                      "Initial Level (L0)", "Initial Slope (T0)", paste0("Initial S", 1:s$m)),
        Value = round(c(s$alpha, s$beta, s$gamma, s$L0, s$T0, s$S_init), 4)
      )
    })
    
    output$forecast_plot <- renderPlot({
      req(sonuc())
      s <- sonuc(); d <- s$d; F_vals <- s$F_vals; h <- s$h; N_len <- length(d); future_f <- s$future_forecasts
      all_vals <- c(d, F_vals, future_f)
      plot(1:N_len, d, type = "o", pch = 16, col = "#555555",
           xlab = "Period", ylab = "Demand",
           ylim = c(min(all_vals, na.rm = TRUE) * 0.92, max(all_vals, na.rm = TRUE) * 1.08),
           xlim = c(1, N_len + h), main = "Winter's Multiplicative Method Forecast")
      lines(1:N_len, F_vals, type = "o", pch = 17, col = "#2b7bba", lty = 2)
      points((N_len + 1):(N_len + h), future_f, pch = 17, col = "#b85324", cex = 1.4)
      lines(N_len:(N_len + h), c(F_vals[N_len], future_f), col = "#b85324", lty = 3, lwd = 1.8)
      legend("topleft", legend = c("Actual Demand", "Winter's Forecast", "Future Forecast"),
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
        "Trend (T)" = sprintf("%.2f", s$Tr),
        "Seasonal (S_t)" = sprintf("%.4f", s$S_used),
        "Forecast (F)" = sprintf("%.2f", s$F_vals),
        "Error (e)" = sprintf("%.2f", e),
        check.names = FALSE
      )
    })
  })
}


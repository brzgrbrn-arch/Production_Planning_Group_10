library(shiny)
library(readxl)

moving_average_ui <- function(id) {
  ns <- NS(id)
  tagList(
    sidebarLayout(
      sidebarPanel(
        fileInput(ns("file"), "Upload Excel or CSV file", accept = c(".xlsx", ".xls", ".csv")),
        uiOutput(ns("col_selector")),
        radioButtons(
          ns("n_choice_type"),
          "How should N be chosen?",
          choices = c("Manual (choose N)" = "manual", "Auto-search (find best N)" = "auto"),
          selected = "manual"
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'manual'", ns("n_choice_type")),
          numericInput(ns("manual_n"), "N (number of past periods):", value = 3, min = 1, step = 1)
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'auto'", ns("n_choice_type")),
          selectInput(ns("kriter"), "Optimization Criterion:", choices = c("MAD", "MSE", "MAPE"), selected = "MAD"),
          numericInput(ns("max_search_n"), "Max N to search:", value = 8, min = 2, max = 20)
        )
      ),
      mainPanel(
        h3(textOutput(ns("forecast_title"))),
        plotOutput(ns("forecast_plot")),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'auto'", ns("n_choice_type")),
          hr(),
          h4("Optimization Results"),
          plotOutput(ns("best_n_plot")),
          tableOutput(ns("n_tablo"))
        ),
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

moving_average_server <- function(id) {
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
    
    arama <- reactive({
      req(demand_vector())
      d <- demand_vector()
      N_len <- length(d)
      max_limit <- min(input$max_search_n, N_len - 2)
      
      res_list <- lapply(1:max_limit, function(cur_n) {
        F_vals <- rep(NA, N_len)
        for (t in (cur_n + 1):N_len) F_vals[t] <- mean(d[(t - cur_n):(t - 1)])
        val_idx <- (cur_n + 1):N_len
        e <- F_vals[val_idx] - d[val_idx]
        data.frame(N = cur_n, MAD = mean(abs(e)), MSE = mean(e^2), MAPE = mean(abs(e / d[val_idx])) * 100)
      })
      do.call(rbind, res_list)
    })
    
    secilen_N <- reactive({
      req(arama(), input$kriter)
      tab <- arama()
      tab$N[which.min(tab[[input$kriter]])]
    })
    
    effective_n <- reactive({
      if (input$n_choice_type == "manual") { req(input$manual_n); input$manual_n }
      else { req(secilen_N()); secilen_N() }
    })
    
    sonuc <- reactive({
      req(demand_vector(), effective_n())
      d <- demand_vector()
      n_val <- effective_n()
      N_len <- length(d)
      F_vals <- rep(NA, N_len)
      if (n_val < N_len) {
        for (t in (n_val + 1):N_len) F_vals[t] <- mean(d[(t - n_val):(t - 1)])
      }
      next_f <- mean(tail(d, n_val))
      list(d = d, F_vals = F_vals, next_f = next_f, n = n_val)
    })
    
    output$forecast_title <- renderText({
      req(sonuc())
      s <- sonuc()
      paste0("MA(", s$n, ") - Next-Period Forecast: ", sprintf("%.2f", s$next_f))
    })
    
    output$forecast_plot <- renderPlot({
      req(sonuc())
      s <- sonuc(); d <- s$d; F_vals <- s$F_vals; n_total <- length(d)
      y_min <- min(c(d, F_vals, s$next_f), na.rm = TRUE) * 0.95
      y_max <- max(c(d, F_vals, s$next_f), na.rm = TRUE) * 1.05
      plot(1:n_total, d, type = "o", pch = 16, col = "#555555",
           xlab = "Period", ylab = "Demand", ylim = c(y_min, y_max),
           main = paste0("Actual Demand and MA(", s$n, ") Forecast"), xlim = c(1, n_total + 1))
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
    
    output$best_n_plot <- renderPlot({
      req(arama(), secilen_N(), input$kriter)
      tablo <- arama(); k <- input$kriter
      renk <- ifelse(tablo$N == secilen_N(), "#B4501E", "#9DB4CF")
      barplot(tablo[[k]], names.arg = tablo$N, col = renk, border = NA,
              xlab = "N", ylab = k, main = paste0("Best N by ", k, " = ", secilen_N()))
    })
    
    output$n_tablo <- renderTable({
      req(arama())
      tablo <- arama()
      tablo$MAD <- round(tablo$MAD, 3); tablo$MSE <- round(tablo$MSE, 3)
      tablo$MAPE <- round(tablo$MAPE, 3); tablo$N <- as.integer(tablo$N)
      tablo
    })
  })
}


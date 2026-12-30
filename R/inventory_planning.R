library(shiny)
library(bslib)
library(readxl)
library(writexl)
library(DT)
library(ggplot2)
library(dplyr)

# ==============================================================================
# HELPER FUNCTIONS (Unit Conversion & File Reading)
# ==============================================================================
read_uploaded_file <- function(file_input) {
  ext <- tolower(tools::file_ext(file_input$name))
  if (ext == "csv") {
    df <- read.csv(file_input$datapath, stringsAsFactors = FALSE)
    if (ncol(df) == 1) df <- read.csv2(file_input$datapath, stringsAsFactors = FALSE)
    df
  } else {
    as.data.frame(read_excel(file_input$datapath))
  }
}

to_annual_rate <- function(val, unit, work_days) {
  switch(unit,
         "year"  = val,
         "month" = val * 12,
         "week"  = val * 52,
         "day"   = val * work_days)
}

to_years <- function(val, unit, work_days) {
  switch(unit,
         "year"  = val,
         "month" = val / 12,
         "week"  = val / 52,
         "day"   = val / work_days)
}

format_cycle_time <- function(T_years, work_days) {
  if (T_years >= 1) {
    paste0(round(T_years, 2), " years")
  } else if (T_years * 12 >= 1) {
    paste0(round(T_years * 12, 1), " months")
  } else if (T_years * 52 >= 1) {
    paste0(round(T_years * 52, 1), " weeks")
  } else {
    paste0(round(T_years * work_days, 1), " working days")
  }
}

# ==============================================================================
# UI MENU: INVENTORY PLANNING (Assignment 5)
# ==============================================================================
inv_menu <- nav_menu(
  title = "Inventory Planning",
  
  # ----------------------------------------------------------------------------
  # 1. ABC ANALYSIS
  # ----------------------------------------------------------------------------
  nav_panel(
    title = "1. ABC Analysis",
    layout_sidebar(
      sidebar = sidebar(
        fileInput("abc_file", "Upload Item List (Excel or CSV)", accept = c(".xlsx", ".xls", ".csv")),
        uiOutput("abc_col_ui"),
        hr(),
        sliderInput("abc_a_lim", "Class A Upper Limit (% of Annual $ Volume):", min = 50, max = 90, value = 80, step = 1),
        sliderInput("abc_b_lim", "Class B Upper Limit (% of Annual $ Volume):", min = 85, max = 99, value = 95, step = 1),
        hr(),
        downloadButton("abc_dl_csv", "Download CSV", class = "btn-sm btn-outline-primary"),
        downloadButton("abc_dl_xlsx", "Download Excel", class = "btn-sm btn-outline-success"),
        helpText("If no file is uploaded, a built-in sample dataset is used for demonstration.")
      ),
      card(
        card_header("Policy Summary"),
        strong(textOutput("abc_summary_txt"))
      ),
      layout_columns(
        col_widths = c(7, 5),
        card(card_header("Pareto Chart (Annual $ Volume & Cumulative %)"), plotOutput("abc_plot", height = "380px")),
        card(card_header("Class Summary"), tableOutput("abc_class_tbl"))
      ),
      card(card_header("ABC Classification Table"), DTOutput("abc_tbl"))
    )
  ),
  
  # ----------------------------------------------------------------------------
  # 2. EOQ & REORDER POINT
  # ----------------------------------------------------------------------------
  nav_panel(
    title = "2. EOQ & Reorder Point",
    layout_sidebar(
      sidebar = sidebar(
        fileInput("eoq_file", "Optional: Upload Item Data (Excel/CSV)", accept = c(".xlsx", ".xls", ".csv")),
        numericInput("eoq_wd", "Working Days per Year:", value = 250, min = 1, max = 366),
        hr(),
        numericInput("eoq_d", "Demand Rate:", value = 1000, min = 0.01),
        selectInput("eoq_d_unit", "Demand Time Unit:", choices = c("Year" = "year", "Month" = "month", "Week" = "week", "Day" = "day"), selected = "year"),
        numericInput("eoq_k", "Ordering Cost per Order ($):", value = 50, min = 0),
        radioButtons("eoq_h_type", "Holding Cost Input:", choices = c("Direct h ($/unit/year)" = "direct", "Interest Rate (I % × c)" = "rate")),
        conditionalPanel(
          condition = "input.eoq_h_type == 'direct'",
          numericInput("eoq_h", "Annual Holding Cost h ($/unit/year):", value = 5, min = 0.001)
        ),
        conditionalPanel(
          condition = "input.eoq_h_type == 'rate'",
          numericInput("eoq_i", "Annual Interest Rate I (%):", value = 20, min = 0.1),
          numericInput("eoq_c", "Unit Cost c ($):", value = 25, min = 0.01)
        ),
        hr(),
        numericInput("eoq_lt", "Lead Time:", value = 2, min = 0),
        selectInput("eoq_lt_unit", "Lead Time Unit:", choices = c("Day" = "day", "Week" = "week", "Month" = "month", "Year" = "year"), selected = "week"),
        hr(),
        downloadButton("eoq_dl_csv", "Download Policy (CSV)", class = "btn-sm btn-outline-primary"),
        downloadButton("eoq_dl_xlsx", "Download Policy (Excel)", class = "btn-sm btn-outline-success")
      ),
      card(
        card_header("Policy Summary"),
        strong(textOutput("eoq_summary_txt"))
      ),
      layout_columns(
        col_widths = c(5, 7),
        card(card_header("EOQ & Reorder Point Results (Rounded Policy)"), tableOutput("eoq_res_tbl")),
        card(card_header("Inventory Level Over Time"), plotOutput("eoq_plot", height = "380px"))
      )
    )
  ),
  
  # ----------------------------------------------------------------------------
  # 3. PRODUCTION LOT SIZE (EPQ)
  # ----------------------------------------------------------------------------
  nav_panel(
    title = "3. Production Lot Size (EPQ)",
    layout_sidebar(
      sidebar = sidebar(
        fileInput("epq_file", "Optional: Upload Item Data (Excel/CSV)", accept = c(".xlsx", ".xls", ".csv")),
        numericInput("epq_wd", "Working Days per Year:", value = 250, min = 1, max = 366),
        hr(),
        numericInput("epq_d", "Demand Rate:", value = 1000, min = 0.01),
        numericInput("epq_p", "Production Rate P (same time unit as demand):", value = 4000, min = 0.01),
        selectInput("epq_unit", "Time Unit (for Demand & Production):", choices = c("Year" = "year", "Month" = "month", "Week" = "week", "Day" = "day"), selected = "year"),
        numericInput("epq_k", "Setup Cost per Run ($):", value = 100, min = 0),
        radioButtons("epq_h_type", "Holding Cost Input:", choices = c("Direct h ($/unit/year)" = "direct", "Interest Rate (I % × c)" = "rate")),
        conditionalPanel(
          condition = "input.epq_h_type == 'direct'",
          numericInput("epq_h", "Annual Holding Cost h ($/unit/year):", value = 4, min = 0.001)
        ),
        conditionalPanel(
          condition = "input.epq_h_type == 'rate'",
          numericInput("epq_i", "Annual Interest Rate I (%):", value = 20, min = 0.1),
          numericInput("epq_c", "Unit Production Cost c ($):", value = 20, min = 0.01)
        ),
        hr(),
        downloadButton("epq_dl_csv", "Download Policy (CSV)", class = "btn-sm btn-outline-primary"),
        downloadButton("epq_dl_xlsx", "Download Policy (Excel)", class = "btn-sm btn-outline-success")
      ),
      card(
        card_header("Policy Summary"),
        strong(textOutput("epq_summary_txt"))
      ),
      layout_columns(
        col_widths = c(5, 7),
        card(card_header("EPQ Results (Rounded Policy)"), tableOutput("epq_res_tbl")),
        card(card_header("Inventory Level Over Time (Uptime & Downtime)"), plotOutput("epq_plot", height = "380px"))
      )
    )
  ),
  
  # ----------------------------------------------------------------------------
  # 4. ALL-UNITS QUANTITY DISCOUNT
  # ----------------------------------------------------------------------------
  nav_panel(
    title = "4. All-Units Quantity Discount",
    layout_sidebar(
      sidebar = sidebar(
        numericInput("qd_wd", "Working Days per Year:", value = 250, min = 1, max = 366),
        numericInput("qd_d", "Demand Rate:", value = 1200, min = 0.01),
        selectInput("qd_d_unit", "Demand Time Unit:", choices = c("Year" = "year", "Month" = "month", "Week" = "week", "Day" = "day"), selected = "year"),
        numericInput("qd_k", "Ordering Cost per Order ($):", value = 100, min = 0),
        radioButtons("qd_h_type", "Holding Cost Input:", choices = c("Interest Rate (I % × Unit Price)" = "rate", "Fixed h ($/unit/year)" = "direct")),
        conditionalPanel(
          condition = "input.qd_h_type == 'rate'",
          numericInput("qd_i", "Annual Interest Rate I (%):", value = 20, min = 0.1)
        ),
        conditionalPanel(
          condition = "input.qd_h_type == 'direct'",
          numericInput("qd_h", "Fixed Holding Cost h ($/unit/year):", value = 5, min = 0.001)
        ),
        hr(),
        actionButton("qd_add_row", "Add Price Break", class = "btn-primary btn-sm"),
        actionButton("qd_rem_row", "Remove Last Row", class = "btn-outline-danger btn-sm"),
        helpText("Double-click cells in the Price Breaks table to edit. Leave Max_Qty empty or very large (e.g., 999999) for the last range."),
        hr(),
        downloadButton("qd_dl_csv", "Download Policy (CSV)", class = "btn-sm btn-outline-primary"),
        downloadButton("qd_dl_xlsx", "Download Policy (Excel)", class = "btn-sm btn-outline-success")
      ),
      card(
        card_header("Policy Summary"),
        strong(textOutput("qd_summary_txt"))
      ),
      layout_columns(
        col_widths = c(5, 7),
        card(card_header("Price Breaks (Editable)"), DTOutput("qd_input_tbl")),
        card(card_header("Evaluation of Price Breaks"), DTOutput("qd_res_tbl"))
      ),
      card(card_header("Total Annual Cost Curves by Price Level"), plotOutput("qd_plot", height = "380px"))
    )
  ),
  
  # ----------------------------------------------------------------------------
  # 5. SINGLE PERIOD (NEWSVENDOR)
  # ----------------------------------------------------------------------------
  nav_panel(
    title = "5. Single Period (Newsvendor)",
    layout_sidebar(
      sidebar = sidebar(
        numericInput("nv_c", "Unit Cost c ($):", value = 10, min = 0),
        numericInput("nv_p", "Selling Price p ($):", value = 25, min = 0.01),
        numericInput("nv_v", "Salvage Value v ($):", value = 4, min = 0),
        numericInput("nv_g", "Optional Penalty Cost for Lost Customer g ($):", value = 0, min = 0),
        numericInput("nv_u", "Starting Inventory u (units):", value = 0, min = 0, step = 1),
        hr(),
        radioButtons("nv_dist", "Demand Distribution:", choices = c("Normal Distribution" = "normal", "Discrete Table" = "discrete")),
        conditionalPanel(
          condition = "input.nv_dist == 'normal'",
          numericInput("nv_mean", "Mean Demand (μ):", value = 200, min = 0.01),
          numericInput("nv_sd", "Standard Deviation (σ):", value = 40, min = 0.01)
        ),
        conditionalPanel(
          condition = "input.nv_dist == 'discrete'",
          fileInput("nv_file", "Optional: Upload Discrete Table (Excel/CSV)", accept = c(".xlsx", ".xls", ".csv")),
          actionButton("nv_add_row", "Add Demand Row", class = "btn-primary btn-sm"),
          actionButton("nv_rem_row", "Remove Last Row", class = "btn-outline-danger btn-sm")
        ),
        hr(),
        downloadButton("nv_dl_csv", "Download Policy (CSV)", class = "btn-sm btn-outline-primary"),
        downloadButton("nv_dl_xlsx", "Download Policy (Excel)", class = "btn-sm btn-outline-success")
      ),
      card(
        card_header("Policy Summary"),
        strong(textOutput("nv_summary_txt"))
      ),
      conditionalPanel(
        condition = "input.nv_dist == 'discrete'",
        card(card_header("Discrete Demand Distribution (Editable: Double-click cells)"), DTOutput("nv_disc_tbl"))
      ),
      layout_columns(
        col_widths = c(5, 7),
        card(card_header("Newsvendor Results"), tableOutput("nv_res_tbl")),
        card(card_header("Demand Distribution & Optimal Order Quantity (Q*)"), plotOutput("nv_plot", height = "380px"))
      )
    )
  )
)

# ==============================================================================
# SERVER LOGIC: INVENTORY PLANNING
# ==============================================================================
inv_server <- function(input, output, session) {
  
  # ----------------------------------------------------------------------------
  # 1. ABC ANALYSIS SERVER
  # ----------------------------------------------------------------------------
  abc_raw <- reactive({
    if (is.null(input$abc_file)) {
      data.frame(
        Item_Code = paste0("SKU-", sprintf("%03d", 1:10)),
        Annual_Demand = c(500, 1200, 100, 800, 40, 2000, 150, 300, 600, 50),
        Unit_Cost = c(45, 5, 120, 12, 80, 2, 18, 8, 3, 25),
        stringsAsFactors = FALSE
      )
    } else {
      read_uploaded_file(input$abc_file)
    }
  })
  
  output$abc_col_ui <- renderUI({
    cols <- names(abc_raw())
    c_item <- grep("item|code|sku|name", cols, ignore.case = TRUE, value = TRUE)[1]
    c_dem  <- grep("demand|qty|quantity|usage", cols, ignore.case = TRUE, value = TRUE)[1]
    c_cost <- grep("cost|price", cols, ignore.case = TRUE, value = TRUE)[1]
    tagList(
      selectInput("abc_col_item", "Item Code Column:", choices = cols, selected = ifelse(is.na(c_item), cols[1], c_item)),
      selectInput("abc_col_dem",  "Annual Demand Column:", choices = cols, selected = ifelse(is.na(c_dem), cols[min(2, length(cols))], c_dem)),
      selectInput("abc_col_cost", "Unit Cost Column:", choices = cols, selected = ifelse(is.na(c_cost), cols[min(3, length(cols))], c_cost))
    )
  })
  
  abc_calc <- reactive({
    req(input$abc_col_item, input$abc_col_dem, input$abc_col_cost)
    validate(need(input$abc_a_lim < input$abc_b_lim, "Warning: Class A limit must be strictly less than Class B limit."))
    
    df <- abc_raw()
    item <- as.character(df[[input$abc_col_item]])
    dem  <- suppressWarnings(as.numeric(df[[input$abc_col_dem]]))
    cost <- suppressWarnings(as.numeric(df[[input$abc_col_cost]]))
    
    validate(
      need(!any(is.na(dem)) && !any(is.na(cost)), "Warning: Missing or non-numeric values detected in Demand or Unit Cost."),
      need(all(dem >= 0) && all(cost >= 0), "Warning: Negative values are not allowed in Demand or Unit Cost."),
      need(sum(dem * cost) > 0, "Warning: Total annual dollar volume must be greater than zero.")
    )
    
    res <- data.frame(
      Item_Code = item,
      Annual_Demand = dem,
      Unit_Cost = cost,
      Annual_Volume = dem * cost,
      stringsAsFactors = FALSE
    ) %>%
      arrange(desc(Annual_Volume)) %>%
      mutate(
        Pct_Volume = (Annual_Volume / sum(Annual_Volume)) * 100,
        Cum_Pct_Volume = cumsum(Pct_Volume),
        Cum_Pct_Items = (row_number() / n()) * 100,
        Class = case_when(
          lag(Cum_Pct_Volume, default = 0) < input$abc_a_lim ~ "A",
          lag(Cum_Pct_Volume, default = 0) < input$abc_b_lim ~ "B",
          TRUE ~ "C"
        )
      )
    res
  })
  
  output$abc_summary_txt <- renderText({
    df <- abc_calc()
    n_a <- sum(df$Class == "A"); n_b <- sum(df$Class == "B"); n_c <- sum(df$Class == "C")
    v_a <- round(sum(df$Pct_Volume[df$Class == "A"]), 1)
    paste0("Focus tightest inventory control on ", n_a, " Class A items (accounting for ", v_a,
           "% of annual dollar volume), followed by ", n_b, " Class B items and ", n_c, " Class C items.")
  })
  
  output$abc_class_tbl <- renderTable({
    abc_calc() %>%
      group_by(Class) %>%
      summarise(
        Items = n(),
        `% of Items` = round((n() / nrow(abc_calc())) * 100, 1),
        `Annual $ Volume` = round(sum(Annual_Volume), 2),
        `% of $ Volume` = round(sum(Pct_Volume), 1),
        .groups = "drop"
      )
  })
  
  output$abc_tbl <- renderDT({
    df <- abc_calc() %>%
      mutate(
        Annual_Volume = round(Annual_Volume, 2),
        Pct_Volume = round(Pct_Volume, 2),
        Cum_Pct_Volume = round(Cum_Pct_Volume, 2),
        Cum_Pct_Items = round(Cum_Pct_Items, 2)
      )
    datatable(df, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
  })
  
  output$abc_plot <- renderPlot({
    df <- abc_calc()
    df$Item_Code <- factor(df$Item_Code, levels = df$Item_Code)
    max_vol <- max(df$Annual_Volume)
    
    ggplot(df, aes(x = Item_Code)) +
      geom_col(aes(y = Annual_Volume, fill = Class), alpha = 0.85) +
      geom_line(aes(y = Cum_Pct_Volume / 100 * max_vol, group = 1), color = "#2c3e50", linewidth = 1.1) +
      geom_point(aes(y = Cum_Pct_Volume / 100 * max_vol), color = "#2c3e50", size = 2.5) +
      geom_hline(yintercept = input$abc_a_lim / 100 * max_vol, linetype = "dashed", color = "#c0392b") +
      geom_hline(yintercept = input$abc_b_lim / 100 * max_vol, linetype = "dashed", color = "#e67e22") +
      scale_y_continuous(
        name = "Annual $ Volume",
        sec.axis = sec_axis(~ . / max_vol * 100, name = "Cumulative % of $ Volume")
      ) +
      scale_fill_manual(values = c("A" = "#e74c3c", "B" = "#f39c12", "C" = "#3498db")) +
      labs(x = "Item Code") +
      theme_minimal(base_size = 12) +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })
  
  output$abc_dl_csv <- downloadHandler(
    filename = function() "abc_analysis_results.csv",
    content = function(file) write.csv(abc_calc(), file, row.names = FALSE)
  )
  output$abc_dl_xlsx <- downloadHandler(
    filename = function() "abc_analysis_results.xlsx",
    content = function(file) write_xlsx(abc_calc(), file)
  )
  
  # ----------------------------------------------------------------------------
  # 2. EOQ & REORDER POINT SERVER
  # ----------------------------------------------------------------------------
  observeEvent(input$eoq_file, {
    df <- read_uploaded_file(input$eoq_file)
    if (nrow(df) >= 1) {
      if ("Demand" %in% names(df)) updateNumericInput(session, "eoq_d", value = as.numeric(df$Demand[1]))
      if ("OrderingCost" %in% names(df)) updateNumericInput(session, "eoq_k", value = as.numeric(df$OrderingCost[1]))
      if ("HoldingCost" %in% names(df)) updateNumericInput(session, "eoq_h", value = as.numeric(df$HoldingCost[1]))
      if ("LeadTime" %in% names(df)) updateNumericInput(session, "eoq_lt", value = as.numeric(df$LeadTime[1]))
    }
  })
  
  eoq_calc <- reactive({
    wd <- input$eoq_wd; d_raw <- input$eoq_d; K <- input$eoq_k; lt_raw <- input$eoq_lt
    h <- if (input$eoq_h_type == "direct") input$eoq_h else (input$eoq_i / 100) * input$eoq_c
    
    validate(
      need(!is.na(wd) && wd > 0, "Warning: Working days per year must be positive."),
      need(!is.na(d_raw) && d_raw > 0, "Warning: Demand rate must be strictly positive."),
      need(!is.na(K) && K >= 0, "Warning: Ordering cost cannot be negative."),
      need(!is.na(h) && h > 0, "Warning: Holding cost (h or I × c) must be strictly positive."),
      need(!is.na(lt_raw) && lt_raw >= 0, "Warning: Lead time cannot be negative.")
    )
    
    lam <- to_annual_rate(d_raw, input$eoq_d_unit, wd)
    tau <- to_years(lt_raw, input$eoq_lt_unit, wd)
    
    Q_exact <- sqrt(2 * K * lam / h)
    Q_star  <- ceiling(Q_exact)
    
    orders_per_yr <- lam / Q_star
    T_years <- Q_star / lam
    
    ord_cost  <- K * orders_per_yr
    hold_cost <- h * (Q_star / 2)
    tot_cost  <- ord_cost + hold_cost
    
    orders_on_way <- floor(tau / T_years)
    eff_tau <- tau - orders_on_way * T_years
    R_onhand <- ceiling(lam * eff_tau)
    R_total_lt <- ceiling(lam * tau)
    
    tbl <- data.frame(
      Metric = c(
        "Annual Demand (λ)", "Annual Holding Cost (h)", "Exact EOQ",
        "Rounded Order Quantity (Q*)", "Orders per Year", "Time Between Orders (Cycle Time)",
        "Orders Already on the Way (during Lead Time)", "Reorder Point (On-Hand Stock, R)",
        "Annual Ordering Cost ($)", "Annual Holding Cost ($)", "Total Relevant Annual Cost ($)"
      ),
      Value = c(
        round(lam, 2), round(h, 4), round(Q_exact, 2),
        Q_star, round(orders_per_yr, 2), format_cycle_time(T_years, wd),
        orders_on_way, R_onhand,
        round(ord_cost, 2), round(hold_cost, 2), round(tot_cost, 2)
      ),
      stringsAsFactors = FALSE
    )
    
    list(tbl = tbl, Q = Q_star, R = R_onhand, T_years = T_years, wd = wd,
         orders_on_way = orders_on_way, tot_cost = tot_cost)
  })
  
  output$eoq_summary_txt <- renderText({
    res <- eoq_calc()
    on_way_txt <- if (res$orders_on_way > 0) paste0(" (with ", res$orders_on_way, " order(s) already on the way)") else ""
    paste0("Order ", res$Q, " units when on-hand stock falls to ", res$R, " units", on_way_txt,
           "; this happens about every ", format_cycle_time(res$T_years, res$wd),
           ", at a total relevant annual cost of $", format(round(res$tot_cost, 2), big.mark = ","), ".")
  })
  
  output$eoq_res_tbl <- renderTable({ eoq_calc()$tbl })
  
  output$eoq_plot <- renderPlot({
    res <- eoq_calc()
    T_days <- res$T_years * res$wd
    cycles <- 3
    t_pts <- c()
    inv_pts <- c()
    for (i in 0:(cycles - 1)) {
      t_pts <- c(t_pts, i * T_days, (i + 1) * T_days)
      inv_pts <- c(inv_pts, res$Q, 0)
    }
    df_plot <- data.frame(Time = t_pts, Inventory = inv_pts)
    
    ggplot(df_plot, aes(x = Time, y = Inventory)) +
      geom_line(color = "#2980b9", linewidth = 1.2) +
      geom_hline(yintercept = res$R, linetype = "dashed", color = "#e74c3c", linewidth = 1) +
      annotate("text", x = max(t_pts) * 0.85, y = res$R, label = paste("R =", res$R),
               vjust = -0.7, color = "#e74c3c", fontface = "bold") +
      labs(x = "Time (Working Days)", y = "On-Hand Inventory (Units)") +
      theme_minimal(base_size = 13)
  })
  
  output$eoq_dl_csv <- downloadHandler(
    filename = function() "eoq_policy.csv",
    content = function(file) write.csv(eoq_calc()$tbl, file, row.names = FALSE)
  )
  output$eoq_dl_xlsx <- downloadHandler(
    filename = function() "eoq_policy.xlsx",
    content = function(file) write_xlsx(eoq_calc()$tbl, file)
  )
  
  # ----------------------------------------------------------------------------
  # 3. PRODUCTION LOT SIZE (EPQ) SERVER
  # ----------------------------------------------------------------------------
  observeEvent(input$epq_file, {
    df <- read_uploaded_file(input$epq_file)
    if (nrow(df) >= 1) {
      if ("Demand" %in% names(df)) updateNumericInput(session, "epq_d", value = as.numeric(df$Demand[1]))
      if ("ProductionRate" %in% names(df)) updateNumericInput(session, "epq_p", value = as.numeric(df$ProductionRate[1]))
      if ("SetupCost" %in% names(df)) updateNumericInput(session, "epq_k", value = as.numeric(df$SetupCost[1]))
      if ("HoldingCost" %in% names(df)) updateNumericInput(session, "epq_h", value = as.numeric(df$HoldingCost[1]))
    }
  })
  
  epq_calc <- reactive({
    wd <- input$epq_wd; d_raw <- input$epq_d; p_raw <- input$epq_p; K <- input$epq_k
    h <- if (input$epq_h_type == "direct") input$epq_h else (input$epq_i / 100) * input$epq_c
    
    validate(
      need(!is.na(wd) && wd > 0, "Warning: Working days per year must be positive."),
      need(!is.na(d_raw) && d_raw > 0, "Warning: Demand rate must be strictly positive."),
      need(!is.na(p_raw) && p_raw > 0, "Warning: Production rate P must be strictly positive."),
      need(p_raw > d_raw, "Warning: Production rate P must be strictly greater than demand rate λ (P > λ)."),
      need(!is.na(K) && K >= 0, "Warning: Setup cost cannot be negative."),
      need(!is.na(h) && h > 0, "Warning: Holding cost must be strictly positive.")
    )
    
    lam <- to_annual_rate(d_raw, input$epq_unit, wd)
    P   <- to_annual_rate(p_raw, input$epq_unit, wd)
    
    Q_exact <- sqrt((2 * K * lam) / (h * (1 - lam / P)))
    Q_star  <- ceiling(Q_exact)
    
    I_max   <- Q_star * (1 - lam / P)
    T_years <- Q_star / lam
    t1_yrs  <- Q_star / P
    t2_yrs  <- T_years - t1_yrs
    
    setup_cost <- K * (lam / Q_star)
    hold_cost  <- h * (I_max / 2)
    tot_cost   <- setup_cost + hold_cost
    
    tbl <- data.frame(
      Metric = c(
        "Annual Demand (λ)", "Annual Production Rate (P)", "Exact EPQ",
        "Rounded Production Lot Size (Q*)", "Maximum Inventory Level (I_max)",
        "Production Uptime (t1)", "Downtime / Depletion Time (t2)", "Total Cycle Time (T)",
        "Annual Setup Cost ($)", "Annual Holding Cost ($)", "Total Relevant Annual Cost ($)"
      ),
      Value = c(
        round(lam, 2), round(P, 2), round(Q_exact, 2),
        Q_star, round(I_max, 2),
        format_cycle_time(t1_yrs, wd), format_cycle_time(t2_yrs, wd), format_cycle_time(T_years, wd),
        round(setup_cost, 2), round(hold_cost, 2), round(tot_cost, 2)
      ),
      stringsAsFactors = FALSE
    )
    
    list(tbl = tbl, Q = Q_star, I_max = I_max, t1_days = t1_yrs * wd,
         T_days = T_years * wd, T_years = T_years, t1_yrs = t1_yrs, wd = wd, tot_cost = tot_cost)
  })
  
  output$epq_summary_txt <- renderText({
    res <- epq_calc()
    paste0("Produce a lot of ", res$Q, " units per run (uptime ", format_cycle_time(res$t1_yrs, res$wd),
           ", max inventory ", round(res$I_max, 1), " units); start a new run every ",
           format_cycle_time(res$T_years, res$wd), " at an annual cost of $", format(round(res$tot_cost, 2), big.mark = ","), ".")
  })
  
  output$epq_res_tbl <- renderTable({ epq_calc()$tbl })
  
  output$epq_plot <- renderPlot({
    res <- epq_calc()
    cycles <- 3
    t_pts <- c(0); inv_pts <- c(0)
    for (i in 0:(cycles - 1)) {
      base_t <- i * res$T_days
      t_pts <- c(t_pts, base_t + res$t1_days, base_t + res$T_days)
      inv_pts <- c(inv_pts, res$I_max, 0)
    }
    df_plot <- data.frame(Time = t_pts, Inventory = inv_pts)
    
    ggplot(df_plot, aes(x = Time, y = Inventory)) +
      geom_line(color = "#27ae60", linewidth = 1.2) +
      geom_hline(yintercept = res$I_max, linetype = "dashed", color = "#2c3e50") +
      annotate("text", x = max(t_pts) * 0.85, y = res$I_max, label = paste("I_max =", round(res$I_max, 1)),
               vjust = -0.6, fontface = "bold") +
      labs(x = "Time (Working Days)", y = "On-Hand Inventory (Units)") +
      theme_minimal(base_size = 13)
  })
  
  output$epq_dl_csv <- downloadHandler(
    filename = function() "epq_policy.csv",
    content = function(file) write.csv(epq_calc()$tbl, file, row.names = FALSE)
  )
  output$epq_dl_xlsx <- downloadHandler(
    filename = function() "epq_policy.xlsx",
    content = function(file) write_xlsx(epq_calc()$tbl, file)
  )
  
  # ----------------------------------------------------------------------------
  # 4. ALL-UNITS QUANTITY DISCOUNT SERVER
  # ----------------------------------------------------------------------------
  qd_rv <- reactiveValues(
    breaks = data.frame(
      Min_Qty = c(1, 500, 1000),
      Max_Qty = c(499, 999, 999999),
      Unit_Price = c(10.0, 9.5, 9.0),
      stringsAsFactors = FALSE
    )
  )
  
  observeEvent(input$qd_add_row, {
    last_max <- tail(qd_rv$breaks$Max_Qty, 1)
    last_p   <- tail(qd_rv$breaks$Unit_Price, 1)
    new_min  <- if (is.na(last_max) || last_max >= 999999) tail(qd_rv$breaks$Min_Qty, 1) + 500 else last_max + 1
    qd_rv$breaks <- rbind(qd_rv$breaks, data.frame(Min_Qty = new_min, Max_Qty = new_min + 999, Unit_Price = max(0.5, last_p - 0.5)))
  })
  observeEvent(input$qd_rem_row, {
    if (nrow(qd_rv$breaks) > 1) qd_rv$breaks <- qd_rv$breaks[-nrow(qd_rv$breaks), ]
  })
  
  output$qd_input_tbl <- renderDT({
    datatable(qd_rv$breaks, editable = "cell", options = list(dom = 't', ordering = FALSE), rownames = FALSE)
  })
  observeEvent(input$qd_input_tbl_cell_edit, {
    info <- input$qd_input_tbl_cell_edit
    val <- suppressWarnings(as.numeric(info$value))
    if (!is.na(val)) qd_rv$breaks[info$row, info$col + 1] <- val
  })
  
  qd_calc <- reactive({
    df <- qd_rv$breaks
    wd <- input$qd_wd; d_raw <- input$qd_d; K <- input$qd_k
    
    validate(
      need(!is.na(d_raw) && d_raw > 0, "Warning: Demand rate must be strictly positive."),
      need(!is.na(K) && K >= 0, "Warning: Ordering cost cannot be negative."),
      need(nrow(df) >= 1, "Warning: At least one price range is required."),
      need(!any(is.na(df$Min_Qty)) && !any(is.na(df$Unit_Price)), "Warning: Missing values in Price Breaks table."),
      need(all(df$Min_Qty >= 0) && all(df$Unit_Price > 0), "Warning: Quantities must be non-negative and prices positive."),
      need(all(diff(df$Min_Qty) > 0), "Warning: Price breaks (Min_Qty) must be in strictly increasing order.")
    )
    
    lam <- to_annual_rate(d_raw, input$qd_d_unit, wd)
    
    res_list <- lapply(seq_len(nrow(df)), function(j) {
      min_q <- ceiling(df$Min_Qty[j])
      max_q <- ifelse(is.na(df$Max_Qty[j]), Inf, floor(df$Max_Qty[j]))
      c_j   <- df$Unit_Price[j]
      h_j   <- if (input$qd_h_type == "rate") (input$qd_i / 100) * c_j else input$qd_h
      
      eoq_j <- ceiling(sqrt(2 * K * lam / h_j))
      realizable <- (eoq_j >= min_q) && (eoq_j <= max_q)
      cand_q <- if (realizable) eoq_j else if (eoq_j < min_q) min_q else max_q
      
      tot_cost <- c_j * lam + K * (lam / cand_q) + h_j * (cand_q / 2)
      
      data.frame(
        Range = paste0(min_q, " - ", ifelse(is.infinite(max_q) || max_q >= 999999, "∞", max_q)),
        Unit_Price = c_j,
        EOQ = eoq_j,
        Realizable = ifelse(realizable, "Yes", "No"),
        Candidate_Q = cand_q,
        Total_Annual_Cost = round(tot_cost, 2),
        stringsAsFactors = FALSE
      )
    })
    
    res_df <- do.call(rbind, res_list)
    best_idx <- which.min(res_df$Total_Annual_Cost)
    res_df$Best <- ifelse(seq_len(nrow(res_df)) == best_idx, "OPTIMAL", "")
    
    list(df = res_df, best = res_df[best_idx, ], lam = lam, K = K, breaks = df, wd = wd)
  })
  
  output$qd_summary_txt <- renderText({
    res <- qd_calc(); b <- res$best
    T_yrs <- b$Candidate_Q / res$lam
    paste0("Order ", b$Candidate_Q, " units at $", b$Unit_Price, "/unit (about every ",
           format_cycle_time(T_yrs, res$wd), ") for the lowest total annual cost of $",
           format(b$Total_Annual_Cost, big.mark = ","), ".")
  })
  
  output$qd_res_tbl <- renderDT({
    datatable(qd_calc()$df, options = list(dom = 't', ordering = FALSE), rownames = FALSE)
  })
  
  output$qd_plot <- renderPlot({
    res <- qd_calc(); br <- res$breaks; lam <- res$lam; K <- res$K
    max_x <- max(c(br$Min_Qty * 1.5, res$df$Candidate_Q * 1.5, 100), na.rm = TRUE)
    q_grid <- seq(max(10, min(br$Min_Qty)), max_x, length.out = 200)
    
    plot_df <- do.call(rbind, lapply(seq_len(nrow(br)), function(j) {
      c_j <- br$Unit_Price[j]
      h_j <- if (input$qd_h_type == "rate") (input$qd_i / 100) * c_j else input$qd_h
      tc  <- c_j * lam + K * (lam / q_grid) + h_j * (q_grid / 2)
      data.frame(Q = q_grid, TotalCost = tc, Price = paste0("Price = $", c_j))
    }))
    
    ggplot(plot_df, aes(x = Q, y = TotalCost, color = Price)) +
      geom_line(linewidth = 1.1) +
      geom_point(aes(x = res$best$Candidate_Q, y = res$best$Total_Annual_Cost),
                 color = "black", size = 4, shape = 18) +
      annotate("text", x = res$best$Candidate_Q, y = res$best$Total_Annual_Cost,
               label = paste0("Optimal Q* = ", res$best$Candidate_Q), vjust = -1.2, fontface = "bold") +
      labs(x = "Order Quantity (Q)", y = "Total Annual Cost ($)") +
      theme_minimal(base_size = 13)
  })
  
  output$qd_dl_csv <- downloadHandler(
    filename = function() "quantity_discount_policy.csv",
    content = function(file) write.csv(qd_calc()$df, file, row.names = FALSE)
  )
  output$qd_dl_xlsx <- downloadHandler(
    filename = function() "quantity_discount_policy.xlsx",
    content = function(file) write_xlsx(qd_calc()$df, file)
  )
  
  # ----------------------------------------------------------------------------
  # 5. SINGLE PERIOD (NEWSVENDOR) SERVER
  # ----------------------------------------------------------------------------
  nv_rv <- reactiveValues(
    disc = data.frame(
      Demand = c(100, 150, 200, 250, 300),
      Probability = c(0.10, 0.25, 0.35, 0.20, 0.10)
    )
  )
  
  observeEvent(input$nv_file, {
    df <- read_uploaded_file(input$nv_file)
    if (ncol(df) >= 2) {
      nv_rv$disc <- data.frame(Demand = as.numeric(df[[1]]), Probability = as.numeric(df[[2]]))
    }
  })
  observeEvent(input$nv_add_row, {
    nv_rv$disc <- rbind(nv_rv$disc, data.frame(Demand = tail(nv_rv$disc$Demand, 1) + 50, Probability = 0.05))
  })
  observeEvent(input$nv_rem_row, {
    if (nrow(nv_rv$disc) > 2) nv_rv$disc <- nv_rv$disc[-nrow(nv_rv$disc), ]
  })
  
  output$nv_disc_tbl <- renderDT({
    datatable(nv_rv$disc, editable = "cell", options = list(dom = 't', ordering = FALSE), rownames = FALSE)
  })
  observeEvent(input$nv_disc_tbl_cell_edit, {
    info <- input$nv_disc_tbl_cell_edit
    val <- suppressWarnings(as.numeric(info$value))
    if (!is.na(val)) nv_rv$disc[info$row, info$col + 1] <- val
  })
  
  nv_calc <- reactive({
    c_val <- input$nv_c; p_val <- input$nv_p; v_val <- input$nv_v; g_val <- input$nv_g; u_val <- input$nv_u
    validate(
      need(!is.na(c_val) && !is.na(p_val) && !is.na(v_val) && !is.na(g_val) && !is.na(u_val), "Warning: All cost and inventory inputs must be numeric."),
      need(c_val >= 0 && p_val > 0 && v_val >= 0 && g_val >= 0 && u_val >= 0, "Warning: Negative values are not allowed.")
    )
    
    co <- c_val - v_val
    cu <- p_val - c_val + g_val
    validate(
      need(co > 0, "Warning: Overage cost (c - v) must be positive (unit cost must exceed salvage value)."),
      need(cu > 0, "Warning: Underage cost (p - c + g) must be positive.")
    )
    
    cr <- cu / (cu + co)
    
    if (input$nv_dist == "normal") {
      mu <- input$nv_mean; sd <- input$nv_sd
      validate(need(!is.na(mu) && !is.na(sd) && sd > 0, "Warning: Mean and positive standard deviation are required."))
      q_exact <- qnorm(cr, mean = mu, sd = sd)
      q_star  <- max(0, ceiling(q_exact))
      disc_df <- NULL
    } else {
      df <- nv_rv$disc
      validate(
        need(!any(is.na(df$Demand)) && !any(is.na(df$Probability)), "Warning: Missing values in discrete demand table."),
        need(all(df$Probability >= 0) && sum(df$Probability) > 0, "Warning: Probabilities must be non-negative and sum to > 0.")
      )
      df <- df[order(df$Demand), ]
      df$Prob_Norm <- df$Probability / sum(df$Probability)
      df$Cum_Prob  <- cumsum(df$Prob_Norm)
      idx <- which(df$Cum_Prob >= cr)[1]
      q_exact <- df$Demand[idx]
      q_star  <- ceiling(q_exact)
      disc_df <- df
    }
    
    order_qty <- max(0, q_star - ceiling(u_val))
    
    tbl <- data.frame(
      Metric = c("Overage Cost (Co = c - v)", "Underage Cost (Cu = p - c + g)",
                 "Critical Ratio (CR = Cu / (Cu + Co))", "Optimal Stocking Level (Q*)",
                 "Starting Inventory (u)", "Units to Order (max(0, Q* - u))"),
      Value = c(round(co, 2), round(cu, 2), round(cr, 4), q_star, u_val, order_qty),
      stringsAsFactors = FALSE
    )
    
    list(tbl = tbl, q_star = q_star, order_qty = order_qty, cr = cr, u = u_val, disc_df = disc_df)
  })
  
  output$nv_summary_txt <- renderText({
    res <- nv_calc()
    if (res$u > 0) {
      paste0("Target stocking level is ", res$q_star, " units (Critical Ratio = ", round(res$cr, 3),
             "); with ", res$u, " units already on hand, order ", res$order_qty, " units for this period.")
    } else {
      paste0("Order ", res$q_star, " units for this single period (Critical Ratio = ", round(res$cr, 3), ").")
    }
  })
  
  output$nv_res_tbl <- renderTable({ nv_calc()$tbl })
  
  output$nv_plot <- renderPlot({
    res <- nv_calc()
    if (input$nv_dist == "normal") {
      mu <- input$nv_mean; sd <- input$nv_sd
      x_vals <- seq(max(0, mu - 3.5 * sd), mu + 3.5 * sd, length.out = 200)
      df_p <- data.frame(x = x_vals, y = dnorm(x_vals, mu, sd))
      ggplot(df_p, aes(x = x, y = y)) +
        geom_line(color = "#2c3e50", linewidth = 1.1) +
        geom_area(data = subset(df_p, x <= res$q_star), fill = "#3498db", alpha = 0.4) +
        geom_vline(xintercept = res$q_star, color = "#e74c3c", linetype = "dashed", linewidth = 1.1) +
        annotate("text", x = res$q_star, y = max(df_p$y) * 0.9, label = paste("Q* =", res$q_star),
                 hjust = -0.15, color = "#e74c3c", fontface = "bold") +
        labs(x = "Demand", y = "Probability Density") +
        theme_minimal(base_size = 13)
    } else {
      df <- res$disc_df
      df$Selected <- ifelse(df$Demand == res$q_star, "Optimal Q*", "Other")
      ggplot(df, aes(x = factor(Demand), y = Prob_Norm, fill = Selected)) +
        geom_col(alpha = 0.85) +
        scale_fill_manual(values = c("Optimal Q*" = "#e74c3c", "Other" = "#3498db")) +
        labs(x = "Demand", y = "Probability", fill = "") +
        theme_minimal(base_size = 13)
    }
  })
  
  output$nv_dl_csv <- downloadHandler(
    filename = function() "newsvendor_policy.csv",
    content = function(file) write.csv(nv_calc()$tbl, file, row.names = FALSE)
  )
  output$nv_dl_xlsx <- downloadHandler(
    filename = function() "newsvendor_policy.xlsx",
    content = function(file) write_xlsx(nv_calc()$tbl, file)
  )
}


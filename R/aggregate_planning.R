library(shiny)
library(bslib)
library(readxl)
library(DT)
library(ggplot2)
library(dplyr)
library(lpSolve)

# --- HELPER 1: Compute Net Demand ---
compute_net_demand <- function(demand, I0, I_end) {
  n <- length(demand)
  nd <- numeric(n)
  rem_inv <- I0
  for (t in 1:n) {
    nd[t] <- max(0, demand[t] - rem_inv)
    rem_inv <- max(0, rem_inv - demand[t])
  }
  nd[n] <- nd[n] + I_end
  nd
}

# --- HELPER 2: Heuristic Plan & Costs ---
compute_plan <- function(df, W_vec, W0, I0, K, costs) {
  n <- nrow(df)
  prod <- W_vec * K * df$WorkingDays
  
  hired <- numeric(n)
  fired <- numeric(n)
  inv   <- numeric(n)
  
  prev_W <- W0
  prev_I <- I0
  
  for (t in 1:n) {
    diff_W   <- W_vec[t] - prev_W
    hired[t] <- max(0, diff_W)
    fired[t] <- max(0, -diff_W)
    inv[t]   <- prev_I + prod[t] - df$Demand[t]
    
    prev_W <- W_vec[t]
    prev_I <- inv[t]
  }
  
  plan_df <- data.frame(
    Period      = df$Period,
    Demand      = df$Demand,
    WorkingDays = df$WorkingDays,
    Workers     = round(W_vec, 2),
    Hired       = round(hired, 2),
    Fired       = round(fired, 2),
    Production  = round(prod, 2),
    Inventory   = round(inv, 2)
  )
  
  c_hire <- sum(hired) * costs$hiring
  c_fire <- sum(fired) * costs$firing
  c_hold <- sum(pmax(0, inv)) * costs$holding
  c_reg  <- sum(prod) * costs$regular
  c_tot  <- c_hire + c_fire + c_hold + c_reg
  
  cost_df <- data.frame(
    Cost_Item = c("Hiring Cost", "Firing Cost", "Holding Cost", "Regular Production Cost", "TOTAL COST"),
    Amount    = round(c(c_hire, c_fire, c_hold, c_reg, c_tot), 2)
  )
  
  list(plan = plan_df, costs = cost_df)
}

# --- HELPER 3: Linear Programming Solver ---
solve_lp_plan <- function(df, W0, I0, I_end, K, costs,
                          allow_ot = TRUE, ot_max_pct = 25,
                          allow_idle = TRUE, allow_sub = TRUE,
                          fixed_W = NULL) {
  n <- nrow(df)
  n_vars <- 7 * n
  idx_W <- 1:n
  idx_H <- (n + 1):(2 * n)
  idx_F <- (2 * n + 1):(3 * n)
  idx_P <- (3 * n + 1):(4 * n)
  idx_I <- (4 * n + 1):(5 * n)
  idx_O <- (5 * n + 1):(6 * n)
  idx_S <- (6 * n + 1):(7 * n)
  
  obj <- numeric(n_vars)
  obj[idx_H] <- costs$hiring
  obj[idx_F] <- costs$firing
  obj[idx_P] <- costs$regular
  obj[idx_I] <- costs$holding
  obj[idx_O] <- costs$overtime
  obj[idx_S] <- costs$subcontract
  
  mat_list <- list()
  dir_list <- c()
  rhs_list <- c()
  
  add_con <- function(row_vec, dir, rhs) {
    mat_list[[length(mat_list) + 1]] <<- row_vec
    dir_list <<- c(dir_list, dir)
    rhs_list <<- c(rhs_list, rhs)
  }
  
  for (t in 1:n) {
    r <- numeric(n_vars)
    r[idx_W[t]] <- 1; r[idx_H[t]] <- -1; r[idx_F[t]] <- 1
    if (t == 1) add_con(r, "=", W0) else { r[idx_W[t - 1]] <- -1; add_con(r, "=", 0) }
  }
  
  for (t in 1:n) {
    r <- numeric(n_vars)
    r[idx_P[t]] <- 1; r[idx_O[t]] <- 1; r[idx_S[t]] <- 1; r[idx_I[t]] <- -1
    if (t == 1) add_con(r, "=", df$Demand[t] - I0) else { r[idx_I[t - 1]] <- 1; add_con(r, "=", df$Demand[t]) }
  }
  
  r_end <- numeric(n_vars); r_end[idx_I[n]] <- 1
  add_con(r_end, ">=", I_end)
  
  cap_dir <- if (allow_idle) "<=" else "="
  for (t in 1:n) {
    r <- numeric(n_vars); r[idx_P[t]] <- 1; r[idx_W[t]] <- -K * df$WorkingDays[t]
    add_con(r, cap_dir, 0)
  }
  
  for (t in 1:n) {
    r <- numeric(n_vars); r[idx_O[t]] <- 1
    if (allow_ot) {
      r[idx_W[t]] <- -(ot_max_pct / 100) * K * df$WorkingDays[t]
      add_con(r, "<=", 0)
    } else {
      add_con(r, "=", 0)
    }
  }
  
  if (!allow_sub) {
    for (t in 1:n) {
      r <- numeric(n_vars); r[idx_S[t]] <- 1
      add_con(r, "=", 0)
    }
  }
  
  if (!is.null(fixed_W)) {
    for (t in 1:n) {
      r <- numeric(n_vars); r[idx_W[t]] <- 1
      add_con(r, "=", fixed_W[t])
    }
  }
  
  const_mat <- do.call(rbind, mat_list)
  sol <- lp("min", obj, const_mat, dir_list, rhs_list)
  
  if (sol$status != 0) return(list(feasible = FALSE))
  
  v <- sol$solution
  W <- v[idx_W]; H <- v[idx_H]; F_v <- v[idx_F]
  P <- v[idx_P]; I <- v[idx_I]; O <- v[idx_O]; S <- v[idx_S]
  
  plan_df <- data.frame(
    Period      = df$Period,
    Demand      = df$Demand,
    Workers     = round(W, 2),
    Hired       = round(H, 2),
    Fired       = round(F_v, 2),
    RegularProd = round(P, 2),
    Overtime    = round(O, 2),
    Subcontract = round(S, 2),
    Inventory   = round(I, 2)
  )
  
  c_hire <- sum(H) * costs$hiring
  c_fire <- sum(F_v) * costs$firing
  c_hold <- sum(I) * costs$holding
  c_reg  <- sum(P) * costs$regular
  c_ot   <- sum(O) * costs$overtime
  c_sub  <- sum(S) * costs$subcontract
  c_tot  <- c_hire + c_fire + c_hold + c_reg + c_ot + c_sub
  
  cost_df <- data.frame(
    Cost_Item = c("Hiring Cost", "Firing Cost", "Holding Cost",
                  "Regular Production Cost", "Overtime Cost", "Subcontracting Cost", "TOTAL COST"),
    Amount    = round(c(c_hire, c_fire, c_hold, c_reg, c_ot, c_sub, c_tot), 2)
  )
  
  list(feasible = TRUE, plan = plan_df, costs = cost_df, W_raw = W, total_prod = P + O + S)
}

# --- HELPER 4: Transportation Method (NWC & Cheapest Cell First) ---
solve_transportation <- function(df, W0, I0, I_end, K, costs, ot_pct = 25, sub_cap = 500, method = "optimal") {
  n <- nrow(df)
  nd <- compute_net_demand(df$Demand, I0, I_end)
  
  reg_cap <- W0 * K * df$WorkingDays
  ot_cap  <- reg_cap * (ot_pct / 100)
  sub_vec <- rep(sub_cap, n)
  
  # Build sources: 3 sources per period (Reg, OT, Sub)
  n_src <- 3 * n
  src_period <- rep(1:n, each = 3)
  src_type   <- rep(c("Regular", "Overtime", "Subcontract"), times = n)
  src_cap    <- as.numeric(rbind(reg_cap, ot_cap, sub_vec))
  
  # Cost matrix (rows = sources, cols = n demand periods)
  M <- 1e9
  cost_mat <- matrix(M, nrow = n_src, ncol = n)
  for (s in 1:n_src) {
    i <- src_period[s]
    base_c <- switch(src_type[s],
                     "Regular"     = costs$regular,
                     "Overtime"    = costs$overtime,
                     "Subcontract" = costs$subcontract)
    for (j in i:n) {
      cost_mat[s, j] <- base_c + (j - i) * costs$holding
    }
  }
  
  alloc <- matrix(0, nrow = n_src, ncol = n)
  rem_sup <- src_cap
  rem_dem <- nd
  
  if (method == "nwc") {
    # North-West Corner (respecting no-backorder j >= i)
    for (j in 1:n) {
      for (s in 1:n_src) {
        if (rem_dem[j] <= 1e-9) break
        if (cost_mat[s, j] < M && rem_sup[s] > 1e-9) {
          qty <- min(rem_sup[s], rem_dem[j])
          alloc[s, j] <- qty
          rem_sup[s] <- rem_sup[s] - qty
          rem_dem[j] <- rem_dem[j] - qty
        }
      }
    }
  } else {
    # Optimal (Cheapest Cell First)
    cells <- expand.grid(s = 1:n_src, j = 1:n)
    cells$cost <- mapply(function(s, j) cost_mat[s, j], cells$s, cells$j)
    cells <- cells[cells$cost < M, ]
    cells <- cells[order(cells$cost, cells$j, cells$s), ]
    
    for (k in seq_len(nrow(cells))) {
      s <- cells$s[k]; j <- cells$j[k]
      if (rem_sup[s] > 1e-9 && rem_dem[j] > 1e-9) {
        qty <- min(rem_sup[s], rem_dem[j])
        alloc[s, j] <- qty
        rem_sup[s] <- rem_sup[s] - qty
        rem_dem[j] <- rem_dem[j] - qty
      }
    }
  }
  
  feasible <- all(rem_dem <= 1e-5)
  
  # Summarize by period
  reg_p <- numeric(n); ot_p <- numeric(n); sub_p <- numeric(n); inv <- numeric(n)
  c_hold <- 0
  for (s in 1:n_src) {
    i <- src_period[s]
    tot_s <- sum(alloc[s, ])
    if (src_type[s] == "Regular") reg_p[i] <- tot_s
    if (src_type[s] == "Overtime") ot_p[i] <- tot_s
    if (src_type[s] == "Subcontract") sub_p[i] <- tot_s
    for (j in i:n) {
      c_hold <- c_hold + alloc[s, j] * (j - i) * costs$holding
    }
  }
  
  prev_I <- I0
  for (t in 1:n) {
    inv[t] <- prev_I + reg_p[t] + ot_p[t] + sub_p[t] - df$Demand[t]
    prev_I <- inv[t]
  }
  
  plan_df <- data.frame(
    Period      = df$Period,
    Demand      = df$Demand,
    Workers     = rep(W0, n),
    RegularProd = round(reg_p, 2),
    Overtime    = round(ot_p, 2),
    Subcontract = round(sub_p, 2),
    Inventory   = round(inv, 2)
  )
  
  c_reg <- sum(reg_p) * costs$regular
  c_ot  <- sum(ot_p) * costs$overtime
  c_sub <- sum(sub_p) * costs$subcontract
  c_tot <- c_reg + c_ot + c_sub + c_hold
  
  cost_df <- data.frame(
    Cost_Item = c("Regular Production Cost", "Overtime Cost", "Subcontracting Cost", "Holding Cost", "TOTAL COST"),
    Amount    = round(c(c_reg, c_ot, c_sub, c_hold, c_tot), 2)
  )
  
  list(feasible = feasible, plan = plan_df, costs = cost_df, total_prod = reg_p + ot_p + sub_p)
}

# --- UI ---
ui <- page_navbar(
  title = "Production Planning App",
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  
  nav_menu(
    title = "Aggregate Planning",
    
    # TAB 1: Data & Parameters
    nav_panel(
      title = "1. Data & Parameters",
      layout_sidebar(
        sidebar = sidebar(
          width = 350,
          h5("Upload Data (Excel or CSV)"),
          fileInput("file_upload", "Columns: Period, Demand, WorkingDays", accept = c(".csv", ".xlsx", ".xls")),
          helpText("Double-click on Period names in the table to edit them."),
          hr(),
          h5("Plant Parameters"),
          numericInput("W0", "Starting Workforce (W0)", value = 100, min = 0),
          numericInput("I0", "Starting Inventory (I0)", value = 500, min = 0),
          numericInput("I_end", "Ending Inventory Target", value = 600, min = 0),
          hr(),
          h5("Productivity (K: units/worker/day)"),
          radioButtons("k_mode", "Input Mode:", choices = c("Direct Entry" = "direct", "Compute from Past Data" = "past")),
          conditionalPanel(
            condition = "input.k_mode == 'direct'",
            numericInput("K_direct", "K Value", value = 0.1465, min = 0.0001, step = 0.01)
          ),
          conditionalPanel(
            condition = "input.k_mode == 'past'",
            numericInput("past_units", "Past Units Produced", value = 20000, min = 1),
            numericInput("past_workers", "Past Number of Workers", value = 100, min = 1),
            numericInput("past_days", "Past Working Days", value = 250, min = 1),
            verbatimTextOutput("k_computed_text")
          )
        ),
        card(
          card_header("Demand & Working Days Data (Editable Period Names)"),
          DTOutput("data_table")
        ),
        card(
          card_header("Cost Parameters ($)"),
          layout_columns(
            numericInput("c_hire", "Hiring Cost ($/worker)", value = 500, min = 0),
            numericInput("c_fire", "Firing Cost ($/worker)", value = 1000, min = 0),
            numericInput("c_hold", "Holding Cost ($/unit/period)", value = 80, min = 0),
            numericInput("c_reg",  "Regular Time Cost ($/unit)", value = 100, min = 0),
            numericInput("c_ot",   "Overtime Cost ($/unit)", value = 150, min = 0),
            numericInput("c_sub",  "Subcontracting Cost ($/unit)", value = 180, min = 0)
          )
        )
      )
    ),
    
    # TAB 2: Heuristic Plans
    nav_panel(
      title = "2. Heuristic Plans",
      layout_sidebar(
        sidebar = sidebar(
          radioButtons("heur_type", "Select Heuristic Plan:",
                       choices = c("Zero-Inventory (Chase)" = "chase",
                                   "Constant-Workforce (Level)" = "level",
                                   "Mixed Plan" = "mixed")),
          conditionalPanel(
            condition = "input.heur_type == 'mixed'",
            uiOutput("mixed_periods_ui")
          )
        ),
        layout_columns(
          col_widths = c(6, 6),
          card(
            card_header("Original Plan (Fractional Workers Allowed)"),
            DTOutput("heur_table_orig"),
            br(),
            tableOutput("heur_cost_orig")
          ),
          card(
            card_header("Whole Workers Plan (Rounded Up)"),
            DTOutput("heur_table_whole"),
            br(),
            tableOutput("heur_cost_whole")
          )
        ),
        card(
          card_header("Cumulative Production vs. Cumulative Net Demand"),
          plotOutput("heur_plot", height = "350px")
        )
      )
    ),
    
    # TAB 3: Linear Programming
    nav_panel(
      title = "3. Linear Programming (LP)",
      layout_sidebar(
        sidebar = sidebar(
          h5("LP Model Options"),
          checkboxInput("lp_ot", "Allow Overtime", value = TRUE),
          conditionalPanel(
            condition = "input.lp_ot == true",
            numericInput("lp_ot_pct", "Max Overtime (% of Regular Capacity)", value = 25, min = 0, max = 100)
          ),
          checkboxInput("lp_idle", "Allow Idle Time", value = TRUE),
          checkboxInput("lp_sub", "Allow Subcontracting", value = TRUE)
        ),
        uiOutput("lp_status_ui"),
        layout_columns(
          col_widths = c(6, 6),
          card(
            card_header("Optimal LP Plan (Original)"),
            DTOutput("lp_table_orig"),
            br(),
            tableOutput("lp_cost_orig")
          ),
          card(
            card_header("Whole Workers LP Plan (Rounded Up)"),
            DTOutput("lp_table_whole"),
            br(),
            tableOutput("lp_cost_whole")
          )
        ),
        card(
          card_header("Cumulative Production vs. Cumulative Net Demand (LP)"),
          plotOutput("lp_plot", height = "350px")
        )
      )
    ),
    
    # TAB 4: Transportation Method
    nav_panel(
      title = "4. Transportation Method",
      layout_sidebar(
        sidebar = sidebar(
          h5("Capacity Settings"),
          numericInput("tr_ot_pct", "Max Overtime (% of Regular Capacity)", value = 25, min = 0, max = 100),
          numericInput("tr_sub_cap", "Max Subcontracting per Period (Units)", value = 1000, min = 0)
        ),
        uiOutput("tr_status_ui"),
        layout_columns(
          col_widths = c(6, 6),
          card(
            card_header("North-West Corner (Starting Solution)"),
            DTOutput("tr_table_nwc"),
            br(),
            tableOutput("tr_cost_nwc")
          ),
          card(
            card_header("Optimal Solution (Cheapest Cell First)"),
            DTOutput("tr_table_opt"),
            br(),
            tableOutput("tr_cost_opt")
          )
        ),
        card(
          card_header("Cumulative Production vs. Cumulative Net Demand (Transportation)"),
          plotOutput("tr_plot", height = "350px")
        )
      )
    ),
    
    # TAB 5: Disaggregation (Square-Root Rule)
    nav_panel(
      title = "5. Disaggregation",
      layout_sidebar(
        sidebar = sidebar(
          h5("Disaggregation Settings"),
          selectInput("disagg_source", "Aggregate Plan to Disaggregate:",
                      choices = c("Heuristic Plan (Current)" = "heur",
                                  "Linear Programming (Optimal)" = "lp",
                                  "Transportation (Optimal)" = "tr")),
          helpText("Double-click cells in the Product Families table to edit Demand, Setup Cost (A), or Holding Cost (h)."),
          actionButton("add_family", "Add Product Family", class = "btn-primary btn-sm"),
          actionButton("rem_family", "Remove Last Family", class = "btn-outline-danger btn-sm")
        ),
        card(
          card_header("Product Families Parameters & Square-Root Rule Weights"),
          DTOutput("family_table")
        ),
        card(
          card_header("Disaggregated Production Plan by Product Family"),
          DTOutput("disagg_table")
        ),
        card(
          card_header("Disaggregated Production Chart"),
          plotOutput("disagg_plot", height = "350px")
        )
      )
    )
  )
)

# --- SERVER ---
server <- function(input, output, session) {
  
  rv <- reactiveValues(
    df = data.frame(
      Period      = c("Jan", "Feb", "Mar", "Apr", "May", "Jun"),
      Demand      = c(1280, 640, 900, 1200, 2000, 1400),
      WorkingDays = c(20, 24, 18, 26, 22, 15),
      stringsAsFactors = FALSE
    ),
    families = data.frame(
      Family      = c("Family A", "Family B", "Family C"),
      DemandShare = c(500, 300, 200),
      SetupCost   = c(100, 150, 120),
      HoldingCost = c(10, 12, 8),
      stringsAsFactors = FALSE
    )
  )
  
  observeEvent(input$file_upload, {
    req(input$file_upload)
    ext <- tools::file_ext(input$file_upload$name)
    uploaded <- if (ext %in% c("xlsx", "xls")) {
      as.data.frame(read_excel(input$file_upload$datapath))
    } else {
      read.csv(input$file_upload$datapath, stringsAsFactors = FALSE)
    }
    colnames(uploaded)[1:3] <- c("Period", "Demand", "WorkingDays")
    uploaded$Period <- as.character(uploaded$Period)
    uploaded$Demand <- as.numeric(uploaded$Demand)
    uploaded$WorkingDays <- as.numeric(uploaded$WorkingDays)
    rv$df <- uploaded[, 1:3]
  })
  
  output$data_table <- renderDT({
    datatable(rv$df, editable = list(target = "cell", disable = list(columns = c(2, 3))),
              options = list(dom = 't', pageLength = 24), rownames = FALSE)
  })
  
  observeEvent(input$data_table_cell_edit, {
    info <- input$data_table_cell_edit
    if (info$col == 0) rv$df[info$row, 1] <- as.character(info$value)
  })
  
  K_val <- reactive({
    if (input$k_mode == "direct") input$K_direct else input$past_units / (input$past_workers * input$past_days)
  })
  
  output$k_computed_text <- renderText({
    paste("Computed K =", round(K_val(), 4), "units/worker/day")
  })
  
  all_costs <- reactive({
    list(hiring = input$c_hire, firing = input$c_fire, holding = input$c_hold,
         regular = input$c_reg, overtime = input$c_ot, subcontract = input$c_sub)
  })
  
  # --- HEURISTIC SERVER ---
  output$mixed_periods_ui <- renderUI({
    req(nrow(rv$df) > 1)
    checkboxGroupInput("change_periods", "Select periods where workforce changes:",
                       choices = setNames(2:nrow(rv$df), rv$df$Period[-1]),
                       selected = ceiling(nrow(rv$df) / 2) + 1)
  })
  
  heur_results <- reactive({
    df <- rv$df; n <- nrow(df); K <- K_val()
    nd <- compute_net_demand(df$Demand, input$I0, input$I_end)
    costs <- all_costs()
    
    if (input$heur_type == "chase") {
      W_orig <- nd / (K * df$WorkingDays)
    } else if (input$heur_type == "level") {
      W_orig <- rep(max(cumsum(nd) / (K * cumsum(df$WorkingDays))), n)
    } else {
      starts <- sort(unique(c(1, as.numeric(input$change_periods))))
      ends   <- c(starts[-1] - 1, n)
      W_orig <- numeric(n); curr_I <- input$I0
      for (s in seq_along(starts)) {
        idx <- starts[s]:ends[s]
        seg_I_end <- if (s == length(starts)) input$I_end else 0
        seg_nd <- compute_net_demand(df$Demand[idx], curr_I, seg_I_end)
        W_seg  <- max(cumsum(seg_nd) / (K * cumsum(df$WorkingDays[idx])))
        W_orig[idx] <- W_seg
        curr_I <- curr_I + sum(W_seg * K * df$WorkingDays[idx]) - sum(df$Demand[idx])
      }
    }
    
    list(
      orig  = compute_plan(df, W_orig, input$W0, input$I0, K, costs),
      whole = compute_plan(df, ceiling(W_orig), input$W0, input$I0, K, costs),
      nd    = nd
    )
  })
  
  output$heur_table_orig  <- renderDT({ datatable(heur_results()$orig$plan,  options = list(dom = 't', scrollX = TRUE), rownames = FALSE) })
  output$heur_cost_orig   <- renderTable({ heur_results()$orig$costs })
  output$heur_table_whole <- renderDT({ datatable(heur_results()$whole$plan, options = list(dom = 't', scrollX = TRUE), rownames = FALSE) })
  output$heur_cost_whole  <- renderTable({ heur_results()$whole$costs })
  
  output$heur_plot <- renderPlot({
    res <- heur_results()
    plot_df <- data.frame(
      Period = factor(rv$df$Period, levels = rv$df$Period),
      Cum_Net_Demand = cumsum(res$nd),
      Cum_Prod_Orig  = cumsum(res$orig$plan$Production),
      Cum_Prod_Whole = cumsum(res$whole$plan$Production)
    )
    ggplot(plot_df, aes(x = Period, group = 1)) +
      geom_line(aes(y = Cum_Net_Demand, color = "Cumulative Net Demand"), linewidth = 1.2) +
      geom_point(aes(y = Cum_Net_Demand, color = "Cumulative Net Demand"), size = 3) +
      geom_line(aes(y = Cum_Prod_Orig, color = "Cum. Production (Original)"), linewidth = 1, linetype = "dashed") +
      geom_line(aes(y = Cum_Prod_Whole, color = "Cum. Production (Whole Workers)"), linewidth = 1) +
      labs(y = "Units", x = "Period", color = "Legend") + theme_minimal(base_size = 13)
  })
  
  # --- LP SERVER ---
  lp_results <- reactive({
    df <- rv$df; K <- K_val()
    nd <- compute_net_demand(df$Demand, input$I0, input$I_end)
    costs <- all_costs()
    
    orig <- solve_lp_plan(df, input$W0, input$I0, input$I_end, K, costs,
                          allow_ot = input$lp_ot, ot_max_pct = input$lp_ot_pct,
                          allow_idle = input$lp_idle, allow_sub = input$lp_sub)
    whole <- if (orig$feasible) {
      solve_lp_plan(df, input$W0, input$I0, input$I_end, K, costs,
                    allow_ot = input$lp_ot, ot_max_pct = input$lp_ot_pct,
                    allow_idle = input$lp_idle, allow_sub = input$lp_sub,
                    fixed_W = ceiling(orig$W_raw))
    } else list(feasible = FALSE)
    
    list(orig = orig, whole = whole, nd = nd)
  })
  
  output$lp_status_ui <- renderUI({
    if (!lp_results()$orig$feasible) div(class = "alert alert-danger", "No feasible LP solution found.")
  })
  output$lp_table_orig  <- renderDT({ req(lp_results()$orig$feasible); datatable(lp_results()$orig$plan, options = list(dom = 't', scrollX = TRUE), rownames = FALSE) })
  output$lp_cost_orig   <- renderTable({ req(lp_results()$orig$feasible); lp_results()$orig$costs })
  output$lp_table_whole <- renderDT({ req(lp_results()$whole$feasible); datatable(lp_results()$whole$plan, options = list(dom = 't', scrollX = TRUE), rownames = FALSE) })
  output$lp_cost_whole  <- renderTable({ req(lp_results()$whole$feasible); lp_results()$whole$costs })
  
  output$lp_plot <- renderPlot({
    req(lp_results()$orig$feasible)
    res <- lp_results()
    plot_df <- data.frame(
      Period = factor(rv$df$Period, levels = rv$df$Period),
      Cum_Net_Demand = cumsum(res$nd),
      Cum_Prod_Orig  = cumsum(res$orig$total_prod),
      Cum_Prod_Whole = if (res$whole$feasible) cumsum(res$whole$total_prod) else NA
    )
    ggplot(plot_df, aes(x = Period, group = 1)) +
      geom_line(aes(y = Cum_Net_Demand, color = "Cumulative Net Demand"), linewidth = 1.2) +
      geom_point(aes(y = Cum_Net_Demand, color = "Cumulative Net Demand"), size = 3) +
      geom_line(aes(y = Cum_Prod_Orig, color = "Cum. Production (Original LP)"), linewidth = 1, linetype = "dashed") +
      geom_line(aes(y = Cum_Prod_Whole, color = "Cum. Production (Whole Workers)"), linewidth = 1) +
      labs(y = "Units", x = "Period", color = "Legend") + theme_minimal(base_size = 13)
  })
  
  # --- TRANSPORTATION SERVER ---
  tr_results <- reactive({
    df <- rv$df; K <- K_val()
    nd <- compute_net_demand(df$Demand, input$I0, input$I_end)
    costs <- all_costs()
    nwc <- solve_transportation(df, input$W0, input$I0, input$I_end, K, costs, input$tr_ot_pct, input$tr_sub_cap, "nwc")
    opt <- solve_transportation(df, input$W0, input$I0, input$I_end, K, costs, input$tr_ot_pct, input$tr_sub_cap, "optimal")
    list(nwc = nwc, opt = opt, nd = nd)
  })
  
  output$tr_status_ui <- renderUI({
    if (!tr_results()$opt$feasible) {
      div(class = "alert alert-warning", "Total capacity is not enough to meet all net demand. Increase W0, Overtime %, or Subcontracting capacity.")
    }
  })
  output$tr_table_nwc <- renderDT({ datatable(tr_results()$nwc$plan, options = list(dom = 't', scrollX = TRUE), rownames = FALSE) })
  output$tr_cost_nwc  <- renderTable({ tr_results()$nwc$costs })
  output$tr_table_opt <- renderDT({ datatable(tr_results()$opt$plan, options = list(dom = 't', scrollX = TRUE), rownames = FALSE) })
  output$tr_cost_opt  <- renderTable({ tr_results()$opt$costs })
  
  output$tr_plot <- renderPlot({
    res <- tr_results()
    plot_df <- data.frame(
      Period = factor(rv$df$Period, levels = rv$df$Period),
      Cum_Net_Demand = cumsum(res$nd),
      Cum_Prod_NWC   = cumsum(res$nwc$total_prod),
      Cum_Prod_Opt   = cumsum(res$opt$total_prod)
    )
    ggplot(plot_df, aes(x = Period, group = 1)) +
      geom_line(aes(y = Cum_Net_Demand, color = "Cumulative Net Demand"), linewidth = 1.2) +
      geom_point(aes(y = Cum_Net_Demand, color = "Cumulative Net Demand"), size = 3) +
      geom_line(aes(y = Cum_Prod_NWC, color = "Cum. Production (North-West Corner)"), linewidth = 1, linetype = "dashed") +
      geom_line(aes(y = Cum_Prod_Opt, color = "Cum. Production (Optimal)"), linewidth = 1) +
      labs(y = "Units", x = "Period", color = "Legend") + theme_minimal(base_size = 13)
  })
  
  # --- DISAGGREGATION SERVER (SQUARE-ROOT RULE) ---
  observeEvent(input$add_family, {
    k <- nrow(rv$families) + 1
    rv$families <- rbind(rv$families, data.frame(
      Family = paste("Family", LETTERS[min(k, 26)]),
      DemandShare = 200, SetupCost = 100, HoldingCost = 10, stringsAsFactors = FALSE
    ))
  })
  
  observeEvent(input$rem_family, {
    if (nrow(rv$families) > 2) rv$families <- rv$families[-nrow(rv$families), ]
  })
  
  observeEvent(input$family_table_cell_edit, {
    info <- input$family_table_cell_edit
    col_idx <- info$col + 1
    if (col_idx == 1) {
      rv$families[info$row, 1] <- as.character(info$value)
    } else if (col_idx %in% 2:4) {
      val <- as.numeric(info$value)
      if (!is.na(val) && val > 0) rv$families[info$row, col_idx] <- val
    }
  })
  
  family_weights <- reactive({
    fam <- rv$families
    raw_sqrt <- sqrt((fam$SetupCost * fam$DemandShare) / fam$HoldingCost)
    fam$Sqrt_Weight_Pct <- round((raw_sqrt / sum(raw_sqrt)) * 100, 2)
    fam
  })
  
  output$family_table <- renderDT({
    datatable(family_weights(), editable = list(target = "cell", disable = list(columns = 5)),
              options = list(dom = 't'), rownames = FALSE)
  })
  
  disagg_data <- reactive({
    agg_prod <- if (input$disagg_source == "heur") {
      heur_results()$orig$plan$Production
    } else if (input$disagg_source == "lp" && lp_results()$orig$feasible) {
      lp_results()$orig$total_prod
    } else {
      tr_results()$opt$total_prod
    }
    
    fam <- family_weights()
    w   <- fam$Sqrt_Weight_Pct / 100
    
    res <- data.frame(Period = rv$df$Period, Aggregate_Production = round(agg_prod, 2))
    for (i in seq_len(nrow(fam))) {
      res[[fam$Family[i]]] <- round(agg_prod * w[i], 2)
    }
    res
  })
  
  output$disagg_table <- renderDT({
    datatable(disagg_data(), options = list(dom = 't', scrollX = TRUE), rownames = FALSE)
  })
  
  output$disagg_plot <- renderPlot({
    df_d <- disagg_data()
    fam_names <- rv$families$Family
    plot_list <- lapply(fam_names, function(fn) {
      data.frame(Period = factor(df_d$Period, levels = df_d$Period), Family = fn, Production = df_d[[fn]])
    })
    plot_df <- do.call(rbind, plot_list)
    ggplot(plot_df, aes(x = Period, y = Production, fill = Family)) +
      geom_col(position = "stack") +
      labs(y = "Production (Units)", x = "Period", fill = "Product Family") +
      theme_minimal(base_size = 13)
  })
}

shinyApp(ui, server)
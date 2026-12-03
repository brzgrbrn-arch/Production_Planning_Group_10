library(shiny)
library(bslib)
library(DT)
library(ggplot2)
library(lpSolve)

# --- HELPER 1: Pairwise Exchange (CRAFT) ---
run_craft <- function(coords_df, flow_mat) {
  n <- nrow(coords_df)
  calc_cost <- function(xy, fmat) {
    dmat <- as.matrix(dist(xy, method = "manhattan"))
    sum(fmat * dmat)
  }
  
  curr_coords <- coords_df
  curr_cost   <- calc_cost(curr_coords[, c("X", "Y")], flow_mat)
  iter_log <- list()
  iter <- 1
  
  repeat {
    cand_list <- list()
    best_cost <- curr_cost
    best_pair <- NULL
    
    for (i in 1:(n - 1)) {
      for (j in (i + 1):n) {
        tmp <- curr_coords
        tmp[c(i, j), c("X", "Y")] <- curr_coords[c(j, i), c("X", "Y")]
        new_c <- calc_cost(tmp[, c("X", "Y")], flow_mat)
        
        cand_list[[length(cand_list) + 1]] <- data.frame(
          Iteration = iter,
          Swap      = paste(curr_coords$Department[i], "<->", curr_coords$Department[j]),
          New_Cost  = round(new_c, 2),
          Savings   = round(curr_cost - new_c, 2),
          stringsAsFactors = FALSE
        )
        
        if (new_c < best_cost - 1e-6) {
          best_cost <- new_c
          best_pair <- c(i, j)
        }
      }
    }
    
    cand_df <- do.call(rbind, cand_list)
    cand_df$Selected <- ""
    
    if (!is.null(best_pair)) {
      best_label <- paste(curr_coords$Department[best_pair[1]], "<->", curr_coords$Department[best_pair[2]])
      cand_df$Selected[cand_df$Swap == best_label] <- "BEST SWAP"
      iter_log[[iter]] <- cand_df
      curr_coords[best_pair, c("X", "Y")] <- curr_coords[rev(best_pair), c("X", "Y")]
      curr_cost <- best_cost
      iter <- iter + 1
    } else {
      cand_df$Selected[1] <- "No Improvement (Stop)"
      iter_log[[iter]] <- cand_df
      break
    }
    if (iter > 50) break
  }
  
  list(final_coords = curr_coords, final_cost = curr_cost, all_iters = do.call(rbind, iter_log))
}

# --- HELPER 2: Weighted Median (Rectilinear Minisum) ---
weighted_median_info <- function(names_vec, coord_vec, weight_vec) {
  ord <- order(coord_vec)
  df <- data.frame(
    Point      = names_vec[ord],
    Coordinate = coord_vec[ord],
    Weight     = weight_vec[ord],
    stringsAsFactors = FALSE
  )
  df$Cum_Weight <- cumsum(df$Weight)
  half_w <- sum(df$Weight) / 2
  med_idx <- which(df$Cum_Weight >= half_w)[1]
  df$Is_Median <- ifelse(seq_len(nrow(df)) == med_idx, "MEDIAN", "")
  list(table = df, optimal = df$Coordinate[med_idx], half_weight = half_w)
}

# --- HELPER 3: Weiszfeld Iterative Method (Euclidean Minisum) ---
run_weiszfeld <- function(x, y, w, max_iter = 30, tol = 1e-4) {
  cx <- sum(w * x) / sum(w)
  cy <- sum(w * y) / sum(w)
  
  calc_obj <- function(px, py) sum(w * sqrt((px - x)^2 + (py - y)^2))
  
  iters <- list()
  iters[[1]] <- data.frame(
    Iteration = 0,
    X = round(cx, 4),
    Y = round(cy, 4),
    Total_Load_Dist = round(calc_obj(cx, cy), 4),
    Step_Change = NA
  )
  
  for (k in 1:max_iter) {
    d <- sqrt((cx - x)^2 + (cy - y)^2)
    d_safe <- pmax(d, 1e-6)
    nx <- sum(w * x / d_safe) / sum(w / d_safe)
    ny <- sum(w * y / d_safe) / sum(w / d_safe)
    step <- sqrt((nx - cx)^2 + (ny - cy)^2)
    
    iters[[k + 1]] <- data.frame(
      Iteration = k,
      X = round(nx, 4),
      Y = round(ny, 4),
      Total_Load_Dist = round(calc_obj(nx, ny), 4),
      Step_Change = round(step, 6)
    )
    
    cx <- nx; cy <- ny
    if (step < tol) break
  }
  
  list(table = do.call(rbind, iters), opt_x = cx, opt_y = cy, opt_obj = calc_obj(cx, cy))
}

# --- UI ---
ui <- page_navbar(
  title = "Facility Layout & Location App",
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  
  # ==========================================
  # MENU 1: FACILITY LAYOUT
  # ==========================================
  nav_menu(
    title = "Facility Layout",
    
    nav_panel(
      title = "1. From-to Chart",
      layout_sidebar(
        sidebar = sidebar(
          numericInput("ft_n", "Number of Departments", value = 4, min = 2, max = 10),
          numericInput("ft_unit_cost", "Cost per Unit Distance ($)", value = 2, min = 0.01, step = 0.5),
          actionButton("ft_reset", "Reset Matrices", class = "btn-secondary btn-sm"),
          hr(),
          helpText("Double-click any cell in Trips or Distance matrices to edit values.")
        ),
        layout_columns(
          col_widths = c(6, 6),
          card(card_header("Trips Matrix (Editable)"), DTOutput("ft_trips_tbl")),
          card(card_header("Distance Matrix (Editable)"), DTOutput("ft_dist_tbl"))
        ),
        card(
          card_header("Cost Matrix (Trips × Distance × Unit Cost) — Largest Cells Highlighted"),
          DTOutput("ft_cost_tbl"),
          br(),
          h5(textOutput("ft_total_cost_txt"))
        )
      )
    ),
    
    nav_panel(
      title = "2. Assignment Model (Hungarian)",
      layout_sidebar(
        sidebar = sidebar(
          numericInput("asg_m", "Number of Machines", value = 3, min = 2, max = 10),
          numericInput("asg_l", "Number of Locations", value = 4, min = 2, max = 10),
          actionButton("asg_reset", "Reset Cost Matrix", class = "btn-secondary btn-sm"),
          hr(),
          helpText("Double-click cells to edit costs. Type 'M' for disallowed pairs. Dummy machines are added automatically if Locations > Machines.")
        ),
        card(
          card_header("Machine-to-Location Cost Matrix (Type 'M' if Not Allowed)"),
          DTOutput("asg_input_tbl")
        ),
        card(
          card_header("Optimal Assignment (Hungarian Method)"),
          DTOutput("asg_result_tbl"),
          br(),
          h5(textOutput("asg_total_cost_txt"))
        )
      )
    ),
    
    nav_panel(
      title = "3. Pairwise Exchange (CRAFT)",
      layout_sidebar(
        sidebar = sidebar(
          numericInput("cr_n", "Number of Departments", value = 4, min = 3, max = 8),
          actionButton("cr_reset", "Reset CRAFT Data", class = "btn-secondary btn-sm"),
          hr(),
          helpText("Edit department centroids (X, Y) and Flow matrix. Minimizes Flow × Rectilinear Distance.")
        ),
        layout_columns(
          col_widths = c(5, 7),
          card(card_header("Initial Centroids (Editable)"), DTOutput("cr_coords_tbl")),
          card(card_header("Flow Matrix (Editable)"), DTOutput("cr_flow_tbl"))
        ),
        card(
          card_header("Iteration Details (All Candidate Pairwise Exchanges)"),
          DTOutput("cr_iter_tbl")
        ),
        layout_columns(
          col_widths = c(5, 7),
          card(
            card_header("Final Optimal Layout"),
            DTOutput("cr_final_tbl"),
            br(),
            h5(textOutput("cr_final_cost_txt"))
          ),
          card(
            card_header("Final Department Centroids Plot"),
            plotOutput("cr_plot", height = "300px")
          )
        )
      )
    )
  ),
  
  # ==========================================
  # MENU 2: FACILITY LOCATION
  # ==========================================
  nav_menu(
    title = "Facility Location",
    
    # SUB-MODULE 1: Weighted Factor Rating & Break-Even
    nav_panel(
      title = "1. Factor Rating & Break-Even",
      navset_card_tab(
        nav_panel(
          title = "Weighted Factor Rating",
          layout_sidebar(
            sidebar = sidebar(
              helpText("Double-click cells to edit Factor names, Weights, or Site Scores."),
              actionButton("wfr_add_fac", "Add Factor", class = "btn-primary btn-sm"),
              actionButton("wfr_rem_fac", "Remove Last Factor", class = "btn-outline-danger btn-sm")
            ),
            card(card_header("Factors, Weights & Candidate Site Scores (Editable)"), DTOutput("wfr_input_tbl")),
            card(card_header("Weighted Scores & Site Ranking"), DTOutput("wfr_rank_tbl"))
          )
        ),
        nav_panel(
          title = "Break-Even Analysis",
          layout_sidebar(
            sidebar = sidebar(
              numericInput("be_vol", "Target Production Volume (Units)", value = 2500, min = 0, step = 100),
              numericInput("be_max_vol", "Max Chart Volume", value = 6000, min = 100, step = 500),
              helpText("Double-click FixedCost or VariableCost cells in the table to edit.")
            ),
            layout_columns(
              col_widths = c(5, 7),
              card(
                card_header("Site Costs (Editable)"),
                DTOutput("be_input_tbl"),
                br(),
                h5(textOutput("be_best_txt"))
              ),
              card(
                card_header("Crossover Volumes"),
                DTOutput("be_cross_tbl")
              )
            ),
            card(
              card_header("Total Cost Lines (Break-Even Chart)"),
              plotOutput("be_plot", height = "350px")
            )
          )
        )
      )
    ),
    
    # SUB-MODULE 2: Load-Distance & Centre of Gravity
    nav_panel(
      title = "2. Load-Distance & Centre of Gravity",
      layout_sidebar(
        sidebar = sidebar(
          radioButtons("ld_metric", "Distance Metric:",
                       choices = c("Rectilinear (Manhattan)" = "rectilinear",
                                   "Euclidean (Straight-Line)" = "euclidean")),
          hr(),
          helpText("Double-click cells to edit Existing Points (X, Y, Load) or Candidate Sites (X, Y)."),
          actionButton("ld_add_pt", "Add Existing Point", class = "btn-primary btn-sm"),
          actionButton("ld_rem_pt", "Remove Last Point", class = "btn-outline-danger btn-sm")
        ),
        layout_columns(
          col_widths = c(6, 6),
          card(card_header("Existing Points & Loads (Editable)"), DTOutput("ld_pts_tbl")),
          card(card_header("Candidate Sites (Editable)"), DTOutput("ld_cand_tbl"))
        ),
        layout_columns(
          col_widths = c(5, 7),
          card(
            card_header("Load-Distance Scores & Centre of Gravity"),
            h5(textOutput("ld_cog_txt")),
            br(),
            DTOutput("ld_res_tbl")
          ),
          card(
            card_header("Locations & Centre of Gravity Map"),
            plotOutput("ld_plot", height = "330px")
          )
        )
      )
    ),
    
    # SUB-MODULE 3: Single New Facility
    nav_panel(
      title = "3. Single New Facility",
      layout_sidebar(
        sidebar = sidebar(
          numericInput("snf_max_iter", "Weiszfeld Max Iterations", value = 25, min = 5, max = 100),
          numericInput("snf_tol", "Convergence Tolerance", value = 0.001, min = 0.00001, step = 0.001),
          hr(),
          helpText("Uses the Existing Points & Loads table from the Load-Distance tab. You can also edit them directly below.")
        ),
        card(
          card_header("Rectilinear Minisum — Weighted Median Rule"),
          h5(textOutput("snf_rect_txt")),
          layout_columns(
            col_widths = c(6, 6),
            card(card_header("Sorted X Coordinates & Cumulative Weights"), DTOutput("snf_med_x")),
            card(card_header("Sorted Y Coordinates & Cumulative Weights"), DTOutput("snf_med_y"))
          )
        ),
        card(
          card_header("Euclidean Minisum — Iterative Weiszfeld Method (Started from Centre of Gravity)"),
          h5(textOutput("snf_euc_txt")),
          layout_columns(
            col_widths = c(6, 6),
            DTOutput("snf_weisz_tbl"),
            plotOutput("snf_plot", height = "350px")
          )
        )
      )
    )
  )
)

# --- SERVER ---
server <- function(input, output, session) {
  
  # ==========================================
  # FACILITY LAYOUT SERVERS
  # ==========================================
  
  # 1. From-to Chart
  ft_rv <- reactiveValues(
    trips = matrix(c(0, 10, 5, 2, 10, 0, 8, 4, 5, 8, 0, 12, 2, 4, 12, 0), nrow = 4, byrow = TRUE),
    dist  = matrix(c(0, 20, 40, 60, 20, 0, 20, 40, 40, 20, 0, 20, 60, 40, 20, 0), nrow = 4, byrow = TRUE)
  )
  
  observeEvent(list(input$ft_n, input$ft_reset), {
    n <- input$ft_n
    if (nrow(ft_rv$trips) != n || input$ft_reset > 0) {
      t_mat <- matrix(5, nrow = n, ncol = n); diag(t_mat) <- 0
      d_mat <- abs(outer(1:n, 1:n, "-")) * 20
      ft_rv$trips <- t_mat; ft_rv$dist <- d_mat
    }
  }, ignoreInit = TRUE)
  
  output$ft_trips_tbl <- renderDT({
    df <- as.data.frame(ft_rv$trips)
    colnames(df) <- rownames(df) <- paste0("Dept ", 1:nrow(df))
    datatable(df, editable = "cell", options = list(dom = 't', ordering = FALSE))
  })
  observeEvent(input$ft_trips_tbl_cell_edit, {
    info <- input$ft_trips_tbl_cell_edit; val <- as.numeric(info$value)
    if (!is.na(val) && val >= 0) ft_rv$trips[info$row, info$col] <- val
  })
  
  output$ft_dist_tbl <- renderDT({
    df <- as.data.frame(ft_rv$dist)
    colnames(df) <- rownames(df) <- paste0("Dept ", 1:nrow(df))
    datatable(df, editable = "cell", options = list(dom = 't', ordering = FALSE))
  })
  observeEvent(input$ft_dist_tbl_cell_edit, {
    info <- input$ft_dist_tbl_cell_edit; val <- as.numeric(info$value)
    if (!is.na(val) && val >= 0) ft_rv$dist[info$row, info$col] <- val
  })
  
  ft_cost_calc <- reactive({
    c_mat <- ft_rv$trips * ft_rv$dist * input$ft_unit_cost
    n <- nrow(c_mat)
    full_mat <- rbind(cbind(c_mat, Row_Total = rowSums(c_mat)), Col_Total = c(colSums(c_mat), sum(c_mat)))
    colnames(full_mat) <- c(paste0("Dept ", 1:n), "Row Total")
    rownames(full_mat) <- c(paste0("Dept ", 1:n), "Col Total")
    pos_vals <- c_mat[c_mat > 0]
    thresh <- if (length(pos_vals) > 0) quantile(pos_vals, 0.8) else Inf
    list(df = as.data.frame(round(full_mat, 2)), total = sum(c_mat), thresh = thresh, n = n)
  })
  
  output$ft_cost_tbl <- renderDT({
    res <- ft_cost_calc()
    dt <- datatable(res$df, options = list(dom = 't', ordering = FALSE))
    if (is.finite(res$thresh)) {
      dt <- formatStyle(dt, columns = 1:res$n,
                        backgroundColor = styleInterval(res$thresh - 1e-6, c("white", "#ffcccc")),
                        fontWeight = styleInterval(res$thresh - 1e-6, c("normal", "bold")))
    }
    dt
  })
  output$ft_total_cost_txt <- renderText({ paste("Total Material Handling Cost: $", round(ft_cost_calc()$total, 2)) })
  
  # 2. Assignment Model (Hungarian)
  asg_rv <- reactiveValues(
    mat = matrix(c("10", "15", "M", "12", "14", "11", "16", "13", "M", "18", "12", "10"), nrow = 3, byrow = TRUE)
  )
  
  observeEvent(list(input$asg_m, input$asg_l, input$asg_reset), {
    m <- input$asg_m; l <- input$asg_l
    if (nrow(asg_rv$mat) != m || ncol(asg_rv$mat) != l || input$asg_reset > 0) {
      set.seed(42)
      asg_rv$mat <- matrix(as.character(sample(10:25, m * l, replace = TRUE)), nrow = m, ncol = l)
    }
  }, ignoreInit = TRUE)
  
  output$asg_input_tbl <- renderDT({
    df <- as.data.frame(asg_rv$mat, stringsAsFactors = FALSE)
    rownames(df) <- paste0("Machine ", 1:nrow(df)); colnames(df) <- paste0("Loc ", 1:ncol(df))
    datatable(df, editable = "cell", options = list(dom = 't', ordering = FALSE))
  })
  observeEvent(input$asg_input_tbl_cell_edit, {
    info <- input$asg_input_tbl_cell_edit
    asg_rv$mat[info$row, info$col] <- trimws(as.character(info$value))
  })
  
  asg_solution <- reactive({
    raw <- asg_rv$mat; m <- nrow(raw); l <- ncol(raw); BIG_M <- 1e7
    num_mat <- suppressWarnings(apply(raw, 2, function(col) ifelse(toupper(col) == "M", BIG_M, as.numeric(col))))
    if (!is.matrix(num_mat)) num_mat <- matrix(num_mat, nrow = m, ncol = l)
    num_mat[is.na(num_mat)] <- BIG_M
    
    r_names <- paste0("Machine ", 1:m); c_names <- paste0("Loc ", 1:l)
    if (l > m) {
      num_mat <- rbind(num_mat, matrix(0, nrow = l - m, ncol = l))
      r_names <- c(r_names, paste0("Dummy Machine ", 1:(l - m)))
    } else if (m > l) {
      num_mat <- cbind(num_mat, matrix(0, nrow = m, ncol = m - l))
      c_names <- c(c_names, paste0("Dummy Loc ", 1:(m - l)))
    }
    
    sol <- lp.assign(num_mat); assign_mat <- sol$solution
    res_df <- do.call(rbind, lapply(1:nrow(assign_mat), function(i) {
      j <- which.max(assign_mat[i, ]); cv <- num_mat[i, j]
      data.frame(Machine = r_names[i], Assigned_Location = c_names[j],
                 Cost = ifelse(cv >= BIG_M, "INFEASIBLE (M)", round(cv, 2)), stringsAsFactors = FALSE)
    }))
    infeas <- any(res_df$Cost == "INFEASIBLE (M)")
    list(df = res_df, total = if (infeas) NA else sol$objval, infeasible = infeas)
  })
  
  output$asg_result_tbl <- renderDT({ datatable(asg_solution()$df, options = list(dom = 't', ordering = FALSE), rownames = FALSE) })
  output$asg_total_cost_txt <- renderText({
    sol <- asg_solution()
    if (sol$infeasible) "No feasible assignment without using disallowed (M) cells!"
    else paste("Optimal Total Assignment Cost: $", round(sol$total, 2))
  })
  
  # 3. Pairwise Exchange (CRAFT)
  cr_rv <- reactiveValues(
    coords = data.frame(Department = c("Dept A", "Dept B", "Dept C", "Dept D"), X = c(10, 30, 10, 30), Y = c(20, 20, 5, 5), stringsAsFactors = FALSE),
    flow   = matrix(c(0, 10, 5, 25, 10, 0, 20, 5, 5, 20, 0, 15, 25, 5, 15, 0), nrow = 4, byrow = TRUE)
  )
  
  observeEvent(list(input$cr_n, input$cr_reset), {
    n <- input$cr_n
    if (nrow(cr_rv$coords) != n || input$cr_reset > 0) {
      cr_rv$coords <- data.frame(Department = paste("Dept", LETTERS[1:n]), X = seq(10, by = 15, length.out = n), Y = rep(c(10, 25), length.out = n), stringsAsFactors = FALSE)
      set.seed(10); f <- matrix(sample(5:25, n * n, replace = TRUE), nrow = n, ncol = n)
      f <- round((f + t(f)) / 2); diag(f) <- 0; cr_rv$flow <- f
    }
  }, ignoreInit = TRUE)
  
  output$cr_coords_tbl <- renderDT({
    datatable(cr_rv$coords, editable = list(target = "cell", disable = list(columns = 0)), options = list(dom = 't', ordering = FALSE), rownames = FALSE)
  })
  observeEvent(input$cr_coords_tbl_cell_edit, {
    info <- input$cr_coords_tbl_cell_edit; col_i <- info$col + 1; val <- as.numeric(info$value)
    if (col_i %in% 2:3 && !is.na(val)) cr_rv$coords[info$row, col_i] <- val
  })
  
  output$cr_flow_tbl <- renderDT({
    df <- as.data.frame(cr_rv$flow); colnames(df) <- rownames(df) <- cr_rv$coords$Department
    datatable(df, editable = "cell", options = list(dom = 't', ordering = FALSE))
  })
  observeEvent(input$cr_flow_tbl_cell_edit, {
    info <- input$cr_flow_tbl_cell_edit; val <- as.numeric(info$value)
    if (!is.na(val) && val >= 0) cr_rv$flow[info$row, info$col] <- val
  })
  
  craft_res <- reactive({ run_craft(cr_rv$coords, cr_rv$flow) })
  output$cr_iter_tbl  <- renderDT({ datatable(craft_res()$all_iters, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE) })
  output$cr_final_tbl <- renderDT({ datatable(craft_res()$final_coords, options = list(dom = 't', ordering = FALSE), rownames = FALSE) })
  output$cr_final_cost_txt <- renderText({ paste("Final Total Cost (Flow × Rectilinear Distance):", round(craft_res()$final_cost, 2)) })
  output$cr_plot <- renderPlot({
    df <- craft_res()$final_coords
    ggplot(df, aes(x = X, y = Y, label = Department)) +
      geom_point(size = 8, color = "#2c3e50") + geom_text(vjust = -1.5, fontface = "bold", size = 4.5) +
      expand_limits(x = c(min(df$X) - 5, max(df$X) + 5), y = c(min(df$Y) - 5, max(df$Y) + 8)) +
      labs(x = "X Coordinate", y = "Y Coordinate") + theme_minimal(base_size = 13)
  })
  
  # ==========================================
  # FACILITY LOCATION SERVERS
  # ==========================================
  
  # 1A. Weighted Factor Rating
  wfr_rv <- reactiveValues(
    df = data.frame(
      Factor = c("Labor Availability", "Proximity to Market", "Tax Incentives", "Transportation"),
      Weight = c(0.35, 0.25, 0.20, 0.20),
      Site_A = c(80, 70, 90, 65),
      Site_B = c(70, 85, 75, 80),
      Site_C = c(90, 60, 80, 75),
      stringsAsFactors = FALSE
    )
  )
  
  observeEvent(input$wfr_add_fac, {
    k <- nrow(wfr_rv$df) + 1
    wfr_rv$df <- rbind(wfr_rv$df, data.frame(Factor = paste("Factor", k), Weight = 0.1, Site_A = 70, Site_B = 70, Site_C = 70, stringsAsFactors = FALSE))
  })
  observeEvent(input$wfr_rem_fac, {
    if (nrow(wfr_rv$df) > 2) wfr_rv$df <- wfr_rv$df[-nrow(wfr_rv$df), ]
  })
  
  output$wfr_input_tbl <- renderDT({ datatable(wfr_rv$df, editable = "cell", options = list(dom = 't', ordering = FALSE), rownames = FALSE) })
  observeEvent(input$wfr_input_tbl_cell_edit, {
    info <- input$wfr_input_tbl_cell_edit; col_i <- info$col + 1
    if (col_i == 1) wfr_rv$df[info$row, 1] <- as.character(info$value)
    else {
      val <- as.numeric(info$value)
      if (!is.na(val) && val >= 0) wfr_rv$df[info$row, col_i] <- val
    }
  })
  
  output$wfr_rank_tbl <- renderDT({
    df <- wfr_rv$df
    w <- df$Weight
    sites <- colnames(df)[3:ncol(df)]
    scores <- sapply(sites, function(s) sum(w * df[[s]]))
    res <- data.frame(Site = sites, Weighted_Score = round(scores, 2), stringsAsFactors = FALSE)
    res <- res[order(-res$Weighted_Score), ]
    res$Rank <- seq_len(nrow(res))
    datatable(res, options = list(dom = 't', ordering = FALSE), rownames = FALSE)
  })
  
  # 1B. Break-Even Analysis
  be_rv <- reactiveValues(
    df = data.frame(
      Site         = c("Site A", "Site B", "Site C"),
      FixedCost    = c(150000, 250000, 400000),
      VariableCost = c(75, 50, 25),
      stringsAsFactors = FALSE
    )
  )
  
  output$be_input_tbl <- renderDT({
    datatable(be_rv$df, editable = list(target = "cell", disable = list(columns = 0)), options = list(dom = 't', ordering = FALSE), rownames = FALSE)
  })
  observeEvent(input$be_input_tbl_cell_edit, {
    info <- input$be_input_tbl_cell_edit; col_i <- info$col + 1; val <- as.numeric(info$value)
    if (col_i %in% 2:3 && !is.na(val) && val >= 0) be_rv$df[info$row, col_i] <- val
  })
  
  output$be_best_txt <- renderText({
    df <- be_rv$df; v <- input$be_vol
    tc <- df$FixedCost + df$VariableCost * v
    best_i <- which.min(tc)
    paste0("Cheapest Site at Volume ", v, ": ", df$Site[best_i], " (Total Cost = $", format(round(tc[best_i], 2), big.mark = ","), ")")
  })
  
  output$be_cross_tbl <- renderDT({
    df <- be_rv$df; n <- nrow(df)
    rows <- list()
    for (i in 1:(n - 1)) {
      for (j in (i + 1):n) {
        dv <- df$VariableCost[i] - df$VariableCost[j]
        if (abs(dv) > 1e-9) {
          vol <- (df$FixedCost[j] - df$FixedCost[i]) / dv
          if (vol >= 0) {
            rows[[length(rows) + 1]] <- data.frame(
              Pair = paste(df$Site[i], "vs", df$Site[j]),
              Crossover_Volume = round(vol, 2),
              Cost_at_Crossover = round(df$FixedCost[i] + df$VariableCost[i] * vol, 2)
            )
          }
        }
      }
    }
    res <- if (length(rows) > 0) do.call(rbind, rows) else data.frame(Message = "No positive crossover volumes.")
    datatable(res, options = list(dom = 't', ordering = FALSE), rownames = FALSE)
  })
  
  output$be_plot <- renderPlot({
    df <- be_rv$df
    vols <- seq(0, input$be_max_vol, length.out = 100)
    plot_df <- do.call(rbind, lapply(1:nrow(df), function(i) {
      data.frame(Volume = vols, TotalCost = df$FixedCost[i] + df$VariableCost[i] * vols, Site = df$Site[i])
    }))
    ggplot(plot_df, aes(x = Volume, y = TotalCost, color = Site)) +
      geom_line(linewidth = 1.2) +
      geom_vline(xintercept = input$be_vol, linetype = "dashed", color = "black") +
      labs(x = "Production Volume (Units)", y = "Total Cost ($)") +
      theme_minimal(base_size = 13)
  })
  
  # 2. Load-Distance & Centre of Gravity
  ld_rv <- reactiveValues(
    pts = data.frame(
      Point = c("P1", "P2", "P3", "P4", "P5"),
      X     = c(2, 5, 8, 3, 9),
      Y     = c(4, 8, 2, 1, 7),
      Load  = c(100, 200, 150, 80, 120),
      stringsAsFactors = FALSE
    ),
    cands = data.frame(
      Candidate = c("Cand 1", "Cand 2", "Cand 3"),
      X = c(4, 6, 7),
      Y = c(5, 4, 6),
      stringsAsFactors = FALSE
    )
  )
  
  observeEvent(input$ld_add_pt, {
    k <- nrow(ld_rv$pts) + 1
    ld_rv$pts <- rbind(ld_rv$pts, data.frame(Point = paste0("P", k), X = 5, Y = 5, Load = 100, stringsAsFactors = FALSE))
  })
  observeEvent(input$ld_rem_pt, {
    if (nrow(ld_rv$pts) > 2) ld_rv$pts <- ld_rv$pts[-nrow(ld_rv$pts), ]
  })
  
  output$ld_pts_tbl <- renderDT({ datatable(ld_rv$pts, editable = "cell", options = list(dom = 't', ordering = FALSE), rownames = FALSE) })
  observeEvent(input$ld_pts_tbl_cell_edit, {
    info <- input$ld_pts_tbl_cell_edit; col_i <- info$col + 1
    if (col_i == 1) ld_rv$pts[info$row, 1] <- as.character(info$value)
    else { val <- as.numeric(info$value); if (!is.na(val)) ld_rv$pts[info$row, col_i] <- val }
  })
  
  output$ld_cand_tbl <- renderDT({ datatable(ld_rv$cands, editable = "cell", options = list(dom = 't', ordering = FALSE), rownames = FALSE) })
  observeEvent(input$ld_cand_tbl_cell_edit, {
    info <- input$ld_cand_tbl_cell_edit; col_i <- info$col + 1
    if (col_i == 1) ld_rv$cands[info$row, 1] <- as.character(info$value)
    else { val <- as.numeric(info$value); if (!is.na(val)) ld_rv$cands[info$row, col_i] <- val }
  })
  
  cog_vals <- reactive({
    p <- ld_rv$pts
    list(x = sum(p$X * p$Load) / sum(p$Load), y = sum(p$Y * p$Load) / sum(p$Load))
  })
  
  output$ld_cog_txt <- renderText({
    cg <- cog_vals()
    paste0("Centre of Gravity: (X = ", round(cg$x, 3), ", Y = ", round(cg$y, 3), ")")
  })
  
  output$ld_res_tbl <- renderDT({
    p <- ld_rv$pts; cands <- ld_rv$cands; cg <- cog_vals()
    all_c <- rbind(cands, data.frame(Candidate = "Centre of Gravity", X = round(cg$x, 3), Y = round(cg$y, 3)))
    scores <- sapply(1:nrow(all_c), function(i) {
      d <- if (input$ld_metric == "rectilinear") {
        abs(all_c$X[i] - p$X) + abs(all_c$Y[i] - p$Y)
      } else {
        sqrt((all_c$X[i] - p$X)^2 + (all_c$Y[i] - p$Y)^2)
      }
      sum(p$Load * d)
    })
    all_c$Load_Distance_Score <- round(scores, 2)
    datatable(all_c, options = list(dom = 't', ordering = FALSE), rownames = FALSE)
  })
  
  output$ld_plot <- renderPlot({
    p <- ld_rv$pts; cands <- ld_rv$cands; cg <- cog_vals()
    ggplot() +
      geom_point(data = p, aes(x = X, y = Y, size = Load), color = "#2980b9", alpha = 0.8) +
      geom_text(data = p, aes(x = X, y = Y, label = Point), vjust = -1.2) +
      geom_point(data = cands, aes(x = X, y = Y), color = "#27ae60", shape = 17, size = 4) +
      geom_text(data = cands, aes(x = X, y = Y, label = Candidate), color = "#27ae60", vjust = 1.8) +
      geom_point(aes(x = cg$x, y = cg$y), color = "#e74c3c", shape = 8, size = 5, stroke = 1.5) +
      annotate("text", x = cg$x, y = cg$y, label = "CoG", color = "#e74c3c", vjust = -1.2, fontface = "bold") +
      labs(x = "X Coordinate", y = "Y Coordinate") + theme_minimal(base_size = 13)
  })
  
  # 3. Single New Facility (Rectilinear Median & Weiszfeld Euclidean)
  snf_rect <- reactive({
    p <- ld_rv$pts
    mx <- weighted_median_info(p$Point, p$X, p$Load)
    my <- weighted_median_info(p$Point, p$Y, p$Load)
    obj <- sum(p$Load * (abs(mx$optimal - p$X) + abs(my$optimal - p$Y)))
    list(mx = mx, my = my, obj = obj)
  })
  
  output$snf_rect_txt <- renderText({
    r <- snf_rect()
    paste0("Optimal Rectilinear Location: (X* = ", r$mx$optimal, ", Y* = ", r$my$optimal,
           ") | Half Total Weight = ", r$mx$half_weight, " | Min Load-Distance = ", round(r$obj, 2))
  })
  output$snf_med_x <- renderDT({ datatable(snf_rect()$mx$table, options = list(dom = 't', ordering = FALSE), rownames = FALSE) })
  output$snf_med_y <- renderDT({ datatable(snf_rect()$my$table, options = list(dom = 't', ordering = FALSE), rownames = FALSE) })
  
  snf_weisz <- reactive({
    p <- ld_rv$pts
    run_weiszfeld(p$X, p$Y, p$Load, max_iter = input$snf_max_iter, tol = input$snf_tol)
  })
  
  output$snf_euc_txt <- renderText({
    w <- snf_weisz()
    paste0("Optimal Euclidean Location (Weiszfeld): (X* = ", round(w$opt_x, 4), ", Y* = ", round(w$opt_y, 4),
           ") | Min Load-Distance = ", round(w$opt_obj, 2))
  })
  output$snf_weisz_tbl <- renderDT({ datatable(snf_weisz()$table, options = list(pageLength = 10), rownames = FALSE) })
  
  output$snf_plot <- renderPlot({
    p <- ld_rv$pts; r <- snf_rect(); w <- snf_weisz(); cg <- cog_vals()
    ggplot() +
      geom_point(data = p, aes(x = X, y = Y, size = Load), color = "#2980b9", alpha = 0.7) +
      geom_text(data = p, aes(x = X, y = Y, label = Point), vjust = -1.2) +
      geom_point(aes(x = cg$x, y = cg$y, color = "Centre of Gravity"), shape = 8, size = 4, stroke = 1.3) +
      geom_point(aes(x = r$mx$optimal, y = r$my$optimal, color = "Rectilinear Optimal"), shape = 15, size = 4.5) +
      geom_point(aes(x = w$opt_x, y = w$opt_y, color = "Euclidean (Weiszfeld)"), shape = 17, size = 4.5) +
      labs(x = "X Coordinate", y = "Y Coordinate", color = "Solutions") + theme_minimal(base_size = 13)
  })
}

shinyApp(ui, server)
library(shiny)
library(bslib)
library(readxl)
library(writexl)
library(DT)
library(ggplot2)
library(dplyr)
library(lpSolve)
library(forecast)

# --- ASSIGNMENT 1 & 2 ---
source("R/moving_average.R")
source("R/weighted_moving_average.R")
source("R/exponential_smoothing.R")
source("R/seasonal_stationary.R")
source("R/holt_method.R")
source("R/seasonal_decomposition.R")
source("R/winters_method.R")
source("R/arima_method.R")

# --- ASSIGNMENT 3, 4 & 5 ---
source("R/aggregate_planning.R")
source("R/facility_app.R")
source("R/inventory_planning.R")

ui <- page_navbar(
  title = "Production Planning",
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  
  
  # 2. Forecasting
  nav_menu(
    title = "Forecasting",
    "Stationary",
    nav_panel("Moving Average", moving_average_ui("moving_average")),
    nav_panel("Weighted Moving Average", weighted_moving_average_ui("w_moving_average")),
    nav_panel("Exponential Smoothing", exponential_smoothing_ui("exp_smoothing")),
    nav_panel("Quick & Dirty / Seasonal Factors", seasonal_stationary_ui("seasonal_stat")),
    "----",
    "Trend",
    nav_panel("Holt's Method", holt_method_ui("holt_method")),
    nav_panel("Seasonal Decomp (Moving Average)", seasonal_decomposition_ui("seasonal_decomp")),
    nav_panel("Winter's Method", winters_method_ui("winters_method")),
    "----",
    "Time Series / ARIMA",
    nav_panel("ACF, PACF & auto.arima", arima_method_ui("arima_method"))
  ),
  
  # 3. Aggregate Planning
  agg_menu,
  
  # 4. Facility Layout & Location
  fac_layout_menu,
  fac_location_menu,
  
  # 5. Inventory Planning
  inv_menu
)

server <- function(input, output, session) {
  moving_average_server("moving_average")
  weighted_moving_average_server("w_moving_average")
  exponential_smoothing_server("exp_smoothing")
  seasonal_stationary_server("seasonal_stat")
  holt_method_server("holt_method")
  seasonal_decomposition_server("seasonal_decomp")
  winters_method_server("winters_method")
  arima_method_server("arima_method")
  
  agg_server(input, output, session)
  fac_server(input, output, session)
  inv_server(input, output, session)
}

shinyApp(ui, server)
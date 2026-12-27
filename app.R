library(shiny)
library(readxl)

# Load the module files from the R folder

source("R/learning_curve.R", local = TRUE)
source("R/forecasting.R", local = TRUE)
source("R/forecasting_stationary.R", local = TRUE)
source("R/forecasting_trend.R", local = TRUE)
source("R/forecasting_seasonal.R", local = TRUE)
source("R/forecasting_boxjenkins.R", local = TRUE)
source("R/aggregate_planning.R", local = TRUE)
source("R/aggregate_heuristics.R", local = TRUE)
source("R/aggregate_lp.R", local = TRUE)
source("R/aggregate_transport.R", local = TRUE)
source("R/aggregate_disagg.R", local = TRUE)
source("R/facility_layout.R", local = TRUE)
source("R/facility_location.R", local = TRUE)
source("R/inventory_common.R", local = TRUE)
source("R/inventory_abc.R", local = TRUE)
source("R/inventory_eoq.R", local = TRUE)
source("R/inventory_epq.R", local = TRUE)
source("R/inventory_discount.R", local = TRUE)
source("R/inventory_newsvendor.R", local = TRUE)
source("R/inventory.R", local = TRUE)

ui <- navbarPage(
  title = "Production Planning & Forecasting System - Group 17",

  # 1. Learning curve
  tabPanel("Learning Curve", learning_ui("learning")),

  # 2. Forecasting menu (includes the Data page)
  forecasting_ui("forecasting"),

  # 3. Aggregate planning menu (includes its own Data & Costs page)
  aggregate_planning_ui("aggregate"),

  # 4. Facility layout and location methods (Assignment 4)
  fl_ui("facility_layout"),
  loc_ui("facility_location"),

  # 5. Inventory planning menu (Assignment 5)
  inventory_ui("inventory")
)

server <- function(input, output, session) {
  learning_server("learning")
  forecasting_server("forecasting")
  aggregate_planning_server("aggregate")
  fl_server("facility_layout")
  loc_server("facility_location")
  inventory_server("inventory")
}

shinyApp(ui, server)

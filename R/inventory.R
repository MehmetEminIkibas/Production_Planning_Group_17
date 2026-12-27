# Inventory Planning module (Assignment 5)
# Groups all inventory planning methods under one "Inventory Planning" menu.
# Shared helpers live in inventory_common.R; method pages live in
# inventory_abc.R, inventory_eoq.R, inventory_epq.R, inventory_discount.R and
# inventory_newsvendor.R. Every page has its own data input (manual or file).

library(shiny)
library(readxl)

inventory_ui <- function(id) {
  ns <- NS(id)
  navbarMenu(
    "Inventory Planning",
    tabPanel("ABC Analysis", inv_abc_ui(ns("abc"))),
    "----",
    "Deterministic demand",
    tabPanel("EOQ and Reorder Point", inv_eoq_ui(ns("eoq"))),
    tabPanel("Production Lot Size (EPQ)", inv_epq_ui(ns("epq"))),
    tabPanel("All-Units Quantity Discount", inv_discount_ui(ns("discount"))),
    "----",
    "Random demand",
    tabPanel("Single Period (Newsvendor)", inv_newsvendor_ui(ns("newsvendor")))
  )
}

inventory_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    inv_abc_server("abc")
    inv_eoq_server("eoq")
    inv_epq_server("epq")
    inv_discount_server("discount")
    inv_newsvendor_server("newsvendor")
  })
}

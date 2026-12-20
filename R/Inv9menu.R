# =====================================================================
# INVENTORY PLANNING - MENU AND SERVER
#   UI:     navbarPage(..., inventory_planning_menu())
#   server: inventory_server()
# Packages: shiny, readxl (Excel uploads). writexl is optional: when it is
# installed, Excel download buttons appear next to the csv ones.
# =====================================================================

inventory_planning_menu <- function() {
  navbarMenu("Inventory Planning",
             tabPanel("Item data", inv_data_ui("inv_data")),
             tabPanel("ABC analysis", inv_abc_ui("inv_abc")),
             "----", "Deterministic demand",
             tabPanel("EOQ and reorder point", inv_eoq_ui("inv_eoq")),
             tabPanel("Production lot size (EPQ)", inv_epq_ui("inv_epq")),
             tabPanel("All-units quantity discount", inv_discount_ui("inv_discount")),
             "----", "Random demand",
             tabPanel("Single period (newsvendor)", inv_newsvendor_ui("inv_nv")))
}

inventory_server <- function() {
  data <- inv_data_server("inv_data")
  inv_abc_server("inv_abc", data)
  inv_eoq_server("inv_eoq", data)
  inv_epq_server("inv_epq", data)
  inv_discount_server("inv_discount")
  inv_newsvendor_server("inv_nv")
}

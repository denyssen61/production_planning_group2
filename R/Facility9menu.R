# =====================================================================
# FACILITY LAYOUT AND LOCATION - MENUS AND SERVER
#   UI:     navbarPage(..., facility_layout_menu(), facility_location_menu())
#   server: facility_server()
# Only base R and shiny are used: no new packages.
# =====================================================================

facility_layout_menu <- function() {
  navbarMenu("Facility Layout",
             tabPanel("From-to chart", lay_fromto_ui("lay_fromto")),
             tabPanel("Assignment model", lay_assign_ui("lay_assign")),
             tabPanel("Pairwise exchange (CRAFT)", lay_exchange_ui("lay_exchange")))
}

facility_location_menu <- function() {
  navbarMenu("Facility Location",
             tabPanel("Factor rating and break-even", loc_factor_ui("loc_factor")),
             tabPanel("Load-distance and centre of gravity", loc_gravity_ui("loc_gravity")),
             tabPanel("Single new facility", loc_single_ui("loc_single")))
}

facility_server <- function() {
  lay_fromto_server("lay_fromto")
  lay_assign_server("lay_assign")
  lay_exchange_server("lay_exchange")
  loc_factor_server("loc_factor")
  loc_gravity_server("loc_gravity")
  loc_single_server("loc_single")
}
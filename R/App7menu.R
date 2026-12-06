# =====================================================================
# AGGREGATE PLANNING - MENU AND SERVER
# Puts the five tabs under one 'Aggregate Planning' menu.
# 
# How to add it to the app:
#   for (f in list.files(pattern = '^ap_.*[.]R$')) source(f)
#   UI:     navbarPage(..., aggregate_planning_menu())
#   server: aggregate_planning_server()
# Packages: shiny, lpSolve (LP), readxl (Excel uploads)
# =====================================================================

# ---- 7f) Menu and server --------------------------------------------
aggregate_planning_menu <- function() {
  plan_names <- c("Chase plan", "Level plan", "Mixed plan", "LP plan", "Transportation plan")
  navbarMenu("Aggregate Planning",
             tabPanel("Data and costs", ap_setup_ui("ap_setup")),
             tabPanel("Heuristic plans", ap_heuristic_ui("ap_heur")),
             tabPanel("Linear programming", ap_lp_ui("ap_lp")),
             tabPanel("Transportation method", ap_transport_ui("ap_tr")),
             tabPanel("Disaggregation", ap_disagg_ui("ap_dis", plan_names)))
}

aggregate_planning_server <- function() {
  setup <- ap_setup_server("ap_setup")
  heur  <- ap_heuristic_server("ap_heur", setup$prob)
  lp    <- ap_lp_server("ap_lp", setup$prob)
  tr    <- ap_transport_server("ap_tr", setup$prob, setup$example)
  ap_disagg_server("ap_dis", setup$prob,
                   list("Chase plan" = heur$chase, "Level plan" = heur$level,
                        "Mixed plan" = heur$mixed, "LP plan" = lp,
                        "Transportation plan" = tr))
}
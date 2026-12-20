# =====================================================================
# HOME PAGE - the first page of the app
# A short introduction and what each menu contains.
# =====================================================================

home_card <- function(title, ...) {
  column(4, div(style = "border:1px solid #ddd;border-radius:6px;padding:12px 16px;margin-bottom:16px;min-height:190px;",
                h4(title), tags$ul(style = "padding-left:18px;", ...)))
}

home_ui <- function() {
  fluidPage(
    div(style = "max-width:1100px;margin:auto;",
        h2("Production Planning and Control"),
        p(style = "font-size:16px;",
          "A planning tool for the methods of the course (Nahmias, Production and Operations Analysis).",
          "Choose a topic from the menu above. Every tab starts with a book example;",
          "you can change the numbers or upload your own data (Excel or csv)."),
        hr(),
        fluidRow(
          home_card("Learning Curve",
                    tags$li("Time per unit for a learning rate")),
          home_card("Forecasting",
                    tags$li("Data: upload a series or use the example data"),
                    tags$li("Stationary series: moving average, weighted moving average, exponential smoothing"),
                    tags$li("Trend: Holt's method, trend regression"),
                    tags$li("Seasonal: decomposition, Winters' method"),
                    tags$li("Box-Jenkins: AR, MA, ARMA, ARIMA")),
          home_card("Aggregate Planning",
                    tags$li("Chase, level and mixed plans"),
                    tags$li("Linear programming"),
                    tags$li("Transportation method"),
                    tags$li("Disaggregation"))
        ),
        fluidRow(
          home_card("Facility Layout",
                    tags$li("From-to chart"),
                    tags$li("Assignment model (Hungarian method)"),
                    tags$li("Pairwise exchange (CRAFT)")),
          home_card("Facility Location",
                    tags$li("Factor rating and break-even"),
                    tags$li("Load-distance and centre of gravity"),
                    tags$li("Single new facility (median rule, Weiszfeld)")),
          home_card("Inventory Planning",
                    tags$li("ABC analysis"),
                    tags$li("EOQ and reorder point"),
                    tags$li("Production lot size (EPQ)"),
                    tags$li("All-units quantity discount"),
                    tags$li("Single period (newsvendor)"))
        )
    )
  )
}

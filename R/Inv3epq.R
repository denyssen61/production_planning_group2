# =====================================================================
# INVENTORY PLANNING - PRODUCTION LOT SIZE, EPQ (Nahmias, Section 4.6)
#   h' = h (1 - lambda / P)             Q* = sqrt(2 K lambda / h')
#   uptime T1 = Q / P                   downtime T2 = Q / lambda - Q / P
#   cycle T = Q / lambda                maximum inventory H = Q (1 - lambda / P)
#   G(Q) = K lambda / Q + h' Q / 2
# Needs P > lambda. All values are per YEAR inside the calculations.
# =====================================================================

inv_epq_policy <- function(lam, P, K, h, Q = NULL) {
  hp <- h * (1 - lam / P)
  if (is.null(Q)) Q <- sqrt(2 * K * lam / hp)
  list(Q = Q, hp = hp, T = Q / lam, T1 = Q / P, T2 = Q / lam - Q / P, H = Q * (1 - lam / P),
       N = lam / Q, setup_cost = K * lam / Q, hold_cost = hp * Q / 2, G = K * lam / Q + hp * Q / 2)
}

inv_epq <- function(lam, P, K, h) {
  opt <- inv_epq_policy(lam, P, K, h)
  list(opt = opt, rnd = inv_epq_policy(lam, P, K, h, Q = inv_up(opt$Q)))
}

inv_epq_plot <- function(p, spy, unit) {
  T <- p$T * spy; T1 <- p$T1 * spy; ncyc <- 3
  t <- c(rbind(0:(ncyc - 1) * T, 0:(ncyc - 1) * T + T1), ncyc * T)
  y <- c(rep(c(0, p$H), ncyc), 0)
  par(mar = c(5, 5, 3, 1))
  plot(t, y, type = "l", lwd = 2, col = "#1f77b4", ylim = c(0, p$H * 1.35),
       xlab = paste0("Time (", unit, "s)"), ylab = "Inventory level (units)",
       main = paste0("Inventory level: lot Q = ", inv_num(p$Q), ", maximum H = ", inv_num(p$H)))
  for (k in 0:(ncyc - 1))
    rect(k * T, 0, k * T + T1, p$H * 1.1, col = adjustcolor("#2ca02c", 0.12), border = NA)
  abline(h = p$H, lty = 2, col = "#d62728")
  legend("top", bty = "n", cex = 0.9, horiz = TRUE,
         legend = c("Inventory", "Maximum inventory H", "Uptime (production)"),
         col = c("#1f77b4", "#d62728", adjustcolor("#2ca02c", 0.35)),
         lty = c(1, 2, NA), pch = c(NA, NA, 15), pt.cex = 2)
}

inv_epq_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      inv_pick_ui(ns),
      inv_units_ui(ns, demand_unit = "year", show_unit = "day", lead = FALSE),
      h4("Item"),
      numericInput(ns("lambda"), "Demand rate lambda (units per time unit)", 2500, min = 0),
      numericInput(ns("P"), "Production rate P (units per the same time unit)", 10000, min = 0),
      numericInput(ns("c"), "Unit cost c ($)", 2, min = 0),
      numericInput(ns("K"), "Setup cost K ($ per production run)", 50, min = 0),
      inv_holding_ui(ns, mode = "Ic", I = 0.25)
    ),
    mainPanel(
      uiOutput(ns("check")),
      uiOutput(ns("summary")),
      plotOutput(ns("plot"), height = "360px"),
      h4("Results"),
      verbatimTextOutput(ns("calc")),
      tableOutput(ns("results")),
      inv_download_ui(ns, "dl", "Download the results")
    )
  )
}

inv_epq_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {
    inv_pick_server(session, input, data, function(it, lead_unit) {
      updateSelectInput(session, "d_unit", selected = "year")
      updateNumericInput(session, "lambda", value = it$demand)
      updateNumericInput(session, "c", value = it$unit_cost)
      if (!is.na(it$setup_cost)) updateNumericInput(session, "K", value = it$setup_cost)
      if (!is.na(it$production_rate)) updateNumericInput(session, "P", value = it$production_rate)
      else showNotification("This item has no production rate in the list: enter P by hand.",
                            type = "warning")
    })

    inp <- reactive({
      lam <- inv_val(input$lambda); P <- inv_val(input$P); c <- inv_val(input$c); K <- inv_val(input$K)
      inv_check(list("Demand rate" = lam, "Production rate P" = P, "Unit cost c" = c, "Setup cost K" = K),
                positive = c("Demand rate", "Production rate P", "Setup cost K"))
      validate(need(P > lam, paste0("The production rate P (", inv_num(P), ") must be larger than the ",
                                    "demand rate (", inv_num(lam), "). With P <= lambda the plant ",
                                    "never builds up stock: it has to produce all the time.")))
      py <- inv_py(input, "d_unit")
      list(lam = lam * py, P = P * py, c = c, K = K, h = inv_holding(input, c),
           spy = inv_py(input, "s_unit"))
    })
    res <- reactive({ x <- inp(); c(inv_epq(x$lam, x$P, x$K, x$h), list(x = x)) })
    ok <- inv_guard(res, output)


    output$summary <- renderUI({
      r <- ok()$rnd; s <- ok()$x$spy; u <- paste0(input$s_unit, "s")
      inv_summary_box(paste0(
        "Produce lots of ", inv_num(r$Q), " units: start a run every ", inv_num(r$T * s, 1), " ", u,
        ", produce for ", inv_num(r$T1 * s, 1), " ", u, " and stop for ", inv_num(r$T2 * s, 1), " ", u,
        "; inventory peaks at ", inv_num(r$H, 0), " units. Annual setup + holding cost: ",
        inv_money(r$G), "."))
    })
    output$plot <- renderPlot(inv_epq_plot(ok()$rnd, ok()$x$spy, input$s_unit))

    output$calc <- renderText({
      x <- ok()$x; o <- ok()$opt
      paste0("Per year: lambda = ", inv_num(x$lam), ", P = ", inv_num(x$P), ", ",
             inv_holding_text(input, x$c, x$h), "\n",
             "h' = h (1 - lambda / P) = ", inv_num(x$h, 4), " x (1 - ", inv_num(x$lam / x$P, 4), ") = ",
             inv_num(o$hp, 4), "\n",
             "Q* = sqrt(2 K lambda / h') = sqrt(2 x ", inv_num(x$K), " x ", inv_num(x$lam), " / ",
             inv_num(o$hp, 4), ") = ", inv_num(o$Q))
    })

    results <- reactive({
      o <- ok()$opt; r <- ok()$rnd; s <- ok()$x$spy; u <- input$s_unit
      data.frame(
        Measure = c("Lot size Q", "Production runs per year", paste0("Cycle time T (", u, "s)"),
                    paste0("Uptime T1 = Q / P (", u, "s)"), paste0("Downtime T2 (", u, "s)"),
                    "Maximum inventory H", "Annual setup cost", "Annual holding cost h' Q / 2",
                    "Annual setup + holding cost G(Q)"),
        "Optimal" = c(round(o$Q, 2), round(o$N, 2), round(o$T * s, 2), round(o$T1 * s, 2),
                      round(o$T2 * s, 2), round(o$H, 2), round(o$setup_cost, 2),
                      round(o$hold_cost, 2), round(o$G, 2)),
        "Rounded policy" = c(r$Q, round(r$N, 2), round(r$T * s, 2), round(r$T1 * s, 2),
                             round(r$T2 * s, 2), round(r$H, 2), round(r$setup_cost, 2),
                             round(r$hold_cost, 2), round(r$G, 2)),
        check.names = FALSE)
    })
    output$results <- renderTable(inv_show(results()), align = "lrr")
    inv_download_server(output, "dl", "epq_results", results)
  })
}

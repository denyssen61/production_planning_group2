# =====================================================================
# INVENTORY PLANNING - EOQ AND REORDER POINT (Nahmias, Section 4.5)
#   Q* = sqrt(2 K lambda / h)        T = Q / lambda       orders per year = lambda / Q
#   G(Q) = K lambda / Q + h Q / 2    (annual ordering + holding cost)
#   Reorder point R = lambda tau. If tau > T: n = floor(tau / T) orders are
#   already on the way, tau' = tau - n T and R = lambda tau'.
# All values are per YEAR inside the calculations.
# =====================================================================

# Reorder point for a cycle time T (years) and lead time tau (years)
inv_rop <- function(lam, tau, T) {
  n <- floor(tau / T + 1e-9)            # orders already on the way
  list(n = n, R = lam * (tau - n * T))
}

# One policy: Q given (NULL = the optimal Q*)
inv_eoq_policy <- function(lam, K, h, c, tau, Q = NULL) {
  if (is.null(Q)) Q <- sqrt(2 * K * lam / h)
  T <- Q / lam
  r <- inv_rop(lam, tau, T)
  list(Q = Q, N = lam / Q, T = T, R = r$R, n_way = r$n,
       order_cost = K * lam / Q, hold_cost = h * Q / 2,
       G = K * lam / Q + h * Q / 2, purchase = lam * c)
}

# Optimal (fractional) and rounded policy (Q and R rounded up to whole units)
inv_eoq <- function(lam, K, h, c, tau) {
  opt <- inv_eoq_policy(lam, K, h, c, tau)
  rnd <- inv_eoq_policy(lam, K, h, c, tau, Q = inv_up(opt$Q))
  rnd$R <- inv_up(rnd$R)
  list(opt = opt, rnd = rnd)
}

# Inventory level over time (saw-tooth). Times are shown in the chosen unit.
inv_eoq_plot <- function(p, tau, spy, unit) {
  Q <- p$Q; T <- p$T * spy; tau <- tau * spy
  ncyc <- max(3, p$n_way + 2)
  t <- c(0, rep(1:ncyc * T, each = 2))                 # 0, T, T, 2T, 2T, ...
  y <- c(Q, rep(c(0, Q), ncyc))                        # Q, 0, Q, 0, Q, ...
  par(mar = c(5, 5, 3, 1))
  plot(t, y, type = "l", lwd = 2, col = "#1f77b4", ylim = c(0, Q * 1.3), xlim = c(0, ncyc * T),
       xlab = paste0("Time (", unit, "s)"), ylab = "Inventory level (units)",
       main = paste0("Inventory level: Q = ", inv_num(Q), ", R = ", inv_num(p$R)))
  abline(h = p$R, lty = 2, col = "#d62728")
  text(0, p$R, paste0("R = ", inv_num(p$R)), pos = 3, col = "#d62728", adj = 0, cex = 0.9)
  # an order is placed when the stock reaches R (in every cycle); it arrives tau later
  t_order <- (0:(ncyc - 1)) * T + (Q - p$R) / Q * T
  points(t_order, rep(p$R, ncyc), pch = 25, bg = "#d62728", col = "#d62728")
  arr <- t_order + tau
  arr <- arr[arr <= ncyc * T + 1e-9]
  if (length(arr)) arrows(arr, 0, arr, Q * 0.98, length = 0.08, col = "#2ca02c", lwd = 1.5)
  legend("top", bty = "n", cex = 0.9, horiz = TRUE,
         legend = c("Inventory", "Reorder point R", "Order placed", "Order arrives"),
         col = c("#1f77b4", "#d62728", "#d62728", "#2ca02c"),
         lty = c(1, 2, NA, 1), pch = c(NA, NA, 25, NA), pt.bg = "#d62728")
}

inv_eoq_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      inv_pick_ui(ns),
      inv_units_ui(ns, demand_unit = "week", lead_unit = "month", show_unit = "week"),
      h4("Item"),
      numericInput(ns("lambda"), "Demand rate (units per demand time unit)", 60, min = 0),
      numericInput(ns("c"), "Unit cost c ($)", 0.02, min = 0),
      numericInput(ns("K"), "Setup / order cost K ($ per order)", 12, min = 0),
      inv_holding_ui(ns, mode = "Ic", I = 0.25),
      numericInput(ns("tau"), "Lead time (in the lead time unit)", 4, min = 0),
      helpText("Default: the No. 2 pencils example (Nahmias): 60 per week, c = $0.02,",
               "K = $12, I = 25%, lead time 4 months.")
    ),
    mainPanel(
      uiOutput(ns("check")),
      uiOutput(ns("summary")),
      plotOutput(ns("plot"), height = "360px"),
      h4("Results"),
      verbatimTextOutput(ns("units_text")),
      tableOutput(ns("results")),
      h4("Policy table for all items in the item list"),
      helpText("Uses the costs above. K and lead time come from the item list when it has them,",
               "otherwise the values above are used. Demand in the list is annual."),
      tableOutput(ns("policy")),
      inv_download_ui(ns, "dl", "Download the policy table")
    )
  )
}

inv_eoq_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {
    inv_pick_server(session, input, data, function(it, lead_unit) {
      updateSelectInput(session, "d_unit", selected = "year")
      updateNumericInput(session, "lambda", value = it$demand)
      updateNumericInput(session, "c", value = it$unit_cost)
      if (!is.na(it$setup_cost)) updateNumericInput(session, "K", value = it$setup_cost)
      if (!is.na(it$lead_time)) {
        updateSelectInput(session, "l_unit", selected = lead_unit)
        updateNumericInput(session, "tau", value = it$lead_time)
      }
    })

    inp <- reactive({
      lam <- inv_val(input$lambda); c <- inv_val(input$c); K <- inv_val(input$K)
      tau <- inv_val(input$tau)
      inv_check(list("Demand rate" = lam, "Unit cost c" = c, "Setup cost K" = K, "Lead time" = tau),
                positive = c("Demand rate", "Setup cost K"))
      h <- inv_holding(input, c)
      list(lam = lam * inv_py(input, "d_unit"), c = c, K = K, h = h,
           tau = tau / inv_py(input, "l_unit"), spy = inv_py(input, "s_unit"))
    })
    res <- reactive({ x <- inp(); c(inv_eoq(x$lam, x$K, x$h, x$c, x$tau), list(x = x)) })
    ok <- inv_guard(res, output)


    output$summary <- renderUI({
      r <- ok()$rnd; x <- ok()$x; u <- input$s_unit
      way <- if (r$n_way > 0)
        paste0(" (", r$n_way, if (r$n_way == 1) " earlier order is" else " earlier orders are",
               " still on the way at that moment)") else ""
      inv_summary_box(paste0(
        "Order ", inv_num(r$Q), " units when the stock falls to ", inv_num(r$R), " units", way,
        "; this happens about every ", inv_num(r$T * x$spy, 1), " ", u, "s. ",
        "Annual ordering + holding cost: ", inv_money(r$G), "."))
    })

    output$plot <- renderPlot({
      x <- ok()$x; inv_eoq_plot(ok()$rnd, x$tau, x$spy, input$s_unit)
    })

    output$units_text <- renderText({
      x <- ok()$x
      paste0("Converted to years: lambda = ", inv_num(x$lam), " units per year, ",
             "lead time tau = ", inv_num(x$tau, 4), " years\n", inv_holding_text(input, x$c, x$h), "\n",
             "Q* = sqrt(2 K lambda / h) = sqrt(2 x ", inv_num(x$K), " x ", inv_num(x$lam), " / ",
             inv_num(x$h, 4), ") = ", inv_num(ok()$opt$Q))
    })

    output$results <- renderTable({
      o <- ok()$opt; r <- ok()$rnd; spy <- ok()$x$spy; u <- input$s_unit
      row <- function(f, g = f) c(f(o), g(r))
      data.frame(
        Measure = c("Order quantity Q", "Orders per year", paste0("Time between orders (", u, "s)"),
                    "Orders already on the way when an order is placed", "Reorder point R",
                    "Annual ordering cost K lambda / Q", "Annual holding cost h Q / 2",
                    "Annual ordering + holding cost G(Q)", "Annual purchase cost lambda c",
                    "Total annual cost"),
        "Optimal (EOQ)" = c(inv_num(o$Q), inv_num(o$N), inv_num(o$T * spy), o$n_way, inv_num(o$R),
                            inv_money(o$order_cost), inv_money(o$hold_cost), inv_money(o$G),
                            inv_money(o$purchase), inv_money(o$G + o$purchase)),
        "Rounded policy" = c(inv_num(r$Q), inv_num(r$N), inv_num(r$T * spy), r$n_way, inv_num(r$R),
                             inv_money(r$order_cost), inv_money(r$hold_cost), inv_money(r$G),
                             inv_money(r$purchase), inv_money(r$G + r$purchase)),
        check.names = FALSE)
    }, align = "lrr")

    policy <- reactive({
      it <- data$items(); x <- ok()$x
      lead_py <- inv_per_year(data$lead_unit(), input$days, input$weeks)
      rows <- lapply(seq_len(nrow(it)), function(i) {
        K <- if (is.na(it$setup_cost[i])) x$K else it$setup_cost[i]
        tau <- if (is.na(it$lead_time[i])) x$tau else it$lead_time[i] / lead_py
        h <- if (identical(input$h_mode, "h")) x$h else input$I * it$unit_cost[i]
        if (!(it$demand[i] > 0 && K > 0 && h > 0)) return(NULL)
        r <- inv_eoq(it$demand[i], K, h, it$unit_cost[i], tau)$rnd
        data.frame(Item = it$item[i], "Annual demand" = it$demand[i], "Unit cost" = it$unit_cost[i],
                   K = K, h = round(h, 4), "Order quantity Q" = r$Q,
                   "Orders per year" = round(r$N, 2),
                   "Time between orders" = round(r$T * x$spy, 2),
                   "Lead time" = round(tau * x$spy, 2),
                   "Reorder point R" = r$R, "Orders on the way" = r$n_way,
                   "Annual ordering + holding cost" = round(r$G, 2),
                   "Annual purchase cost" = round(r$purchase, 2),
                   check.names = FALSE)
      })
      out <- do.call(rbind, rows)
      validate(need(!is.null(out), "No item in the list has demand, K and holding cost above 0."))
      names(out)[names(out) == "Time between orders"] <- paste0("Time between orders (", input$s_unit, "s)")
      names(out)[names(out) == "Lead time"] <- paste0("Lead time (", input$s_unit, "s)")
      out
    })
    output$policy <- renderTable(inv_show(policy()), align = "r")
    inv_download_server(output, "dl", "eoq_policy_table", policy)
  })
}

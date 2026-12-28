# =====================================================================
# AGGREGATE PLANNING - TRANSPORTATION METHOD TAB
# North-west corner and cheapest cell first (checked with an LP).
# =====================================================================

# ---------------------------------------------------------------------
# 5) TRANSPORTATION METHOD
#    Sources: RT, OT and SC of each period. Cell cost:
#    c_ij = unit cost + c_I (j - i), j >= i (no back orders).
#    Unused capacity goes to a dummy column with cost 0.
# ---------------------------------------------------------------------
# Demand for the tableau: I0 is used up first, I_T is added to the last period
ap_transport_demand <- function(p) {
  d <- p$D; left <- p$I0
  for (t in seq_along(d)) {
    use <- min(left, d[t]); d[t] <- d[t] - use; left <- left - use
  }
  d[length(d)] <- d[length(d)] + p$IT
  d
}

ap_nw <- function(supply, demand) {
  X <- matrix(0, length(supply), length(demand))
  s <- supply; d <- demand; i <- 1; j <- 1
  while (i <= length(s) && j <= length(d)) {
    q <- min(s[i], d[j]); X[i, j] <- q
    s[i] <- s[i] - q; d[j] <- d[j] - q
    if (s[i] <= 1e-9) i <- i + 1 else j <- j + 1
  }
  X
}

# Period by period, fill the demand from the cheapest source still available
ap_cheapest <- function(C, supply, demand, nT) {
  X <- matrix(0, nrow(C), ncol(C)); s <- supply
  for (j in seq_len(nT)) {
    need <- demand[j]
    while (need > 1e-9) {
      ok <- which(!is.na(C[, j]) & s > 1e-9)
      r <- ok[which.min(C[ok, j])]
      q <- min(s[r], need)
      X[r, j] <- X[r, j] + q; s[r] <- s[r] - q; need <- need - q
    }
  }
  X[, nT + 1] <- s
  X
}

# Independent check: the same tableau solved as an LP
ap_transport_lp <- function(C, supply, dem) {
  nr <- nrow(C); nc <- length(dem)
  M <- C[, seq_len(nc), drop = FALSE]
  idx <- which(!is.na(M))
  A <- rbind(outer(seq_len(nr), row(M)[idx], "==") * 1,
             outer(seq_len(nc), col(M)[idx], "==") * 1)
  r <- lpSolve::lp("min", M[idx], A, c(rep("<=", nr), rep(">=", nc)), c(supply, dem))
  if (r$status != 0) NA_real_ else r$objval
}

ap_transport <- function(p, rt, ot, sc, cRT) {
  nT <- length(p$D); dem <- ap_transport_demand(p)
  src <- data.frame(period = rep(seq_len(nT), each = 3),
                    type = rep(c("RT", "OT", "SC"), nT),
                    cap = as.vector(rbind(rt, ot, sc)),
                    unit = rep(c(cRT, p$cost$O, p$cost$S), nT))
  C <- matrix(NA_real_, 3 * nT, nT + 1)
  for (r in seq_len(3 * nT)) {
    i <- src$period[r]
    C[r, i:nT] <- src$unit[r] + p$cost$I * (0:(nT - i))
    C[r, nT + 1] <- 0
  }
  short <- which(cumsum(rt + ot + sc) < cumsum(dem) - 1e-9)
  if (length(short) > 0) {
    # smallest whole workforce that would be enough with the same OT / SC capacities
    W_need <- ceiling(max((cumsum(dem) - cumsum(ot + sc)) / (p$K * cumsum(p$n))) - 1e-9)
    validate(need(FALSE,
                  paste0("Not enough capacity: by ", p$names[short[1]],
                         " cumulative capacity is below cumulative net demand ",
                         "(the transportation method does not allow back orders). ",
                         "Increase the capacity: with these overtime and subcontracting limits ",
                         "a workforce of at least W = ", W_need, " is needed.")))
  }
  supply <- src$cap
  demand <- c(dem, sum(supply) - sum(dem))
  X_nw <- ap_nw(supply, demand)
  X_ch <- ap_cheapest(C, supply, demand, nT)
  list(src = src, C = C, supply = supply, demand = demand,
       nw = X_nw, cheap = X_ch,
       cost_nw = sum(X_nw * C, na.rm = TRUE), cost_cheap = sum(X_ch * C, na.rm = TRUE),
       lp = if (requireNamespace("lpSolve", quietly = TRUE)) ap_transport_lp(C, supply, dem) else NA_real_)
}

ap_transport_plan <- function(p, tr, X, W = NULL) {
  nT <- length(p$D)
  made <- rowSums(X[, seq_len(nT), drop = FALSE])
  RT <- made[tr$src$type == "RT"]; OT <- made[tr$src$type == "OT"]; SC <- made[tr$src$type == "SC"]
  if (is.null(W)) {
    ap_plan(p, NULL, P = RT + OT, O = OT, S = SC)
  } else {
    idle <- pmax(tr$src$cap[tr$src$type == "RT"] - RT, 0)
    ap_plan(p, rep(W, nT), P = RT + OT, O = OT, U = idle, S = SC)
  }
}

# Tableau as a table: allocations (or cell costs) with "-" for forbidden cells
ap_tableau_df <- function(p, tr, M, last_row, show_zero = FALSE) {
  nT <- length(p$D)
  cell <- matrix("", nrow(M), ncol(M))
  cell[is.na(tr$C)] <- "-"
  pos <- !is.na(tr$C) & !is.na(M) & (show_zero | abs(M) > 1e-9)
  cell[pos] <- ap_num(M[pos])
  df <- data.frame(paste(p$names[tr$src$period], tr$src$type), ap_num(tr$supply), cell,
                   stringsAsFactors = FALSE)
  names(df) <- c("Source", "Capacity", p$names, "Unused")
  extra <- as.data.frame(as.list(c(last_row, "", ap_num(tr$demand))), stringsAsFactors = FALSE)
  names(extra) <- names(df)
  rbind(df, extra)
}



# ---- 7d) Transportation method --------------------------------------
ap_transport_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      radioButtons(ns("rt_mode"), "Regular time capacity",
                   c("From a workforce of W workers (K x n_t x W)" = "workers",
                     "Enter units per period" = "units")),
      conditionalPanel(
        condition = "input.rt_mode == 'workers'", ns = ns,
        numericInput(ns("W"), "Workforce W (whole workers)", ap_examples[[1]]$tr$W, min = 0, step = 1)
      ),
      conditionalPanel(
        condition = "input.rt_mode == 'units'", ns = ns,
        textInput(ns("rt_units"), "Regular time capacity (one number, or one per period: 1200, 1100, ...)", "")
      ),
      textInput(ns("ot"), "Overtime capacity per period (one number or a list)", "0"),
      textInput(ns("sc"), "Subcontracting capacity per period (one number or a list)", "0"),
      radioButtons(ns("method"), "Plan to show",
                   c("Optimal: cheapest cell first" = "cheap", "North-west corner" = "nw")),
      helpText("Cell cost = unit cost of the source + c_I x (number of periods held).",
               "Producing for an earlier period (back order) is not allowed (-).")
    ),
    mainPanel(
      uiOutput(ns("cost_warn")),
      uiOutput(ns("check")),
      verbatimTextOutput(ns("summary")),
      h4(textOutput(ns("alloc_title"))),
      tableOutput(ns("alloc")),
      h4("Cell costs"),
      tableOutput(ns("cost_matrix")),
      plotOutput(ns("cum_plot"), height = "340px"),
      h4("Cost of each item"),
      tableOutput(ns("costs")),
      h4("Plan"),
      tableOutput(ns("plan"))
    )
  )
}

ap_transport_server <- function(id, prob, example) {
  moduleServer(id, function(input, output, session) {
    
    observeEvent(example(), {               # a book example sets its capacities
      e <- example()
      if (!is.null(e)) {
        updateRadioButtons(session, "rt_mode", selected = "workers")
        updateNumericInput(session, "W", value = e$W)
        updateTextInput(session, "ot", value = e$ot)
        updateTextInput(session, "sc", value = e$sc)
      }
    })
    
    W <- reactive({
      if (input$rt_mode != "workers") return(NULL)
      validate(need(isTRUE(input$W >= 0), "Enter the workforce W."))
      round(input$W)
    })
    
    tr <- reactive({
      p <- prob(); nT <- length(p$D)
      if (is.null(W())) {
        rt <- ap_parse_vec(input$rt_units, nT, "Regular time capacity")
      } else {
        rt <- p$K * p$n * W()
      }
      ot <- ap_parse_vec(input$ot, nT, "Overtime capacity")
      sc <- ap_parse_vec(input$sc, nT, "Subcontracting capacity")
      cRT <- if (p$cost$rmode == "unit") p$cost$R else p$cost$R / p$K
      ap_transport(p, rt, ot, sc, cRT)
    })
    tr_ok <- ap_guard(tr, output)
    
    plans <- reactive({
      p <- prob(); tb <- tr_ok()
      list(cheap = ap_transport_plan(p, tb, tb$cheap, W()),
           nw    = ap_transport_plan(p, tb, tb$nw, W()))
    })
    
    # overtime / subcontracting count as used when any period has capacity for them
    output$cost_warn <- renderUI({
      p <- prob(); nT <- length(p$D)
      used <- function(txt) {
        x <- tryCatch(ap_parse_vec(txt, nT, "Capacity"), error = function(e) 0)
        any(x > 0)
      }
      ap_zero_cost_warning(p$cost, used(input$ot), used(input$sc))
    })

    output$summary <- renderText({
      tb <- tr_ok()
      check <- ""
      if (!is.na(tb$lp)) {
        check <- paste0("\nLP check: the optimum of the same tableau is ", ap_money(tb$lp))
        if (tb$cost_cheap <= tb$lp + 0.01) check <- paste0(check, ", so cheapest cell first is optimal.")
      }
      paste0("Tableau cost, north-west corner:    ", ap_money(tb$cost_nw), "\n",
             "Tableau cost, cheapest cell first:  ", ap_money(tb$cost_cheap),
             "  (saves ", ap_money(tb$cost_nw - tb$cost_cheap), ")", check,
             "\nThe cost table below also counts holding of I_T, hiring/firing to reach W and payroll if used.")
    })
    
    output$alloc_title <- renderText({
      if (input$method == "cheap") "Allocation: cheapest cell first (optimal)" else "Allocation: north-west corner"
    })
    
    output$alloc <- renderTable({
      tb <- tr_ok()
      X <- if (input$method == "cheap") tb$cheap else tb$nw
      ap_tableau_df(prob(), tb, X, "Net demand")
    }, align = "r")
    
    output$cost_matrix <- renderTable({
      tb <- tr_ok()
      ap_tableau_df(prob(), tb, tb$C, "Net demand", show_zero = TRUE)
    }, align = "r")
    
    output$cum_plot <- renderPlot({
      pl <- plans()
      ap_cum_plot(prob(), list("Cheapest cell first" = pl$cheap$cum, "North-west corner" = pl$nw$cum),
                  "Cumulative production vs cumulative net demand")
    })
    
    output$costs <- renderTable({
      pl <- plans()
      ap_cost_compare("Cheapest cell first" = pl$cheap$costs, "North-west corner" = pl$nw$costs)
    }, align = "r")
    
    output$plan <- renderTable({
      pl <- plans()[[input$method]]
      ap_show(pl$table)
    }, align = "r")
    
    reactive(plans()[[input$method]])
  })
}
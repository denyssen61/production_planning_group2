# =====================================================================
# AGGREGATE PLANNING - LINEAR PROGRAMMING TAB
# Book LP model with overtime / idle time / subcontracting options.
# Needs the lpSolve package.
# =====================================================================

# ---------------------------------------------------------------------
# 4) LINEAR PROGRAMMING (book formulation, 8T variables)
#    variables per period: W H F P I O U S
#    (A) W_t = W_(t-1) + H_t - F_t
#    (B) P_t = K n_t W_t + O_t - U_t
#    (C) I_t = I_(t-1) + P_t + S_t - D_t
#    I_T >= required ending inventory
# ---------------------------------------------------------------------
ap_lp_solve <- function(p, o, Wfix = NULL) {
  nT <- length(p$D); nv <- 8 * nT; cs <- p$cost
  v <- function(t, k) 8 * (t - 1) + k     # k: 1 W, 2 H, 3 F, 4 P, 5 I, 6 O, 7 U, 8 S
  
  obj <- numeric(nv)
  for (t in seq_len(nT)) {
    obj[v(t, 2)] <- cs$H; obj[v(t, 3)] <- cs$F; obj[v(t, 5)] <- cs$I
    obj[v(t, 6)] <- cs$O; obj[v(t, 7)] <- cs$U; obj[v(t, 8)] <- cs$S
    if (cs$rmode == "unit") {             # regular time units = P_t - O_t
      obj[v(t, 4)] <- obj[v(t, 4)] + cs$R
      obj[v(t, 6)] <- obj[v(t, 6)] - cs$R
    } else {                              # payroll per worker-day
      obj[v(t, 1)] <- obj[v(t, 1)] + cs$R * p$n[t]
    }
  }
  
  A <- list(); dirs <- character(0); rhs <- numeric(0)
  add <- function(idx, val, d, r) {
    row <- numeric(nv); row[idx] <- val
    A[[length(A) + 1]] <<- row; dirs <<- c(dirs, d); rhs <<- c(rhs, r)
  }
  for (t in seq_len(nT)) {
    if (t == 1) {
      add(c(v(1, 1), v(1, 2), v(1, 3)), c(1, -1, 1), "=", p$W0)
      add(c(v(1, 5), v(1, 4), v(1, 8)), c(1, -1, -1), "=", p$I0 - p$D[1])
    } else {
      add(c(v(t, 1), v(t - 1, 1), v(t, 2), v(t, 3)), c(1, -1, -1, 1), "=", 0)
      add(c(v(t, 5), v(t - 1, 5), v(t, 4), v(t, 8)), c(1, -1, -1, -1), "=", -p$D[t])
    }
    add(c(v(t, 4), v(t, 1), v(t, 6), v(t, 7)), c(1, -p$K * p$n[t], -1, 1), "=", 0)
    
    if (!o$ot) {
      add(v(t, 6), 1, "=", 0)
    } else if (isTRUE(o$ot_limit >= 0)) {
      add(c(v(t, 6), v(t, 1)), c(1, -o$ot_limit / 100 * p$K * p$n[t]), "<=", 0)
    }
    if (!o$idle) add(v(t, 7), 1, "=", 0)
    if (!o$sc) {
      add(v(t, 8), 1, "=", 0)
    } else if (isTRUE(o$sc_limit >= 0)) {
      add(v(t, 8), 1, "<=", o$sc_limit)
    }
    if (o$nofire) add(v(t, 3), 1, "=", 0)
    if (!is.null(Wfix)) add(v(t, 1), 1, "=", Wfix[t])
  }
  add(v(nT, 5), 1, ">=", p$IT)
  
  res <- lpSolve::lp("min", obj, do.call(rbind, A), dirs, rhs)
  if (res$status != 0) return(NULL)
  x <- matrix(res$solution, nrow = nT, byrow = TRUE,
              dimnames = list(NULL, c("W", "H", "F", "P", "I", "O", "U", "S")))
  x[abs(x) < 1e-7] <- 0
  x
}

# The model written out, with the numbers of the first period
ap_lp_text <- function(p, o) {
  cs <- p$cost; nT <- length(p$D)
  f <- function(x) format(round(x, 4), big.mark = ",", scientific = FALSE, trim = TRUE)
  term <- function(cost, what) if (cost != 0) paste0(f(cost), " ", what)
  reg <- if (cs$rmode == "unit") {
    term(cs$R, if (o$ot) "(P_t - O_t)" else "P_t")
  } else {
    term(cs$R, "n_t W_t")
  }
  obj <- c(term(cs$H, "H_t"), term(cs$F, "F_t"), term(cs$I, "I_t"), reg,
           if (o$ot) term(cs$O, "O_t"), if (o$idle) term(cs$U, "U_t"),
           if (o$sc) term(cs$S, "S_t"))
  if (length(obj) == 0) obj <- "0"
  b_extra <- paste0(if (o$ot) " - O_1", if (o$idle) " + U_1")
  c_extra <- if (o$sc) " - S_1" else ""
  lines <- c(
    paste0("min  sum over t = 1..", nT, " of [ ", paste(obj, collapse = " + "), " ]"),
    "",
    paste0("subject to, for every period t (shown for t = 1, ", p$names[1], "):"),
    paste0("  (A) W_1 - H_1 + F_1 = ", f(p$W0), "            workforce balance, W_0 = ", f(p$W0)),
    paste0("  (B) P_1 - ", f(p$K * p$n[1]), " W_1", b_extra, " = 0        production, K n_1 = ",
           f(p$K), " x ", f(p$n[1])),
    paste0("  (C) I_1 - P_1", c_extra, " = ", f(p$I0 - p$D[1]),
           "            inventory, I_0 - D_1 = ", f(p$I0), " - ", f(p$D[1])),
    paste0("  (E) I_", nT, " >= ", f(p$IT), "                     required ending inventory"),
    if (o$ot && isTRUE(o$ot_limit >= 0))
      paste0("      O_t <= ", f(o$ot_limit / 100), " K n_t W_t            overtime limit"),
    if (o$sc && isTRUE(o$sc_limit >= 0))
      paste0("      S_t <= ", f(o$sc_limit), "                    subcontracting limit"),
    if (o$nofire) "      F_t = 0                         no firing",
    "  all variables >= 0",
    "",
    paste0(8 * nT, " variables (W, H, F, P, I, O, U, S per period), ",
           3 * nT, " balance constraints.")
  )
  paste(lines, collapse = "\n")
}



# ---- 7c) Linear programming -----------------------------------------
ap_lp_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      checkboxInput(ns("ot"), "Allow overtime (O_t)", FALSE),
      conditionalPanel(
        condition = "input.ot", ns = ns,
        numericInput(ns("ot_limit"), "Overtime limit, % of regular time output (empty = no limit)",
                     NA, min = 0)
      ),
      checkboxInput(ns("idle"), "Allow idle time (U_t)", FALSE),
      conditionalPanel(
        condition = "input.idle", ns = ns,
        numericInput(ns("cU"), "Idle time cost per unit (c_U, often 0)", 0, min = 0)
      ),
      checkboxInput(ns("sc"), "Allow subcontracting (S_t)", FALSE),
      conditionalPanel(
        condition = "input.sc", ns = ns,
        numericInput(ns("sc_limit"), "Subcontracting limit per period (empty = no limit)",
                     NA, min = 0)
      ),
      checkboxInput(ns("nofire"), "No firing (no-layoff policy)", FALSE),
      helpText("Whole workers: the workforce of the LP solution is rounded up,",
               "and the LP is solved again with these workforce levels fixed.")
    ),
    mainPanel(
      uiOutput(ns("cost_warn")),
      h4("The LP model"),
      verbatimTextOutput(ns("model")),
      uiOutput(ns("check")),
      verbatimTextOutput(ns("summary")),
      plotOutput(ns("cum_plot"), height = "340px"),
      h4("Cost of each item"),
      tableOutput(ns("costs")),
      h4("Plan with whole workers"),
      tableOutput(ns("plan_whole")),
      h4("Original LP solution (fractional workers)"),
      tableOutput(ns("plan_frac"))
    )
  )
}

ap_lp_server <- function(id, prob) {
  moduleServer(id, function(input, output, session) {
    opt <- reactive(list(ot = isTRUE(input$ot), ot_limit = input$ot_limit,
                         idle = isTRUE(input$idle), sc = isTRUE(input$sc),
                         sc_limit = input$sc_limit, nofire = isTRUE(input$nofire)))
    
    p_lp <- reactive({
      p <- prob()
      p$cost$U <- if (isTRUE(input$idle)) ap_num0(input$cU) else 0
      p
    })
    
    sol <- reactive({
      validate(need(requireNamespace("lpSolve", quietly = TRUE),
                    "Install the lpSolve package: install.packages(\"lpSolve\")"))
      p <- p_lp(); o <- opt()
      x <- ap_lp_solve(p, o)
      validate(need(!is.null(x), "The LP has no feasible solution with these options."))
      # Round the LP workforce up WITHOUT round(x, 2) first (ap_wceil does that):
      # 46.0025 must become 47. With 46, March is 0.05 units short and the LP
      # (continuous production) is infeasible. 1e-6 only absorbs solver noise.
      xw <- ap_lp_solve(p, o, Wfix = ceiling(x[, "W"] - 1e-6))
      validate(need(!is.null(xw), "No feasible plan after rounding the workforce up."))
      list(frac  = ap_plan(p, x[, "W"], P = x[, "P"], O = x[, "O"], U = x[, "U"], S = x[, "S"]),
           whole = ap_plan(p, xw[, "W"], P = xw[, "P"], O = xw[, "O"], U = xw[, "U"], S = xw[, "S"]))
    })
    sol_ok <- ap_guard(sol, output)
    
    output$cost_warn <- renderUI({
      p <- prob()
      ap_zero_cost_warning(p$cost, isTRUE(input$ot), isTRUE(input$sc))
    })

    output$model <- renderText(ap_lp_text(p_lp(), opt()))
    
    output$summary <- renderText({
      s <- sol_ok(); p <- prob()
      paste0("Optimal cost: ", ap_money(s$frac$costs[["Total"]]), " (fractional workers), ",
             ap_money(s$whole$costs[["Total"]]), " (whole workers)\n",
             "Workforce (whole workers): ", ap_levels_text(p, s$whole$W, max_runs = 6))
    })
    
    output$cum_plot <- renderPlot({
      s <- sol_ok()
      ap_cum_plot(prob(), list("Cum. production + subcontracting, whole workers" = s$whole$cum,
                               "Cum. production + subcontracting, LP solution" = s$frac$cum),
                  "Cumulative production vs cumulative net demand")
    })
    
    output$costs <- renderTable({
      s <- sol_ok()
      out <- ap_cost_compare("LP solution (fractional workers)" = s$frac$costs,
                             "Whole workers" = s$whole$costs)
      out$Difference <- ap_money(s$whole$costs[out$Item] - s$frac$costs[out$Item])
      out
    }, align = "r")
    
    output$plan_whole <- renderTable(ap_show(sol_ok()$whole$table), align = "r")
    output$plan_frac  <- renderTable(ap_show(sol_ok()$frac$table), align = "r")
    
    reactive(sol_ok()$whole)
  })
}

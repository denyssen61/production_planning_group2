# =====================================================================
# INVENTORY PLANNING - SINGLE PERIOD, NEWSVENDOR (Nahmias, Section 5.3)
#   overage  c_o = c - v                 (unit cost - salvage value)
#   underage c_u = p - c + penalty       (lost profit + lost goodwill)
#   critical ratio CR = c_u / (c_u + c_o);  choose Q* with F(Q*) = CR
#   normal demand:   Q* = mu + z sigma, z = the CR quantile of N(0, 1)
#   discrete demand: Q* = smallest demand value with F(Q) >= CR
#   starting inventory u: order Q* - u if u < Q*, otherwise order nothing.
# Expected cost G(Q) = c_o E[(Q - D)+] + c_u E[(D - Q)+]
# =====================================================================

# Normal loss function L(z) = E[(Z - z)+]
inv_L <- function(z) dnorm(z) - z * (1 - pnorm(z))

inv_nv_cost_normal <- function(Q, mu, sigma, co, cu) {
  L <- sigma * inv_L((Q - mu) / sigma)          # expected shortage E[(D - Q)+]
  over <- Q - mu + L                            # expected leftover E[(Q - D)+]
  list(G = co * over + cu * L, over = over, short = L)
}

inv_nv_cost_discrete <- function(Q, d, p, co, cu) {
  over <- sapply(Q, function(q) sum(pmax(q - d, 0) * p))
  short <- sapply(Q, function(q) sum(pmax(d - q, 0) * p))
  list(G = co * over + cu * short, over = over, short = short)
}

# Discrete demand table: column 1 = demand, column 2 = probability (or frequency)
inv_nv_table <- function(df) {
  validate(need(!is.null(df) && ncol(df) >= 2 && nrow(df) >= 1,
                "Discrete demand: write 'Demand, Probability' on the first line and one value per line."))
  d <- suppressWarnings(as.numeric(gsub(",", ".", as.character(df[[1]]))))
  p <- suppressWarnings(as.numeric(gsub(",", ".", as.character(df[[2]]))))
  validate(need(!anyNA(d) && !anyNA(p), "Discrete demand: every cell must be a number."))
  validate(need(all(d >= 0) && all(p >= 0), "Discrete demand: demand and probability cannot be negative."))
  validate(need(!anyDuplicated(d), "Discrete demand: every demand value must appear once."))
  validate(need(sum(p) > 0, "Discrete demand: the probabilities add up to 0."))
  o <- order(d)
  data.frame(d = d[o], p = p[o] / sum(p), raw_sum = sum(p))
}

inv_newsvendor_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      h4("Costs (per unit)"),
      numericInput(ns("c"), "Unit cost c ($)", 0.25, min = 0),
      numericInput(ns("p"), "Selling price p ($)", 0.75, min = 0),
      numericInput(ns("v"), "Salvage value v of a leftover unit ($)", 0.10, min = 0),
      numericInput(ns("pen"), "Penalty for a lost customer (goodwill, optional, $)", 0, min = 0),
      numericInput(ns("u"), "Starting inventory u (units on hand)", 0, min = 0),
      h4("Demand"),
      radioButtons(ns("dist"), NULL, c("Normal (mean and standard deviation)" = "normal",
                                       "Discrete table" = "discrete"), "normal"),
      conditionalPanel(condition = "input.dist == 'normal'", ns = ns,
                       numericInput(ns("mu"), "Mean mu", 11.73, min = 0),
                       numericInput(ns("sigma"), "Standard deviation sigma", 4.74, min = 0)),
      conditionalPanel(condition = "input.dist == 'discrete'", ns = ns,
                       textAreaInput(ns("table"), "Demand, probability (or frequency); one value per line",
                                     paste0("Demand,Probability\n8,0.05\n9,0.08\n10,0.12\n11,0.15\n",
                                            "12,0.17\n13,0.14\n14,0.11\n15,0.08\n16,0.06\n17,0.04"),
                                     rows = 10),
                       fileInput(ns("file"), "...or upload it (Excel or csv)", accept = c(".csv", ".xlsx", ".xls"))),
      helpText("Default: Mac's newsstand (Nahmias): c = $0.25, p = $0.75, salvage v = $0.10,",
               "normal demand, mean 11.73, sd 4.74 -> CR = 0.7692, Q* = 15.22, rounded up to 16.")
    ),
    mainPanel(
      uiOutput(ns("check")),
      uiOutput(ns("summary")),
      uiOutput(ns("note")),
      plotOutput(ns("plot"), height = "360px"),
      h4("Results"),
      tableOutput(ns("results")),
      inv_download_ui(ns, "dl", "Download the results")
    )
  )
}

inv_newsvendor_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    upload <- reactiveVal(NULL)
    observeEvent(input$file, upload(inv_read_file(input$file$datapath, input$file$name)))
    observeEvent(input$table, upload(NULL), ignoreInit = TRUE)   # typing again uses the text box

    res <- reactive({
      c <- inv_val(input$c); p <- inv_val(input$p); v <- inv_val(input$v)
      pen <- inv_val(input$pen); u <- inv_val(input$u)
      inv_check(list("Unit cost c" = c, "Selling price p" = p, "Salvage value v" = v,
                     "Penalty cost" = pen, "Starting inventory u" = u))
      validate(need(v < c, "The salvage value must be below the unit cost (otherwise c_o <= 0 and you would stock without limit)."))
      co <- c - v; cu <- p - c + pen
      validate(need(cu > 0, "The selling price plus the penalty must be above the unit cost (c_u > 0)."))
      cr <- cu / (cu + co)
      out <- list(co = co, cu = cu, cr = cr, u = u, dist = input$dist)
      if (input$dist == "normal") {
        mu <- inv_val(input$mu); s <- inv_val(input$sigma)
        inv_check(list("Mean" = mu, "Standard deviation" = s), positive = "Standard deviation")
        z <- qnorm(cr)
        out$z <- z; out$Qopt <- mu + z * s; out$mu <- mu; out$sigma <- s
        out$Q <- max(0, inv_up(out$Qopt))
        out$S <- max(out$Q, u)                   # stock level after ordering
        out$cost <- inv_nv_cost_normal(out$S, mu, s, co, cu)
      } else {
        df <- if (!is.null(upload())) upload() else
          tryCatch(utils::read.csv(text = input$table, strip.white = TRUE, check.names = FALSE),
                   error = function(e) NULL)
        tb <- inv_nv_table(df)
        F <- cumsum(tb$p)
        k <- which(F >= cr - 1e-12)[1]
        out$tb <- tb; out$F <- F; out$Qopt <- tb$d[k]; out$Q <- inv_up(tb$d[k])
        out$S <- max(out$Q, u)                   # stock level after ordering
        out$cost <- inv_nv_cost_discrete(out$S, tb$d, tb$p, co, cu)
      }
      out$order <- max(out$Q - u, 0)
      out
    })
    ok <- inv_guard(res, output)


    output$summary <- renderUI({
      r <- ok()
      ord <- if (r$u > 0) {
        if (r$order > 0) paste0("; with ", inv_num(r$u), " units on hand, order ", inv_num(r$order), " units")
        else paste0("; you already have ", inv_num(r$u), " units on hand, so order nothing")
      } else paste0("; order ", inv_num(r$order), " units")
      inv_summary_box(paste0(
        "Stock ", inv_num(r$S), " units for the period", ord, ". Expected overage + underage cost: ",
        inv_money(r$cost$G), " (expected leftover ", inv_num(r$cost$over, 2), " units, expected shortage ",
        inv_num(r$cost$short, 2), " units)."))
    })

    output$note <- renderUI({
      r <- ok()
      if (r$dist == "discrete" && abs(r$tb$raw_sum[1] - 1) > 1e-6)
        div(class = "alert alert-info", paste0(
          "The second column adds up to ", inv_num(r$tb$raw_sum[1], 4),
          ", so it was read as frequencies and divided by this total."))
    })

    output$plot <- renderPlot({
      r <- ok()
      par(mfrow = c(1, 2), mar = c(5, 5, 3, 1))
      if (r$dist == "normal") {
        x <- seq(max(0, r$mu - 3.5 * r$sigma), r$mu + 3.5 * r$sigma, length.out = 300)
        plot(x, pnorm(x, r$mu, r$sigma), type = "l", lwd = 2, col = "#1f77b4", ylim = c(0, 1),
             xlab = "Demand / order quantity", ylab = "F(Q) = P(D <= Q)", main = "Critical ratio")
        q <- seq(max(0, r$mu - 3 * r$sigma), r$mu + 3 * r$sigma, length.out = 200)
        G <- inv_nv_cost_normal(q, r$mu, r$sigma, r$co, r$cu)$G
      } else {
        plot(stepfun(r$tb$d, c(0, r$F)), do.points = TRUE, lwd = 2, col = "#1f77b4", ylim = c(0, 1),
             xlab = "Demand / order quantity", ylab = "F(Q) = P(D <= Q)", main = "Critical ratio")
        q <- seq(min(r$tb$d), max(r$tb$d))
        G <- inv_nv_cost_discrete(q, r$tb$d, r$tb$p, r$co, r$cu)$G
      }
      abline(h = r$cr, lty = 2, col = "#d62728"); abline(v = r$Qopt, lty = 2, col = "#2ca02c")
      legend("bottomright", bty = "n", cex = 0.85, lty = 2, col = c("#d62728", "#2ca02c"),
             legend = c(paste0("CR = ", inv_num(r$cr, 4)), paste0("Q* = ", inv_num(r$Qopt, 2))))
      plot(q, G, type = if (r$dist == "normal") "l" else "b", lwd = 2, col = "#1f77b4",
           xlab = "Order quantity Q", ylab = "Expected cost G(Q) ($)", main = "Expected cost")
      points(r$S, r$cost$G, pch = 8, cex = 2, lwd = 2)
    })

    results <- reactive({
      r <- ok()
      m <- c("Overage cost c_o = c - v", "Underage cost c_u = p - c + penalty",
             "Critical ratio c_u / (c_u + c_o)")
      v <- c(r$co, r$cu, round(r$cr, 4))
      if (r$dist == "normal") { m <- c(m, "z (standard normal)"); v <- c(v, round(r$z, 4)) }
      m <- c(m, "Q* (exact)", "Q* rounded up (order-up-to level)", "Starting inventory u", "Order quantity",
             "Stock level for the period",
             "Expected leftover units", "Expected shortage units", "Expected overage + underage cost ($)")
      v <- c(v, round(r$Qopt, 2), r$Q, r$u, r$order, r$S, round(r$cost$over, 2), round(r$cost$short, 2),
             round(r$cost$G, 2))
      data.frame(Measure = m, Value = v, check.names = FALSE)
    })
    output$results <- renderTable({
      t <- results()
      t$Value <- inv_num4(t$Value)
      t
    }, align = "lr")
    inv_download_server(output, "dl", "newsvendor_results", results)
  })
}

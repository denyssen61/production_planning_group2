# =====================================================================
# INVENTORY PLANNING - ALL-UNITS QUANTITY DISCOUNT (Nahmias, Section 4.7)
# Price c_j holds for ALL units when the order quantity Q is in [b_j, b_(j+1)).
#   EOQ_j = sqrt(2 K lambda / (I c_j))   (or with one fixed h)
#   realizable: b_j <= EOQ_j < b_(j+1)  -> candidate Q_j = EOQ_j
#   EOQ_j < b_j                          -> candidate Q_j = b_j (the break point)
#   EOQ_j >= b_(j+1)                     -> no candidate (a lower price does better)
#   G_j(Q) = lambda c_j + K lambda / Q + h_j Q / 2   (purchase cost included)
# The best order quantity is the candidate with the lowest G_j.
# =====================================================================

# Default price breaks: the trash bag example (Nahmias)
inv_breaks_default <- data.frame(id = 1:3, from = c(0, 500, 1000), price = c(0.30, 0.29, 0.28))

# Checks of the price break table (same rules as before)
inv_check_breaks <- function(b, price) {
  validate(need(length(b) >= 1, "Price breaks: add at least one price range."))
  validate(need(!anyNA(b) && !anyNA(price), "Price breaks: every cell must be a number."))
  validate(need(all(b >= 0) && all(price >= 0), "Price breaks: quantities and prices cannot be negative."))
  validate(need(all(diff(b) > 0),
                "Price breaks: the 'from' quantities must be in increasing order (each range starts above the one before)."))
  data.frame(from = b, price = price)
}

inv_discount <- function(br, lam, K, I = NULL, h_fixed = NULL) {
  nb <- nrow(br)
  upper <- c(br$from[-1], Inf)
  h <- if (is.null(h_fixed)) I * br$price else rep(h_fixed, nb)
  eoq <- sqrt(2 * K * lam / h)
  real <- eoq >= br$from & eoq < upper
  Q <- ifelse(real, inv_up(eoq), ifelse(eoq < br$from, br$from, NA))
  Q <- ifelse(!is.na(Q) & Q >= upper, upper - 1, Q)            # rounding up must stay in range
  Q[!is.na(Q) & Q <= 0] <- NA                                   # Q = 0 is not an order
  G <- lam * br$price + K * lam / Q + h * Q / 2
  best <- if (all(is.na(G))) NA else which.min(G)
  data.frame(from = br$from, to = upper - 1, price = br$price, h = h, eoq = eoq,
             realizable = real, Q = Q, purchase = lam * br$price, order = K * lam / Q,
             hold = h * Q / 2, G = G, best = seq_len(nb) %in% best)
}

inv_discount_plot <- function(d, lam, K) {
  cols <- c("#1f77b4", "#ff7f0e", "#2ca02c", "#d62728", "#9467bd", "#8c564b", "#e377c2", "#7f7f7f")
  cols <- rep(cols, length.out = nrow(d))
  qmax <- max(c(d$from, d$eoq, d$Q), na.rm = TRUE) * 1.6
  q <- seq(max(1, min(d$eoq) * 0.3), qmax, length.out = 400)
  Gc <- sapply(seq_len(nrow(d)), function(j) lam * d$price[j] + K * lam / q + d$h[j] * q / 2)
  gmin <- min(d$G, na.rm = TRUE)
  ylim <- c(min(Gc) * 0.995, max(gmin * 1.12, max(d$G, na.rm = TRUE) * 1.03))
  par(mar = c(5, 5, 3, 1))
  matplot(q, Gc, type = "l", lty = 3, col = cols, ylim = ylim,
          xlab = "Order quantity Q", ylab = "Annual cost G(Q) incl. purchase ($)",
          main = "Annual cost curve of every price (solid = valid range)")
  for (j in seq_len(nrow(d))) {
    ok <- q >= d$from[j] & q <= d$to[j] + 1
    graphics::lines(q[ok], Gc[ok, j], lwd = 3, col = cols[j])
  }
  abline(v = d$from[-1], col = "grey70", lty = 2)
  cand <- !is.na(d$Q)
  points(d$Q[cand], d$G[cand], pch = 21, bg = "white", col = cols[cand], cex = 1.4, lwd = 2)
  points(d$Q[d$best], d$G[d$best], pch = 8, cex = 2.2, lwd = 2)
  legend("topright", bty = "n", cex = 0.9, col = c(cols, "black"),
         lwd = c(rep(3, nrow(d)), NA), pch = c(rep(NA, nrow(d)), 8),
         legend = c(paste0("$", inv_num4(d$price), " (Q from ", inv_num(d$from), ")"), "Best order quantity"))
}

inv_discount_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      inv_units_ui(ns, demand_unit = "year", show_unit = "week", lead = FALSE),
      h4("Item"),
      numericInput(ns("lambda"), "Demand rate lambda (units per time unit)", 600, min = 0),
      numericInput(ns("K"), "Order cost K ($ per order)", 8, min = 0),
      radioButtons(ns("h_mode"), "Holding cost",
                   c("Interest rate I x price c (changes with the price)" = "Ic",
                     "Fixed h (per unit per year, same for every price)" = "h"), "Ic"),
      conditionalPanel(condition = "input.h_mode == 'Ic'", ns = ns,
                       numericInput(ns("I"), "I (annual interest rate, 0.20 = 20%)", 0.2, min = 0)),
      conditionalPanel(condition = "input.h_mode == 'h'", ns = ns,
                       numericInput(ns("h"), "h ($ per unit per year)", 0.06, min = 0)),
      h4("Price breaks"),
      helpText("One row per price range: the smallest order quantity of the range and its unit price.",
               "The last range has no upper limit."),
      uiOutput(ns("breaks_ui")),
      actionButton(ns("add_row"), "Add a row", icon = icon("plus")),
      actionButton(ns("reset_rows"), "Back to the book example"),
      helpText("Default: the trash bag example (Nahmias): lambda = 600 per year, K = $8, I = 20%.")
    ),
    mainPanel(
      uiOutput(ns("check")),
      uiOutput(ns("summary")),
      uiOutput(ns("warn")),
      plotOutput(ns("plot"), height = "400px"),
      h4("Every price"),
      tableOutput(ns("table")),
      inv_download_ui(ns, "dl", "Download the table")
    )
  )
}

inv_discount_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ---- editable price break table ----
    br_rows <- reactiveVal(inv_breaks_default)        # id, from, price of every row
    state <- new.env()
    state$next_id <- max(inv_breaks_default$id) + 1
    state$has_delete <- character(0)                  # rows whose delete button is watched

    # value typed in a cell (or the stored one before the cell exists)
    cell <- function(name, stored) {
      x <- input[[name]]
      if (is.null(x)) stored else inv_val(x)
    }
    # the rows with what the user typed in them
    typed_rows <- function() {
      r <- br_rows()
      r$from <- vapply(seq_len(nrow(r)), function(i) cell(paste0("from_", r$id[i]), r$from[i]), 0)
      r$price <- vapply(seq_len(nrow(r)), function(i) cell(paste0("price_", r$id[i]), r$price[i]), 0)
      r
    }

    output$breaks_ui <- renderUI({
      r <- br_rows()
      tagList(
        fluidRow(column(5, strong("From quantity")), column(5, strong("Unit price ($)")), column(2)),
        lapply(seq_len(nrow(r)), function(i) {
          rid <- r$id[i]
          fluidRow(
            column(5, numericInput(ns(paste0("from_", rid)), NULL, r$from[i], min = 0)),
            column(5, numericInput(ns(paste0("price_", rid)), NULL, r$price[i], min = 0, step = 0.01)),
            column(2, actionButton(ns(paste0("del_", rid)), NULL, icon = icon("trash"),
                                   title = "Delete this row")))
        }))
    })

    observeEvent(input$add_row, {
      r <- isolate(typed_rows())
      rid <- state$next_id; state$next_id <- rid + 1
      br_rows(rbind(r, data.frame(id = rid, from = NA_real_, price = NA_real_)))
    })

    observeEvent(input$reset_rows, {
      r <- inv_breaks_default
      r$id <- state$next_id + seq_len(nrow(r)) - 1     # new ids, so the cells start fresh
      state$next_id <- max(r$id) + 1
      br_rows(r)
    })

    # one delete observer per row
    observe({
      for (rid in br_rows()$id) {
        key <- as.character(rid)
        if (!(key %in% state$has_delete)) {
          state$has_delete <- c(state$has_delete, key)
          local({
            this <- rid
            observeEvent(input[[paste0("del_", this)]], {
              r <- isolate(typed_rows())
              if (nrow(r) <= 1) {
                showNotification("At least one price range is needed.", type = "warning")
              } else {
                br_rows(r[r$id != this, , drop = FALSE])
              }
            }, ignoreInit = TRUE)
          })
        }
      }
    })

    res <- reactive({
      lam <- inv_val(input$lambda); K <- inv_val(input$K)
      inv_check(list("Demand rate" = lam, "Order cost K" = K), positive = c("Demand rate", "Order cost K"))
      tr <- typed_rows()
      br <- inv_check_breaks(tr$from, tr$price)
      lamy <- lam * inv_py(input, "d_unit")
      d <- if (identical(input$h_mode, "h")) {
        h <- inv_val(input$h)
        inv_check(list("Holding cost h" = h), positive = "Holding cost h")
        inv_discount(br, lamy, K, h_fixed = h)
      } else {
        I <- inv_val(input$I)
        inv_check(list("Interest rate I" = I), positive = "Interest rate I")
        validate(need(all(br$price > 0), "With h = I x c every price must be above 0."))
        inv_discount(br, lamy, K, I = I)
      }
      validate(need(any(d$best), "No price range gives a valid order quantity."))
      list(d = d, lam = lamy, K = K, spy = inv_py(input, "s_unit"))
    })
    ok <- inv_guard(res, output)


    output$warn <- renderUI({
      d <- ok()$d
      if (nrow(d) > 1 && any(diff(d$price) >= 0))
        div(class = "alert alert-warning",
            "Warning: the unit price does not fall from one range to the next. ",
            "In an all-units discount a larger order should get a lower price; check the table.")
    })

    output$summary <- renderUI({
      r <- ok(); d <- r$d; b <- d[d$best, ]
      others <- d$G[!d$best & !is.na(d$G)]
      save <- if (length(others)) paste0(", ", inv_money(min(others) - b$G),
                                         " less than the next best candidate") else ""
      rng <- if (is.finite(b$to)) paste0(inv_num(b$from), " to ", inv_num(b$to)) else
        paste0(inv_num(b$from), " or more")
      inv_summary_box(paste0(
        "Order ", inv_num(b$Q), " units at ", inv_money(b$price), " each (price range ", rng, "), ",
        "about every ", inv_num(b$Q / r$lam * r$spy, 1), " ", input$s_unit, "s; total annual cost ",
        inv_money(b$G), save, "."))
    })

    output$plot <- renderPlot({ r <- ok(); inv_discount_plot(r$d, r$lam, r$K) })

    tab <- reactive({
      d <- ok()$d
      data.frame(
        "Order quantity range" = ifelse(is.finite(d$to), paste0(inv_num(d$from), " - ", inv_num(d$to)),
                                        paste0(inv_num(d$from), " or more")),
        "Unit price" = d$price, h = round(d$h, 4), EOQ = round(d$eoq, 2),
        "Realizable?" = ifelse(d$realizable, "yes",
                               ifelse(d$eoq < d$from, "no, below the range", "no, above the range")),
        "Candidate Q" = d$Q,
        "Purchase cost" = round(d$purchase, 2), "Ordering cost" = round(d$order, 2),
        "Holding cost" = round(d$hold, 2), "Total annual cost" = round(d$G, 2),
        Best = ifelse(d$best, "<- best", ""), check.names = FALSE)
    })
    output$table <- renderTable({
      t <- tab()
      t[["Unit price"]] <- inv_num4(t[["Unit price"]]); t$h <- inv_num4(t$h)
      t <- inv_show(t)
      t[["Candidate Q"]][is.na(tab()[["Candidate Q"]])] <- "- (not a candidate)"
      t
    }, align = "r")
    inv_download_server(output, "dl", "quantity_discount", tab)
  })
}

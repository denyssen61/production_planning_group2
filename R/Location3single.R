# =====================================================================
# FACILITY LOCATION - SINGLE NEW FACILITY
# Rectilinear minisum: weighted median rule (x and y separately).
# Euclidean minisum: Weiszfeld iterations started from the gravity
# solution.
# Book example: Example 10.5 / 10.8, University of the Far West
# (median rule (6, 12), cost 1,781; Weiszfeld -> (8.621, 11.907)).
# =====================================================================

loc_ex_single <- paste(
  "School,x,y,Weight",
  "Business,5,13,31",
  "Education,8,18,28",
  "Engineering,0,0,19",
  "Humanities,6,3,53",
  "Law,14,20,32",
  "Science,10,12,41", sep = "\n")

# Weighted median of one coordinate
loc_median <- function(v, w, nm) {
  o <- order(v); cum <- cumsum(w[o]); half <- sum(w) / 2
  k <- which(cum >= half - 1e-9)[1]
  tie <- abs(cum[k] - half) < 1e-9 && k < length(v)
  list(table = data.frame(Point = nm[o], Coordinate = v[o], Weight = w[o], "Cumulative weight" = cum,
                          check.names = FALSE),
       star = v[o][k], k = k, tie = tie, to = if (tie) v[o][k + 1] else NA, half = half)
}

loc_weiszfeld <- function(p, tol = 1e-4, max_iter = 200) {
  f <- function(x, y) sum(p$w * sqrt((x - p$x)^2 + (y - p$y)^2))
  x <- sum(p$w * p$x) / sum(p$w); y <- sum(p$w * p$y) / sum(p$w)    # gravity solution
  its <- data.frame(Iteration = 0, x = x, y = y, Cost = f(x, y), Change = NA)
  first <- NULL; note <- ""
  for (k in seq_len(max_iter)) {
    d <- sqrt((x - p$x)^2 + (y - p$y)^2)
    if (any(d < 1e-12)) {
      note <- "An iterate landed exactly on an existing facility, so the method stops here."
      break
    }
    g <- p$w / d
    nx <- sum(p$x * g) / sum(g); ny <- sum(p$y * g) / sum(g)
    if (k == 1) first <- data.frame(Point = p$name, a = p$x, b = p$y, w = p$w, d = d, "g = w / d" = g,
                                    "a x g" = p$x * g, "b x g" = p$y * g, check.names = FALSE)
    change <- abs(nx - x) + abs(ny - y)
    x <- nx; y <- ny
    its <- rbind(its, data.frame(Iteration = k, x = x, y = y, Cost = f(x, y), Change = change))
    if (change < tol) break
  }
  list(its = its, first = first, x = x, y = y, cost = f(x, y), note = note)
}

loc_single_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      textAreaInput(ns("points"), "Existing facilities: name, x, y, weight",
                    loc_ex_single, rows = 8, width = "100%"),
      numericInput(ns("tol"), "Weiszfeld: stop when (x, y) moves less than", 0.0001, min = 0, step = 0.0001),
      numericInput(ns("max_iter"), "Weiszfeld: largest number of iterations", 200, min = 1, step = 1)
    ),
    mainPanel(
      verbatimTextOutput(ns("summary")),
      plotOutput(ns("plot"), height = "380px"),
      h4("Rectilinear: weighted median rule"),
      fluidRow(                                    # one under the other: side by side they did not fit
        column(12, h5("Sorted by x"), tableOutput(ns("med_x"))),
        column(12, h5("Sorted by y"), tableOutput(ns("med_y")))
      ),
      verbatimTextOutput(ns("med_text")),
      h4("Euclidean: Weiszfeld iterations from the gravity solution"),
      tableOutput(ns("iters")),
      h5("First iteration in detail"),
      tableOutput(ns("first"))
    )
  )
}

loc_single_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    pts <- reactive({
      p <- fac_read_points(input$points, "Existing facilities", c("x", "y", "w"))
      validate(need(all(p$w >= 0) && sum(p$w) > 0, "Weights must be zero or more, and not all zero."))
      p
    })
    
    med <- reactive({
      p <- pts()
      list(x = loc_median(p$x, p$w, p$name), y = loc_median(p$y, p$w, p$name))
    })
    
    wz <- reactive({
      validate(need(isTRUE(input$tol > 0), "Enter a stopping tolerance above 0."),
               need(isTRUE(input$max_iter >= 1), "Enter the largest number of iterations."))
      loc_weiszfeld(pts(), input$tol, round(input$max_iter))
    })
    
    rect_cost <- function(p, x, y) sum(p$w * (abs(x - p$x) + abs(y - p$y)))
    
    output$summary <- renderText({
      p <- pts(); m <- med(); r <- wz()
      paste0("Rectilinear minisum (median rule): (", fac_num(m$x$star), ", ", fac_num(m$y$star),
             "), total weighted rectilinear distance = ", fac_num(rect_cost(p, m$x$star, m$y$star)), "\n",
             "Gravity solution (start): (", fac_num(r$its$x[1], 3), ", ", fac_num(r$its$y[1], 3),
             "), weighted Euclidean distance = ", fac_num(r$its$Cost[1], 1), "\n",
             "Euclidean minisum (Weiszfeld, ", nrow(r$its) - 1, " iterations): (", fac_num(r$x, 3), ", ",
             fac_num(r$y, 3), "), weighted Euclidean distance = ", fac_num(r$cost, 1),
             if (nzchar(r$note)) paste0("\n", r$note))
    })
    
    output$plot <- renderPlot({
      p <- pts(); m <- med(); r <- wz()
      par(mar = c(4, 4, 1, 1))
      plot(p$x, p$y, pch = 21, bg = "#9ecae1", cex = 1 + 3 * sqrt(p$w / max(p$w)),
           xlim = range(p$x) + c(-1, 1), ylim = range(p$y) + c(-1, 1), xlab = "x", ylab = "y", asp = 1)
      text(p$x, p$y, p$name, pos = 3, cex = 0.8)
      graphics::lines(r$its$x, r$its$y, type = "o", pch = 20, cex = 0.6, col = "#ff7f0e")
      points(m$x$star, m$y$star, pch = 15, cex = 2, col = "#2ca02c")
      points(r$x, r$y, pch = 17, cex = 2, col = "#d62728")
      legend("bottomright", bty = "n",
             pch = c(21, 15, 17, 20), pt.bg = c("#9ecae1", NA, NA, NA),
             col = c("black", "#2ca02c", "#d62728", "#ff7f0e"),
             legend = c("Existing facilities (size = weight)", "Rectilinear optimum (median rule)",
                        "Euclidean optimum (Weiszfeld)", "Weiszfeld path from the gravity solution"))
    })
    
    med_table <- function(mm) {
      tab <- mm$table
      tab[[" "]] <- ""
      tab[[" "]][mm$k] <- "<- median"
      fac_show(tab)
    }
    output$med_x <- renderTable(med_table(med()$x), align = "l")
    output$med_y <- renderTable(med_table(med()$y), align = "l")
    
    output$med_text <- renderText({
      m <- med()
      line <- function(mm, axis) {
        txt <- paste0(axis, "* = ", fac_num(mm$star), " (cumulative weight ",
                      fac_num(mm$table[["Cumulative weight"]][mm$k]), " is the first to reach W/2 = ",
                      fac_num(mm$half), ")")
        if (mm$tie) txt <- paste0(txt, "\n  The cumulative weight equals W/2 exactly, so every ", axis,
                                  " between ", fac_num(mm$star), " and ", fac_num(mm$to), " is optimal.")
        txt
      }
      paste(line(m$x, "x"), line(m$y, "y"), sep = "\n")
    })
    
    output$iters <- renderTable(fac_show(wz()$its, 4), align = "r")
    
    output$first <- renderTable({
      f <- wz()$first; req(f)
      tot <- data.frame(Point = "Sum", a = NA, b = NA, w = NA, d = NA, "g = w / d" = sum(f[["g = w / d"]]),
                        "a x g" = sum(f[["a x g"]]), "b x g" = sum(f[["b x g"]]), check.names = FALSE)
      fac_show(rbind(f, tot), 3)
    }, align = "r")
  })
}
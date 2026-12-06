# =====================================================================
# FACILITY LAYOUT - PAIRWISE EXCHANGE (the CRAFT idea)
# Cost = sum of flow x rectilinear distance between centroids.
# Every pair of departments is tried by swapping their centroids; the
# best exchange is applied; repeat until no exchange lowers the cost.
# Book example: Example 10.4 (initial cost 3,050; A-C predicted 2,715).
# =====================================================================

lay_ex_centroids <- paste(
  "Department,x,y",
  "A,30,35",
  "B,80,35",
  "C,20,10",
  "D,70,10", sep = "\n")

lay_ex_flows <- paste(
  "From/To,A,B,C,D",
  "A,-,2,7,4",
  "B,3,-,5,5",
  "C,6,7,-,3",
  "D,8,2,3,-", sep = "\n")

lay_distances <- function(xy) {
  abs(outer(xy[, 1], xy[, 1], "-")) + abs(outer(xy[, 2], xy[, 2], "-"))
}

lay_layout_cost <- function(Fl, xy, u) sum(Fl * lay_distances(xy)) * u

lay_exchange <- function(Fl, xy, u, max_iter = 50) {
  pairs <- utils::combn(nrow(xy), 2)
  cur <- lay_layout_cost(Fl, xy, u)
  iterations <- list()
  for (it in seq_len(max_iter)) {
    cand <- apply(pairs, 2, function(p) {
      z <- xy; z[p, ] <- xy[rev(p), ]
      lay_layout_cost(Fl, z, u)
    })
    best <- which.min(cand)
    improve <- cand[best] < cur - 1e-9
    iterations[[it]] <- list(names = paste(rownames(xy)[pairs[1, ]], "-", rownames(xy)[pairs[2, ]]),
                             cost = cand, before = cur, best = best, improve = improve)
    if (!improve) break
    p <- pairs[, best]
    xy[p, ] <- xy[rev(p), ]
    cur <- cand[best]
  }
  list(iterations = iterations, xy = xy, cost = cur)
}

lay_exchange_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      textAreaInput(ns("centroids"), "Centroid (x, y) of each department",
                    lay_ex_centroids, rows = 6, width = "100%"),
      textAreaInput(ns("flows"), "Flows between the departments (row = from, column = to)",
                    lay_ex_flows, rows = 6, width = "100%"),
      numericInput(ns("unit"), "Cost to move one load one unit of distance", 1, min = 0),
      helpText("The departments must be in the same order in both tables.",
               "Distance = rectilinear distance between the centroids.")
    ),
    mainPanel(
      verbatimTextOutput(ns("summary")),
      h4("Flow x distance of the initial layout"),
      uiOutput(ns("initial")),
      h4("Exchanges tried in every iteration"),
      uiOutput(ns("iterations")),
      h4("Final layout"),
      tableOutput(ns("final"))
    )
  )
}

lay_exchange_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    data <- reactive({
      pts <- fac_read_points(input$centroids, "Centroids", c("x", "y"))
      Fl <- fac_read_matrix(input$flows, "Flows")$x
      validate(need(nrow(pts) >= 2, "Enter at least two departments."),
               need(nrow(Fl) == nrow(pts), "The flow table needs one row and one column per department."),
               need(isTRUE(input$unit > 0), "Enter a cost per unit distance above 0."))
      xy <- cbind(x = pts$x, y = pts$y)
      rownames(xy) <- pts$name
      dimnames(Fl) <- list(pts$name, pts$name)
      list(xy = xy, Fl = Fl)
    })
    
    res <- reactive({
      d <- data()
      lay_exchange(d$Fl, d$xy, input$unit)
    })
    
    output$summary <- renderText({
      d <- data(); r <- res()
      start <- lay_layout_cost(d$Fl, d$xy, input$unit)
      applied <- Filter(function(it) it$improve, r$iterations)
      steps <- vapply(seq_along(applied), function(i) {
        it <- applied[[i]]
        paste0("  Iteration ", i, ": exchange ", it$names[it$best], "  ",
               fac_num(it$before), " -> ", fac_num(it$cost[it$best]))
      }, "")
      paste(c(paste0("Initial cost: ", fac_num(start)),
              steps,
              paste0("Final cost: ", fac_num(r$cost), "  (", fac_num(100 * (start - r$cost) / start, 1),
                     " % lower). No exchange lowers the cost any more: a local optimum.")),
            collapse = "\n")
    })
    
    output$initial <- renderUI({
      d <- data()
      m <- fac_with_totals(d$Fl * lay_distances(d$xy) * input$unit)
      cells <- fac_num(m)
      n <- nrow(d$Fl)
      cells[cbind(seq_len(n), seq_len(n))] <- "-"
      fac_html_table(cells, corner = "From / To")
    })
    
    output$iterations <- renderUI({
      r <- res()
      blocks <- lapply(seq_along(r$iterations), function(i) {
        it <- r$iterations[[i]]
        cells <- cbind("Cost after exchange" = fac_num(it$cost),
                       "Change" = fac_num(it$cost - it$before))
        rownames(cells) <- it$names
        styles <- matrix("", nrow(cells), 2)
        if (it$improve) styles[it$best, ] <- FAC_BEST
        note <- if (it$improve) paste0("Best: exchange ", it$names[it$best], " (",
                                       fac_num(it$before), " -> ", fac_num(it$cost[it$best]), ")")
        else "No exchange lowers the cost -> stop."
        tagList(h5(paste0("Iteration ", i, " (current cost ", fac_num(it$before), ")")),
                fac_html_table(cells, styles, "Exchange"), p(note))
      })
      do.call(tagList, blocks)
    })
    
    output$final <- renderTable({
      d <- data(); r <- res()
      fac_show(data.frame(Department = rownames(r$xy), "Initial x" = d$xy[, 1], "Initial y" = d$xy[, 2],
                          "Final x" = r$xy[, 1], "Final y" = r$xy[, 2], check.names = FALSE))
    }, align = "l")
  })
}
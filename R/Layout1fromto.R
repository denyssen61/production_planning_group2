# =====================================================================
# FACILITY LAYOUT - FROM-TO CHART
# Cost of each cell = trips x distance x cost per unit distance.
# Book example: Example 10.2 (six work centres, $0.20 per foot).
# =====================================================================

lay_ex_trips <- paste(
  "From/To,Saws,Milling,Punch press,Drills,Lathes,Sanders",
  "Saws,-,43,26,14,40,",
  "Milling,,-,75,60,,23",
  "Punch press,,,-,,45,16",
  "Drills,,22,,-,28,",
  "Lathes,,45,,30,-,60",
  "Sanders,,12,,,,-", sep = "\n")

lay_ex_dist <- paste(
  "From/To,Saws,Milling,Punch press,Drills,Lathes,Sanders",
  "Saws,-,18,40,30,65,24",
  "Milling,18,-,38,75,16,30",
  "Punch press,40,38,-,22,38,12",
  "Drills,30,75,22,-,50,46",
  "Lathes,65,16,38,50,-,60",
  "Sanders,24,30,12,46,60,-", sep = "\n")

lay_fromto_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      textAreaInput(ns("trips"), "Trips per period (row = from, column = to)",
                    lay_ex_trips, rows = 8, width = "100%"),
      textAreaInput(ns("dist"), "Distances between the departments (same order)",
                    lay_ex_dist, rows = 8, width = "100%"),
      numericInput(ns("unit"), "Cost per unit distance", 0.20, min = 0, step = 0.01),
      numericInput(ns("top"), "Number of largest cells to highlight", 3, min = 0, step = 1),
      helpText("First line = department names. Use - or leave a cell empty when there are no trips.")
    ),
    mainPanel(
      verbatimTextOutput(ns("summary")),
      h4("Materials handling cost (trips x distance x cost per unit distance)"),
      uiOutput(ns("cost")),
      h4("Trips"),
      uiOutput(ns("trips_table")),
      h4("Distances"),
      uiOutput(ns("dist_table"))
    )
  )
}

lay_fromto_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    res <- reactive({
      tr <- fac_read_matrix(input$trips, "Trips")$x
      di <- fac_read_matrix(input$dist, "Distances")$x
      validate(need(all(dim(tr) == dim(di)), "Trips and distances need the same departments."),
               need(isTRUE(input$unit >= 0), "Enter the cost per unit distance."))
      dimnames(di) <- dimnames(tr)
      cost <- tr * di * input$unit
      k <- min(max(0, floor(fac0(input$top))), sum(cost > 0))
      top <- if (k > 0) order(cost, decreasing = TRUE)[seq_len(k)] else integer(0)
      list(trips = tr, dist = di, cost = cost, top = top)
    })
    
    # "-" on the diagonal, nothing where there are no trips
    cells_of <- function(m, n_dept, blank = NULL) {
      cells <- fac_num(m)
      if (!is.null(blank)) {
        part <- cells[seq_len(n_dept), seq_len(n_dept)]
        part[blank] <- ""
        cells[seq_len(n_dept), seq_len(n_dept)] <- part
      }
      cells[cbind(seq_len(n_dept), seq_len(n_dept))] <- "-"
      cells
    }
    
    output$summary <- renderText({
      r <- res()
      lines <- vapply(seq_along(r$top), function(i) {
        ij <- arrayInd(r$top[i], dim(r$cost))
        paste0("  ", i, ". ", rownames(r$cost)[ij[1]], " -> ", colnames(r$cost)[ij[2]], ": ",
               fac_num(r$cost[ij]), "  (", fac_num(r$trips[ij]), " trips x ",
               fac_num(r$dist[ij]), " distance x ", input$unit, ")")
      }, "")
      paste(c(paste0("Total materials handling cost: ", fac_num(sum(r$cost))),
              if (length(lines)) c("", "Largest cells (move these pairs closer):", lines)),
            collapse = "\n")
    })
    
    output$cost <- renderUI({
      r <- res()
      full <- fac_with_totals(r$cost)
      cells <- cells_of(full, nrow(r$cost), blank = r$trips == 0)
      styles <- matrix("", nrow(full), ncol(full))
      if (length(r$top)) styles[arrayInd(r$top, dim(r$cost))] <- FAC_BEST
      styles[nrow(full), ] <- "font-weight:bold;"
      styles[, ncol(full)] <- "font-weight:bold;"
      fac_html_table(cells, styles, "From / To")
    })
    
    output$trips_table <- renderUI({
      r <- res()
      fac_html_table(cells_of(r$trips, nrow(r$trips), blank = r$trips == 0), corner = "From / To")
    })
    
    output$dist_table <- renderUI({
      r <- res()
      fac_html_table(cells_of(r$dist, nrow(r$dist)), corner = "From / To")
    })
  })
}
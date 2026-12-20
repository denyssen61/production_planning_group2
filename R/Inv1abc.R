# =====================================================================
# INVENTORY PLANNING - ABC ANALYSIS
# Annual $ volume = annual demand x unit cost. Items are sorted from the
# largest $ volume down. Class A: cumulative % up to the A limit,
# class B: up to the B limit, class C: the rest.
# =====================================================================

inv_abc <- function(items, limA, limB) {
  d <- items[, c("item", "demand", "unit_cost")]
  d$volume <- d$demand * d$unit_cost
  d <- d[order(-d$volume), , drop = FALSE]
  total <- sum(d$volume)
  d$pct    <- 100 * d$volume / total
  d$cum    <- cumsum(d$pct)
  d$cum_items <- 100 * seq_len(nrow(d)) / nrow(d)
  d$class  <- ifelse(d$cum <= limA + 1e-9, "A", ifelse(d$cum <= limB + 1e-9, "B", "C"))
  rownames(d) <- NULL
  d
}

INV_ABC_COLS <- c(A = "#d62728", B = "#ff7f0e", C = "#1f77b4")

inv_abc_plot <- function(d, limA, limB) {
  par(mar = c(7, 5, 3, 5))
  bp <- barplot(d$pct, names.arg = d$item, las = 2, col = INV_ABC_COLS[d$class],
                ylim = c(0, 100), ylab = "% of annual $ volume",
                main = "Pareto chart of the annual $ volume")
  graphics::lines(bp, d$cum, type = "b", pch = 16, lwd = 2)
  abline(h = c(limA, limB), lty = 2, col = "grey40")
  axis(4, at = seq(0, 100, 20), labels = paste0(seq(0, 100, 20), "%"))
  mtext("Cumulative %", side = 4, line = 3)
  legend("right", bty = "n", fill = INV_ABC_COLS, legend = paste("Class", names(INV_ABC_COLS)))
}

inv_abc_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      helpText("The item list comes from the 'Item data' tab (upload your own file there)."),
      numericInput(ns("limA"), "Class A: cumulative % of $ volume up to", 80, min = 0, max = 100),
      numericInput(ns("limB"), "Class B: cumulative % of $ volume up to", 95, min = 0, max = 100),
      helpText("An item is in class A if the cumulative % (this item included) is at most the A limit,",
               "in class B if it is at most the B limit, otherwise in class C."),
      inv_download_ui(ns, "dl", "Download the ABC table")
    ),
    mainPanel(
      uiOutput(ns("check")),
      uiOutput(ns("summary")),
      plotOutput(ns("pareto"), height = "420px"),
      h4("Classes"),
      tableOutput(ns("classes")),
      h4("Items sorted by annual $ volume"),
      tableOutput(ns("table"))
    )
  )
}

inv_abc_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {
    res <- reactive({
      limA <- inv_val(input$limA); limB <- inv_val(input$limB)
      inv_check(list("Class A limit" = limA, "Class B limit" = limB))
      validate(need(limA < limB && limB <= 100,
                    "The class limits must satisfy: A limit < B limit <= 100."))
      items <- data$items()
      validate(need(sum(items$demand * items$unit_cost) > 0, "The total $ volume is 0."))
      inv_abc(items, limA, limB)
    })
    ok <- inv_guard(res, output)


    out_table <- reactive({
      d <- ok()
      data.frame(Rank = seq_len(nrow(d)), Item = d$item, "Annual demand" = d$demand,
                 "Unit cost" = d$unit_cost, "Annual $ volume" = round(d$volume, 2),
                 "% of $ volume" = round(d$pct, 2), "Cumulative %" = round(d$cum, 2),
                 "Cumulative % of items" = round(d$cum_items, 2), Class = d$class,
                 check.names = FALSE)
    })

    output$summary <- renderUI({
      d <- ok(); nA <- sum(d$class == "A")
      inv_summary_box(paste0(
        nA, " of ", nrow(d), " items (", inv_num(100 * nA / nrow(d), 0), "%) are class A and make ",
        inv_num(sum(d$pct[d$class == "A"]), 1), "% of the annual $ volume of ",
        inv_money(sum(d$volume)), "; watch these items most closely."))
    })
    output$pareto <- renderPlot(inv_abc_plot(ok(), input$limA, input$limB))
    output$classes <- renderTable({
      d <- ok()
      cl <- c("A", "B", "C")
      data.frame(Class = cl,
                 Items = sapply(cl, function(k) sum(d$class == k)),
                 "% of items" = inv_num(sapply(cl, function(k) 100 * mean(d$class == k)), 1),
                 "Annual $ volume" = inv_money(sapply(cl, function(k) sum(d$volume[d$class == k]))),
                 "% of $ volume" = inv_num(sapply(cl, function(k) sum(d$pct[d$class == k])), 1),
                 check.names = FALSE)
    }, align = "r")
    output$table <- renderTable(inv_show(out_table()), align = "r")
    inv_download_server(output, "dl", "abc_analysis", out_table)
  })
}

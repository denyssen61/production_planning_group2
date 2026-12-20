# =====================================================================
# AGGREGATE PLANNING - DATA AND COSTS TAB
# Upload (Excel / csv) or a book example, costs, plant data, K.
# =====================================================================

# ---- 7a) Data and costs ---------------------------------------------
ap_setup_ui <- function(id) {
  ns <- NS(id); ex <- ap_examples[[1]]
  sidebarLayout(
    sidebarPanel(
      h4("1. Demand data"),
      fileInput(ns("file"), "Upload Excel or csv (columns: period, demand, working days)",
                accept = c(".csv", ".xlsx", ".xls")),
      selectInput(ns("example"), "...or load a book example", choices = names(ap_examples)),
      actionButton(ns("load_example"), "Load example"),
      br(), br(),
      textAreaInput(ns("names"), "Period names (comma separated, you can edit them)",
                    paste(ex$period, collapse = ", "), rows = 2),
      h4("2. Costs"),
      numericInput(ns("cH"), "Hiring cost per worker (c_H)", ex$cH, min = 0),
      numericInput(ns("cF"), "Firing cost per worker (c_F)", ex$cF, min = 0),
      numericInput(ns("cI"), "Holding cost per unit per period (c_I)", ex$cI, min = 0),
      numericInput(ns("cR"), "Regular time cost (c_R)", ex$cR, min = 0),
      radioButtons(ns("rmode"), "Regular time cost is",
                   c("per unit produced" = "unit", "per worker per day (payroll)" = "wd"),
                   selected = ex$rmode),
      numericInput(ns("cO"), "Overtime cost per unit (full cost of one overtime unit)", ex$cO, min = 0),
      numericInput(ns("cS"), "Subcontracting cost per unit (c_S)", ex$cS, min = 0),
      h4("3. Plant data"),
      numericInput(ns("W0"), "Starting workforce W_0", ex$W0, min = 0, step = 1),
      numericInput(ns("I0"), "Starting inventory I_0", ex$I0, min = 0),
      numericInput(ns("IT"), "Required ending inventory I_T", ex$IT, min = 0),
      h4("4. Productivity K (units per worker per day)"),
      radioButtons(ns("kmode"), NULL,
                   c("Enter K directly" = "direct", "Compute K from past data" = "past"),
                   selected = ex$kmode),
      conditionalPanel(
        condition = "input.kmode == 'direct'", ns = ns,
        numericInput(ns("K"), "K", ex$K, min = 0)
      ),
      conditionalPanel(
        condition = "input.kmode == 'past'", ns = ns,
        numericInput(ns("units"), "Units produced", ex$units, min = 0),
        numericInput(ns("workers"), "Number of workers", ex$workers, min = 0),
        numericInput(ns("kdays"), "Working days", ex$kdays, min = 0)
      ),
      downloadButton(ns("template"), "Download the data as csv (template)"),
      downloadButton(ns("template_xlsx"), "Download the data as Excel (template)")
    ),
    mainPanel(
      h4("Productivity"),
      verbatimTextOutput(ns("k_text")),
      h4("Demand and net demand"),
      helpText("Net demand: I_0 is subtracted from the first period and I_T is added to the last one."),
      tableOutput(ns("data_table")),
      plotOutput(ns("demand_plot"), height = "300px")
    )
  )
}

ap_setup_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    rv <- reactiveValues(data = NULL, extra = NULL, version = 0)

    observeEvent(input$load_example, {
      ex <- ap_examples[[input$example]]
      rv$data <- data.frame(period = ex$period, demand = ex$demand, days = ex$days,
                            stringsAsFactors = FALSE)
      rv$extra <- ex$tr
      rv$version <- rv$version + 1
      updateTextAreaInput(session, "names", value = paste(ex$period, collapse = ", "))
      for (nm in c("cH", "cF", "cI", "cR", "cO", "cS", "W0", "I0", "IT",
                   "K", "units", "workers", "kdays"))
        updateNumericInput(session, nm, value = ex[[nm]])
      updateRadioButtons(session, "rmode", selected = ex$rmode)
      updateRadioButtons(session, "kmode", selected = ex$kmode)
    }, ignoreNULL = FALSE)                  # also runs once at start

    observeEvent(input$file, {
      f <- input$file
      ext <- tolower(tools::file_ext(f$name))
      if (ext %in% c("xlsx", "xls") && !requireNamespace("readxl", quietly = TRUE)) {
        showNotification("Install the readxl package to read Excel files.", type = "error")
        return()
      }
      df <- tryCatch(
        if (ext %in% c("xlsx", "xls")) as.data.frame(readxl::read_excel(f$datapath))
        else utils::read.csv(f$datapath, check.names = FALSE, stringsAsFactors = FALSE),
        error = function(e) NULL)
      if (is.null(df) || ncol(df) < 3) {
        showNotification("The file needs three columns: period, demand, working days.", type = "error")
        return()
      }
      low <- tolower(names(df))
      pick <- function(pattern, default) {
        i <- grep(pattern, low)[1]
        if (is.na(i)) default else i
      }
      dat <- data.frame(period = as.character(df[[pick("period|month|name", 1)]]),
                        demand = suppressWarnings(as.numeric(df[[pick("demand|forecast", 2)]])),
                        days   = suppressWarnings(as.numeric(df[[pick("day", 3)]])),
                        stringsAsFactors = FALSE)
      dat <- dat[!(is.na(dat$demand) & is.na(dat$days)), , drop = FALSE]
      if (nrow(dat) == 0 || anyNA(dat$demand) || anyNA(dat$days)) {
        showNotification("Demand and working days must be numbers in every row.", type = "error")
        return()
      }
      rv$data <- dat
      rv$extra <- NULL
      rv$version <- rv$version + 1
      updateTextAreaInput(session, "names", value = paste(dat$period, collapse = ", "))
    })

    period_names <- reactive({
      d <- rv$data; req(d)
      txt <- if (is.null(input$names)) "" else input$names
      x <- trimws(strsplit(txt, ",")[[1]])
      if (length(x) == nrow(d) && all(nzchar(x))) x else d$period
    })

    K <- reactive({
      if (identical(input$kmode, "past")) {
        validate(need(isTRUE(input$units > 0 && input$workers > 0 && input$kdays > 0),
                      "Enter units produced, workers and days (all above 0) to compute K."))
        input$units / (input$workers * input$kdays)
      } else {
        validate(need(isTRUE(input$K > 0), "Enter a productivity K above 0."))
        input$K
      }
    })

    prob <- reactive({
      d <- rv$data; req(d)
      validate(need(all(d$days > 0), "Working days must be above 0 in every period."))
      p <- list(names = period_names(), D = d$demand, n = d$days, K = K(),
                W0 = ap_num0(input$W0), I0 = ap_num0(input$I0), IT = ap_num0(input$IT),
                cost = list(H = ap_num0(input$cH), F = ap_num0(input$cF), I = ap_num0(input$cI),
                            R = ap_num0(input$cR), rmode = input$rmode,
                            O = ap_num0(input$cO), S = ap_num0(input$cS), U = 0))
      p$Dn <- ap_net_demand(p$D, p$I0, p$IT)
      p
    })

    output$k_text <- renderText({
      k <- K()
      if (identical(input$kmode, "past"))
        paste0("K = units / (workers x days) = ", input$units, " / (", input$workers, " x ",
               input$kdays, ") = ", formatC(k, format = "f", digits = 5))
      else paste0("K = ", k)
    })

    output$data_table <- renderTable({
      p <- prob()
      ap_show(data.frame(Period = p$names, Days = p$n, Demand = p$D, "Net demand" = p$Dn,
                         "Cum. net demand" = cumsum(p$Dn), "Cum. days" = cumsum(p$n),
                         check.names = FALSE))
    }, align = "r")

    output$demand_plot <- renderPlot({
      p <- prob()
      par(mar = c(6, 5, 2, 1))
      barplot(rbind(p$D, p$Dn), beside = TRUE, names.arg = p$names, las = 2,
              col = c("grey70", "#1f77b4"), ylab = "Units",
              legend.text = c("Demand", "Net demand"), args.legend = list(bty = "n"))
    })

    output$template <- downloadHandler(
      filename = function() "aggregate_planning_data.csv",
      content = function(file) {
        p <- prob()
        utils::write.csv(data.frame(Period = p$names, Demand = p$D, Days = p$n),
                         file, row.names = FALSE)
      })
    output$template_xlsx <- downloadHandler(
      filename = function() "aggregate_planning_data.xlsx",
      content = function(file) {
        p <- prob()
        writexl::write_xlsx(data.frame(Period = p$names, Demand = p$D, Days = p$n), file)
      })

    list(prob = prob, example = reactive({ rv$version; rv$extra }))
  })
}

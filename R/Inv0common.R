# =====================================================================
# INVENTORY PLANNING - COMMON PARTS
# Number formatting, time units, holding cost, input checks, downloads,
# the example item list and the "Item data" tab (upload Excel / csv).
# Used by every Inv* file, so it is loaded first (files load in A-Z order).
# =====================================================================

# ---------------------------------------------------------------------
# 1) SMALL HELPERS
# ---------------------------------------------------------------------
# NA / NULL safe number (NA when the input is empty, so the checks can catch it)
inv_val <- function(x) if (is.null(x) || length(x) == 0) NA_real_ else as.numeric(x)

# Round up to whole units (1e-9: 400.0000000001 stays 400)
inv_up <- function(x) ceiling(x - 1e-9)

# Numbers: no decimals for whole numbers, thousands separated by commas
inv_num <- function(x, digits = 2) {
  out <- formatC(x, format = "f", digits = digits, big.mark = ",")
  whole <- is.finite(x) & abs(x - round(x)) < 1e-9
  out[whole] <- formatC(round(x[whole]), format = "d", big.mark = ",")
  out[!is.finite(x)] <- ""
  out
}
# Up to 4 decimals without trailing zeros (0.3000 -> 0.30, 0.0580 -> 0.058, 14.0000 -> 14)
inv_num4 <- function(x) {
  out <- inv_num(x, 4)
  out <- sub("(\\.[0-9]*[1-9])0+$", "\\1", out)    # 0.0580 -> 0.058
  out <- sub("\\.0+$", "", out)                    # 14.0000 -> 14
  sub("(\\.[0-9])$", "\\10", out)                 # 0.3 -> 0.30
}
inv_money <- function(x) paste0("$", formatC(x, format = "f", digits = 2, big.mark = ","))

inv_show <- function(df, digits = 2) {
  for (j in seq_along(df)) if (is.numeric(df[[j]])) df[[j]] <- inv_num(df[[j]], digits)
  df
}

# One clear sentence about the policy, shown in a box above the results
inv_summary_box <- function(txt) {
  div(style = "background:#eef5fb;border-left:5px solid #1f77b4;padding:10px 14px;margin:8px 0 14px 0;font-size:16px;",
      txt)
}

# Checks: stop with a clear message when a value is missing or negative
inv_check <- function(vals, positive = character(0)) {
  for (nm in names(vals)) {
    v <- vals[[nm]]
    validate(need(length(v) == 1 && !is.na(v), paste0("Enter a value for: ", nm, ".")))
    validate(need(v >= 0, paste0(nm, " cannot be negative.")))
    if (nm %in% positive) validate(need(v > 0, paste0(nm, " must be above 0.")))
  }
}


# Show an input problem ONCE, in a red box (output "check"), and keep the
# other outputs empty: they use the returned reactive, which stops quietly.
inv_guard <- function(res, output) {
  output$check <- renderUI({
    msg <- tryCatch({ res(); "" }, error = function(e) conditionMessage(e))
    if (nzchar(msg)) div(class = "alert alert-danger", style = "font-size:15px;", strong("Check the inputs: "), msg)
  })
  reactive({
    r <- tryCatch(res(), error = function(e) NULL)
    req(r)
    r
  })
}

# ---------------------------------------------------------------------
# 2) TIME UNITS
#    Every calculation is done per YEAR. Demand, lead time and production
#    rate are converted with the number of periods in one year.
# ---------------------------------------------------------------------
INV_UNITS <- c("day", "week", "month", "year")

inv_per_year <- function(unit, days, weeks) {
  switch(unit, day = days, week = weeks, month = 12, year = 1)
}

# UI block: time units of the inputs and the working calendar
inv_units_ui <- function(ns, demand_unit = "year", lead_unit = "week", show_unit = "week",
                         lead = TRUE) {
  tagList(
    h4("Time units"),
    selectInput(ns("d_unit"), "Demand (and production rate) is given per", INV_UNITS, demand_unit),
    if (lead) selectInput(ns("l_unit"), "Lead time is given in", INV_UNITS, lead_unit),
    selectInput(ns("s_unit"), "Show times in", INV_UNITS, show_unit),
    numericInput(ns("days"), "Working days per year", 250, min = 1),
    numericInput(ns("weeks"), "Weeks per year", 52, min = 1)
  )
}

# Periods per year for the unit chosen in an input (d_unit, l_unit or s_unit)
inv_py <- function(input, which) {
  inv_check(list("Working days per year" = inv_val(input$days),
                 "Weeks per year" = inv_val(input$weeks)),
            positive = c("Working days per year", "Weeks per year"))
  inv_per_year(input[[which]], input$days, input$weeks)
}


# ---------------------------------------------------------------------
# 3) HOLDING COST: h directly, or h = I x c
#    h is per unit per YEAR, I is the annual interest rate.
# ---------------------------------------------------------------------
inv_holding_ui <- function(ns, mode = "Ic", h = 1, I = 0.25) {
  tagList(
    radioButtons(ns("h_mode"), "Holding cost",
                 c("Enter h (per unit per year)" = "h",
                   "Interest rate I x unit cost c" = "Ic"), selected = mode),
    conditionalPanel(condition = "input.h_mode == 'h'", ns = ns,
                     numericInput(ns("h"), "h ($ per unit per year)", h, min = 0)),
    conditionalPanel(condition = "input.h_mode == 'Ic'", ns = ns,
                     numericInput(ns("I"), "I (annual interest rate, 0.25 = 25%)", I, min = 0))
  )
}

inv_holding <- function(input, c) {
  if (identical(input$h_mode, "h")) {
    h <- inv_val(input$h)
    inv_check(list("Holding cost h" = h), positive = "Holding cost h")
    h
  } else {
    I <- inv_val(input$I)
    inv_check(list("Interest rate I" = I, "Unit cost c" = c),
              positive = c("Interest rate I", "Unit cost c"))
    I * c
  }
}

inv_holding_text <- function(input, c, h) {
  if (identical(input$h_mode, "h")) paste0("h = ", inv_num(h, 4))
  else paste0("h = I x c = ", inv_num(input$I, 4), " x ", inv_num(c, 4), " = ", inv_num(h, 4))
}


# ---------------------------------------------------------------------
# 4) FILES: read an Excel / csv upload, download a table as csv or Excel
# ---------------------------------------------------------------------
inv_read_file <- function(path, name) {
  ext <- tolower(tools::file_ext(name))
  if (ext %in% c("xlsx", "xls")) {
    validate(need(requireNamespace("readxl", quietly = TRUE),
                  "Install the readxl package to read Excel files."))
    df <- tryCatch(as.data.frame(readxl::read_excel(path)), error = function(e) NULL)
  } else {
    df <- tryCatch(utils::read.csv(path, check.names = FALSE, stringsAsFactors = FALSE,
                                   strip.white = TRUE),
                   error = function(e) NULL)
    # csv files saved by a Turkish / European Excel use ";" and decimal commas
    if (!is.null(df) && ncol(df) == 1)
      df <- tryCatch(utils::read.csv2(path, check.names = FALSE, stringsAsFactors = FALSE,
                                      strip.white = TRUE),
                     error = function(e) NULL)
  }
  validate(need(!is.null(df) && nrow(df) > 0, "Could not read the file. Use .csv, .xlsx or .xls."))
  df
}

# Column whose name matches a pattern (NA when there is none)
inv_col <- function(df, pattern) {
  i <- grep(pattern, tolower(names(df)))[1]
  if (is.na(i)) NULL else df[[i]]
}

# Download buttons: csv and Excel (.xlsx, written with the writexl package)
inv_download_ui <- function(ns, id, label) {
  tagList(
    downloadButton(ns(paste0(id, "_csv")), paste(label, "(csv)")),
    downloadButton(ns(paste0(id, "_xlsx")), paste(label, "(Excel)"))
  )
}

inv_write_xlsx <- function(df, file) {
  if (!requireNamespace("writexl", quietly = TRUE))
    stop("Install the writexl package to download Excel files: install.packages(\"writexl\")")
  writexl::write_xlsx(df, file)
}

inv_download_server <- function(output, id, file_stem, table_fun) {
  output[[paste0(id, "_csv")]] <- downloadHandler(
    filename = function() paste0(file_stem, ".csv"),
    content  = function(file) utils::write.csv(table_fun(), file, row.names = FALSE)
  )
  output[[paste0(id, "_xlsx")]] <- downloadHandler(
    filename = function() paste0(file_stem, ".xlsx"),
    content  = function(file) inv_write_xlsx(table_fun(), file)
  )
}


# ---------------------------------------------------------------------
# 5) ITEM DATA (shared by ABC, EOQ and EPQ)
#    Required columns: item, annual demand, unit cost.
#    Optional columns: setup / order cost K, lead time, production rate P (per year).
# ---------------------------------------------------------------------
inv_example_items <- data.frame(
  item        = sprintf("P%02d", 1:10),
  demand      = c(3200, 1500, 2400, 900, 4000, 650, 1800, 300, 1200, 500),
  unit_cost   = c(45, 60, 12, 25, 4, 18, 3.5, 22, 2, 6),
  setup_cost  = c(80, 100, 50, 60, 30, 40, 25, 40, 20, 25),
  lead_time   = c(2, 3, 1, 2, 1, 2, 1, 4, 1, 2),
  production_rate = c(16000, NA, 12000, NA, 20000, NA, NA, NA, 9000, NA),
  stringsAsFactors = FALSE
)

# Read the uploaded table into the standard columns
inv_items_from_df <- function(df) {
  item   <- inv_col(df, "item|code|sku|name|part")
  demand <- inv_col(df, "demand")
  cost   <- inv_col(df, "unit.?cost|cost|price")
  validate(need(!is.null(demand) && !is.null(cost),
                "The file needs the columns: item code, annual demand, unit cost."))
  if (is.null(item)) item <- paste0("Item ", seq_len(nrow(df)))
  num <- function(x) if (is.null(x)) rep(NA_real_, nrow(df)) else
    suppressWarnings(as.numeric(gsub(",", ".", as.character(x))))
  out <- data.frame(item = as.character(item), demand = num(demand), unit_cost = num(cost),
                    setup_cost = num(inv_col(df, "setup|order.?cost|ordering|^k$")),
                    lead_time = num(inv_col(df, "lead")),
                    production_rate = num(inv_col(df, "production|rate|^p$")),
                    stringsAsFactors = FALSE)
  out <- out[!(is.na(out$demand) & is.na(out$unit_cost)), , drop = FALSE]
  validate(need(nrow(out) > 0, "The file has no item rows."))
  validate(need(!anyNA(out$demand) && !anyNA(out$unit_cost),
                "Annual demand and unit cost must be numbers in every row."))
  validate(need(all(out$demand >= 0) && all(out$unit_cost >= 0),
                "Annual demand and unit cost cannot be negative."))
  validate(need(!anyDuplicated(out$item), "Every item code must be different."))
  out
}

inv_data_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      fileInput(ns("file"), "Upload the item list (Excel or csv)", accept = c(".csv", ".xlsx", ".xls")),
      actionButton(ns("example"), "Use the example item list"),
      hr(),
      selectInput(ns("lead_unit"), "Lead time column is in", INV_UNITS, "week"),
      helpText("Columns: item code, annual demand, unit cost.",
               "Optional: setup cost (K, $ per order), lead time, production rate (units per year).",
               "One item per row, the first row holds the column names."),
      downloadButton(ns("template"), "Download a template (csv)"),
      downloadButton(ns("template_xlsx"), "Download a template (Excel)")
    ),
    mainPanel(
      h4(textOutput(ns("source"))),
      tableOutput(ns("table"))
    )
  )
}

inv_data_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    rv <- reactiveValues(df = inv_example_items, source = "Example item list")
    observeEvent(input$example, { rv$df <- inv_example_items; rv$source <- "Example item list" })
    observeEvent(input$file, {
      rv$df <- inv_read_file(input$file$datapath, input$file$name)
      rv$source <- paste("Uploaded file:", input$file$name)
    })

    items <- reactive(inv_items_from_df(rv$df))

    output$source <- renderText(paste0(rv$source, " (", nrow(items()), " items)"))
    output$table <- renderTable({
      d <- items()
      names(d) <- c("Item", "Annual demand", "Unit cost", "Setup cost K",
                    paste0("Lead time (", input$lead_unit, "s)"), "Production rate (per year)")
      inv_show(d)
    }, align = "r")
    output$template <- downloadHandler(
      filename = function() "inventory_items_template.csv",
      content = function(file) utils::write.csv(inv_example_items, file, row.names = FALSE, na = "")
    )
    output$template_xlsx <- downloadHandler(
      filename = function() "inventory_items_template.xlsx",
      content = function(file) inv_write_xlsx(inv_example_items, file)
    )

    list(items = items, lead_unit = reactive(input$lead_unit))
  })
}

# "Fill from the item list" for the single-item modules
inv_pick_ui <- function(ns) {
  tagList(selectInput(ns("pick"), "Fill the inputs from the item list", "(manual input)"),
          helpText("Pick an item, or type the values yourself."))
}

inv_pick_server <- function(session, input, data, fill) {
  observe({
    ch <- c("(manual input)", tryCatch(data$items()$item, error = function(e) character(0)))
    updateSelectInput(session, "pick", choices = ch,
                      selected = if (isolate(input$pick) %in% ch) isolate(input$pick) else ch[1])
  })
  observeEvent(input$pick, {
    if (is.null(input$pick) || input$pick == "(manual input)") return()
    it <- data$items()
    fill(it[it$item == input$pick, , drop = FALSE], data$lead_unit())
  }, ignoreInit = TRUE)
}


bj_fit <- function(d, p, dd, q, include_mean = TRUE, N = 0) {
  seas <- if (N >= 2) list(order = c(0, 1, 0), period = N)
  else list(order = c(0, 0, 0), period = NA)
  tryCatch(
    suppressWarnings(stats::arima(d, order = c(p, dd, q), seasonal = seas,
                                  include.mean = include_mean && dd == 0 && N < 2,
                                  method = "CSS-ML")),
    error = function(e) NULL)
}

# First period with a real one-step forecast. With d differences and a seasonal
# difference of length N, the first d + N "forecasts" are only the data copied
# back (error ~ 0), so they must not count in MAD, MSE and MAPE.
bj_first <- function(dd, N) dd + (if (N >= 2) N else 0) + 1

bj_orders <- function(type, pmax, dmax, qmax) {
  g <- switch(type,
              AR    = expand.grid(p = 1:pmax, d = 0, q = 0),
              MA    = expand.grid(p = 0, d = 0, q = 1:qmax),
              ARMA  = expand.grid(p = 1:pmax, d = 0, q = 1:qmax),
              ARIMA = expand.grid(p = 0:pmax, d = 1:dmax, q = 0:qmax))
  g
}

# Orders are compared by the course error measures (MAD, MSE, MAPE) of the
# in-sample one-step forecasts.
bj_search <- function(d, type, pmax, dmax, qmax, include_mean,
                      criterion = c("MSE", "MAD", "MAPE"), N = 0) {
  criterion <- match.arg(criterion)
  g <- bj_orders(type, pmax, dmax, qmax)
  rows <- lapply(seq_len(nrow(g)), function(i) {
    f <- bj_fit(d, g$p[i], g$d[i], g$q[i], include_mean, N)
    if (is.null(f)) return(NULL)
    e <- fc_errors(d, as.numeric(d - stats::residuals(f)), bj_first(g$d[i], N))
    data.frame(p = g$p[i], d = g$d[i], q = g$q[i],
               MAD = e[["MAD"]], MSE = e[["MSE"]], MAPE = e[["MAPE"]])
  })
  out <- do.call(rbind, rows)
  validate(need(!is.null(out), "No model could be estimated."))
  out <- out[order(out[[criterion]]), ]
  rownames(out) <- NULL
  out
}

bj_coef_table <- function(f) {
  est <- stats::coef(f)
  se <- sqrt(diag(f$var.coef))
  se <- se[names(est)]
  tval <- est / se
  data.frame("Parameter" = names(est),
             "Estimate" = round(est, 4),
             "Std. error" = round(se, 4),
             "t value" = round(tval, 3),
             "p value" = round(2 * stats::pnorm(-abs(tval)), 4),
             check.names = FALSE)
}

# |theta| close to 1: the MA part is not invertible -> usually too much
# differencing or a wrong order. |phi| close to 1: the AR part is not stationary.
bj_warning <- function(f) {
  cf <- stats::coef(f)
  ma <- cf[grepl("^ma", names(cf))]; ar <- cf[grepl("^ar", names(cf))]
  msg <- character(0)
  if (length(ma) && max(Mod(polyroot(c(1, ma)))^-1) > 0.98)
    msg <- c(msg, "WARNING: an MA coefficient is at the invertibility limit (|theta| close to 1).",
             "The series is probably differenced too much, or the order does not fit; try a smaller d or another order.")
  if (length(ar) && max(Mod(polyroot(c(1, -ar)))^-1) > 0.98)
    msg <- c(msg, "WARNING: the AR part is close to non-stationary (|phi| close to 1); try differencing (ARIMA).")
  if (length(msg)) paste0("\n", paste(msg, collapse = "\n")) else ""
}

# Box-Pierce test on the residuals (Nahmias): Q = n * sum of r_k^2, k = 1..h,
# chi-square with h - m degrees of freedom (m = p + q estimated parameters).
# Q above the critical value -> reject white noise.
bj_box_pierce <- function(res, m, alpha = 0.05) {
  res <- as.numeric(res)
  n <- length(res)
  h <- min(max(10, m + 5), n - 1)
  bp <- stats::Box.test(res, lag = h, type = "Box-Pierce", fitdf = m)
  df <- h - m
  list(Q = unname(bp$statistic), h = h, df = df, n = n,
       crit = stats::qchisq(1 - alpha, df), p = bp$p.value, alpha = alpha)
}

bj_model_name <- function(p, dd, q) {
  if (dd > 0) return(paste0("ARIMA(", p, ", ", dd, ", ", q, ")"))
  if (q == 0) return(paste0("AR(", p, ")"))
  if (p == 0) return(paste0("MA(", q, ")"))
  paste0("ARMA(", p, ", ", q, ")")
}


# ---------------------------------------------------------------------
# 2) SCREEN (UI)
# ---------------------------------------------------------------------
box_jenkins_ui <- function(id, type = c("AR", "MA", "ARMA", "ARIMA")) {
  type <- match.arg(type)
  ns <- NS(id)
  has_p <- type %in% c("AR", "ARMA", "ARIMA")
  has_q <- type %in% c("MA", "ARMA", "ARIMA")
  has_d <- type == "ARIMA"
  p_min <- if (type == "ARIMA") 0 else 1
  q_min <- if (type == "ARIMA") 0 else 1
  
  sidebarLayout(
    sidebarPanel(
      fc_series_input(ns),
      if (type == "ARIMA")
        helpText("'Trend + Seasonal' is built here from the example data:",
                 "Trend + (Seasonal - mean of Seasonal), a series with both a trend and a season."),
      radioButtons(ns("mode"), "Model order",
                   choices = c("I will enter the order" = "manual",
                               "Find the best order" = "auto")),
      conditionalPanel(
        condition = "input.mode == 'manual'", ns = ns,
        if (has_p) numericInput(ns("p"), "p (AR order)", 1, min = p_min, step = 1),
        if (has_d) numericInput(ns("d"), "d (differencing)", 1, min = 1, max = 2, step = 1),
        if (has_q) numericInput(ns("q"), "q (MA order)", 1, min = q_min, step = 1)
      ),
      conditionalPanel(
        condition = "input.mode == 'auto'", ns = ns,
        if (has_p) numericInput(ns("pmax"), "Largest p to try", 3, min = 1, step = 1),
        if (has_d) numericInput(ns("dmax"), "Largest d to try", 2, min = 1, max = 2, step = 1),
        if (has_q) numericInput(ns("qmax"), "Largest q to try", 3, min = 1, step = 1),
        selectInput(ns("criterion"), "Choose the best order by",
                    choices = c("MSE", "MAD", "MAPE"), selected = "MSE")
      ),
      if (has_d) checkboxInput(ns("seasonal"), "Seasonal difference: D(t) - D(t-N)", FALSE),
      if (has_d) conditionalPanel(
        condition = "input.seasonal", ns = ns,
        numericInput(ns("N"), "N (season length, e.g. 4 for quarters, 12 for months)", 4, min = 2, step = 1)
      ),
      if (!has_d) checkboxInput(ns("mean"), "Include a constant (mean)", TRUE),
      fc_horizon_input(ns, value = 6),
      numericInput(ns("lags"), "Lags in the ACF / PACF plots", 15, min = 5, step = 1),
      selectInput(ns("bp_alpha"), "Box-Pierce test: significance level",
                  choices = c("0.10", "0.05", "0.01"), selected = "0.05")
    ),
    mainPanel(
      h4("Autocorrelation (ACF) and partial autocorrelation (PACF)"),
      plotOutput(ns("acf_plot"), height = if (has_d) "460px" else "260px"),
      h4(textOutput(ns("title"))),
      plotOutput(ns("forecast_plot"), height = "360px"),
      h4("Parameter estimates"),
      tableOutput(ns("coef_table")),
      verbatimTextOutput(ns("fit_text")),
      h4("Error measures (in-sample one-step forecasts)"),
      tableOutput(ns("error_table")),
      conditionalPanel(
        condition = "input.mode == 'auto'", ns = ns,
        h4("Comparison of the orders tried (best 10)"),
        tableOutput(ns("search_table"))
      ),
      h4("ACF of the residuals"),
      plotOutput(ns("resid_plot"), height = "230px"),
      h4("Forecasts by period"),
      tableOutput(ns("period_table"))
    )
  )
}


box_jenkins_server <- function(id, data, type = c("AR", "MA", "ARMA", "ARIMA")) {
  type <- match.arg(type)
  moduleServer(id, function(input, output, session) {
    
    # ARIMA: add a "Trend + Seasonal" series built from the Trend and Seasonal columns
    # (Trend plus the seasonal swings around the Seasonal mean)
    series_data <- if (type != "ARIMA") data else reactive({
      df <- data()
      if (all(c("Trend", "Seasonal") %in% names(df)) && !("Trend + Seasonal" %in% names(df)))
        df[["Trend + Seasonal"]] <- df$Trend + df$Seasonal - mean(df$Seasonal, na.rm = TRUE)
      df
    })
    
    demand <- fc_series_reactive(series_data, input, session,
                                 prefer = if (type == "ARIMA") "Trend + Seasonal" else "Stationary")
    include_mean <- reactive(if (type == "ARIMA") FALSE else isTRUE(input$mean))
    season <- reactive({                    # 0 = no seasonal difference
      if (type != "ARIMA" || !isTRUE(input$seasonal)) return(0)
      validate(need(!is.null(input$N) && !is.na(input$N) && input$N >= 2,
                    "N must be at least 2."))
      input$N
    })
    
    search <- reactive({
      req(input$mode == "auto")
      pmax <- if (type %in% c("AR", "ARMA", "ARIMA")) input$pmax else 0
      qmax <- if (type %in% c("MA", "ARMA", "ARIMA")) input$qmax else 0
      dmax <- if (type == "ARIMA") input$dmax else 0
      req(!is.null(pmax), !is.null(qmax), !is.null(dmax))
      withProgress(message = "Fitting models...",
                   bj_search(demand(), type, pmax, dmax, qmax,
                             include_mean(), input$criterion, season()))
    })
    
    model_order <- reactive({
      if (input$mode == "auto") {
        s <- search(); return(c(s$p[1], s$d[1], s$q[1]))
      }
      p  <- if (type %in% c("AR", "ARMA", "ARIMA")) input$p else 0
      dd <- if (type == "ARIMA") input$d else 0
      q  <- if (type %in% c("MA", "ARMA", "ARIMA")) input$q else 0
      req(!is.null(p), !is.null(dd), !is.null(q))
      validate(need(!is.na(p) && !is.na(dd) && !is.na(q) && p >= 0 && q >= 0 && dd >= 0,
                    "Enter non-negative orders."))
      c(p, dd, q)
    })
    
    model <- reactive({
      d <- demand(); o <- model_order()
      validate(need(length(d) > sum(o) + season() + 5,
                    "Too few observations for this model order."))
      f <- bj_fit(d, o[1], o[2], o[3], include_mean(), season())
      validate(need(!is.null(f), "The model could not be estimated. Try another order."))
      f
    })
    
    result <- reactive({
      d <- demand(); f <- model(); o <- model_order()
      req(input$h >= 1)
      pr <- stats::predict(f, n.ahead = input$h)
      fut <- as.numeric(pr$pred); se <- as.numeric(pr$se)
      from <- bj_first(o[2], season())
      fit <- as.numeric(d - stats::residuals(f))
      fit[seq_len(from - 1)] <- NA                       # no real forecast for these periods
      list(d = d, fit = fit, fut = fut,
           lower = fut - 1.96 * se, upper = fut + 1.96 * se, from = from,
           title = paste0(bj_model_name(o[1], o[2], o[3]),
                          if (season() >= 2) paste0(" + seasonal difference (N = ", season(), ")")))
    })
    
    fc_render_outputs(output, result)
    
    output$acf_plot <- renderPlot({
      d <- demand(); L <- input$lags
      dd <- if (type == "ARIMA") model_order()[2] else 0
      N <- season()
      if (dd > 0 || N >= 2) {
        par(mfrow = c(2, 2), mar = c(4, 4, 3, 1))
      } else {
        par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))
      }
      stats::acf(d, lag.max = L, main = "ACF of the series")
      stats::pacf(d, lag.max = L, main = "PACF of the series")
      if (dd > 0 || N >= 2) {
        x <- d
        if (N >= 2) x <- diff(x, lag = N)
        if (dd > 0) x <- diff(x, differences = dd)
        lab <- paste0("d = ", dd, if (N >= 2) paste0(", N = ", N))
        stats::acf(x, lag.max = L, main = paste0("ACF after differencing (", lab, ")"))
        stats::pacf(x, lag.max = L, main = paste0("PACF after differencing (", lab, ")"))
      }
    })
    
    output$coef_table <- renderTable(bj_coef_table(model()))
    
    output$fit_text <- renderText({
      f <- model()
      m <- sum(model_order()[c(1, 3)])
      alpha <- as.numeric(if (is.null(input$bp_alpha)) "0.05" else input$bp_alpha)
      bp <- bj_box_pierce(stats::residuals(f), m, alpha)
      validate(need(bp$df >= 1, "Too few observations for the Box-Pierce test."))
      verdict <- if (!is.finite(bp$Q)) "" else if (bp$Q <= bp$crit)
        "Q <= critical value: cannot reject white noise (the residuals look random)."
      else "Q > critical value: reject white noise (the residuals are still autocorrelated)."
      paste0("Box-Pierce test on the residuals: Q = n x sum of r_k^2 (k = 1..h)\n",
             "  n = ", bp$n, ", h = ", bp$h, ", m = p + q = ", m, ", df = h - m = ", bp$df, "\n",
             "  Q = ", round(bp$Q, 3), ", critical chi-square value (", alpha * 100, "%) = ",
             round(bp$crit, 3), ", p-value = ", round(bp$p, 4), "\n",
             "  ", verdict,
             bj_warning(f))
    })
    
    output$search_table <- renderTable(fc_search_table(search()))
    
    output$resid_plot <- renderPlot({
      stats::acf(stats::residuals(model()), lag.max = input$lags,
                 main = "ACF of the residuals")
    })
  })
}

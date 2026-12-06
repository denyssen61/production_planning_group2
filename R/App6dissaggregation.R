# =====================================================================
# AGGREGATE PLANNING - DISAGGREGATION TAB
# Square-root rule for product families.
# =====================================================================

# ---------------------------------------------------------------------
# 6) DISAGGREGATION (square-root rule)
#    Y_j = X* sqrt(K_j lambda_j) / sum_i sqrt(K_i lambda_i)
#    A share outside its bounds is fixed at the bound and the rest is
#    split again.
# ---------------------------------------------------------------------
ap_disagg <- function(X, fam) {
  J <- nrow(fam); Y <- rep(NA_real_, J); free <- rep(TRUE, J); rem <- X
  w <- sqrt(fam$K * fam$lambda)
  repeat {
    trial <- rep(NA_real_, J)
    trial[free] <- rem * w[free] / sum(w[free])
    viol <- rep(0, J)
    viol[free] <- pmax(fam$lower[free] - trial[free], trial[free] - fam$upper[free], 0)
    if (all(viol <= 1e-9)) { Y[free] <- trial[free]; break }
    j <- which.max(viol)
    Y[j] <- if (trial[j] < fam$lower[j]) fam$lower[j] else fam$upper[j]
    free[j] <- FALSE; rem <- rem - Y[j]
    if (!any(free)) break
  }
  Y
}

ap_parse_families <- function(txt) {
  rows <- trimws(strsplit(as.character(txt), "\n")[[1]])
  rows <- rows[nzchar(rows)]
  parts <- lapply(rows, function(l) trimws(strsplit(l, ",")[[1]]))
  validate(need(length(parts) >= 1 && all(vapply(parts, length, 1L) >= 3),
                "Each line needs at least: name, setup cost, annual demand."))
  field <- function(x, i, def) {
    val <- if (length(x) >= i) suppressWarnings(as.numeric(x[i])) else NA
    if (is.na(val)) def else val
  }
  fam <- data.frame(name   = vapply(parts, function(x) x[1], ""),
                    K      = vapply(parts, field, 0, 2, NA),
                    lambda = vapply(parts, field, 0, 3, NA),
                    lower  = vapply(parts, field, 0, 4, 0),
                    upper  = vapply(parts, field, 0, 5, Inf),
                    stringsAsFactors = FALSE)
  validate(need(!anyNA(fam$K) && !anyNA(fam$lambda) && all(fam$K > 0) && all(fam$lambda > 0),
                "Setup costs and annual demands must be positive numbers."),
           need(all(fam$lower <= fam$upper), "Each lower bound must be below its upper bound."))
  fam
}



# ---- 7e) Disaggregation ---------------------------------------------
ap_disagg_ui <- function(id, plan_names) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      radioButtons(ns("xsrc"), "Aggregate quantity X*",
                   c("Enter X*" = "manual", "Take it from a plan" = "plan")),
      conditionalPanel(
        condition = "input.xsrc == 'manual'", ns = ns,
        numericInput(ns("X"), "X*", 1000, min = 0)
      ),
      conditionalPanel(
        condition = "input.xsrc == 'plan'", ns = ns,
        selectInput(ns("plan"), "Plan", plan_names),
        selectInput(ns("period"), "Period", NULL)
      ),
      textAreaInput(ns("fam"),
                    "Product families, one per line: name, setup cost K_j, annual demand lambda_j, lower bound, upper bound (bounds are optional)",
                    "Yogurt, 200, 4000\nAyran, 100, 9000\nCheese, 400, 1000", rows = 6),
      helpText("Y_j = X* sqrt(K_j lambda_j) / sum of sqrt(K_i lambda_i).",
               "A share outside its bounds is fixed at the bound and the rest is split again.")
    ),
    mainPanel(
      verbatimTextOutput(ns("summary")),
      h4("Quantity of each family"),
      tableOutput(ns("table")),
      plotOutput(ns("plot"), height = "300px")
    )
  )
}

ap_disagg_server <- function(id, prob, plans) {
  moduleServer(id, function(input, output, session) {
    
    observeEvent(prob()$names, {
      nm <- prob()$names
      updateSelectInput(session, "period", choices = setNames(seq_along(nm), nm),
                        selected = if (isTRUE(as.integer(input$period) <= length(nm))) input$period else 1)
    })
    
    X <- reactive({
      if (input$xsrc == "manual") {
        validate(need(isTRUE(input$X > 0), "Enter X* above 0."))
        return(input$X)
      }
      pl <- tryCatch(plans[[input$plan]](), error = function(e) NULL)
      validate(need(!is.null(pl), "That plan cannot be computed with the current data and options."))
      t <- as.integer(input$period); req(t)
      pl$P[t] + pl$S[t]
    })
    
    res <- reactive({
      fam <- ap_parse_families(input$fam); x <- X()
      validate(need(sum(fam$lower) <= x + 1e-9 && x <= sum(fam$upper) + 1e-9,
                    "X* must lie between the sum of the lower bounds and the sum of the upper bounds."))
      Y <- ap_disagg(x, fam)
      validate(need(!anyNA(Y) && abs(sum(Y) - x) < 1e-6, "The bounds cannot be met together."))
      fam$Y <- Y
      fam
    })
    
    output$summary <- renderText({
      f <- res(); x <- X(); J <- nrow(f)
      rule <- sum(f$K * f$lambda / f$Y)
      equal <- sum(f$K * f$lambda / (x / J))
      paste0("X* = ", ap_num(x), "\n",
             "Annual setup cost with the square-root rule: ", ap_money(rule), "\n",
             "Annual setup cost with an equal split (", ap_num(x / J), " each): ", ap_money(equal),
             "  ->  the rule saves ", ap_money(equal - rule))
    })
    
    output$table <- renderTable({
      f <- res()
      w <- sqrt(f$K * f$lambda)
      out <- data.frame(Family = f$name, "Setup cost K" = f$K, "Annual demand" = f$lambda,
                        "sqrt(K x lambda)" = w, "Share (%)" = 100 * f$Y / sum(f$Y),
                        "Quantity Y" = f$Y, "Annual setup cost K lambda / Y" = f$K * f$lambda / f$Y,
                        check.names = FALSE)
      out <- rbind(out, data.frame(Family = "Total", "Setup cost K" = NA, "Annual demand" = NA,
                                   "sqrt(K x lambda)" = sum(w), "Share (%)" = 100,
                                   "Quantity Y" = sum(f$Y),
                                   "Annual setup cost K lambda / Y" = sum(f$K * f$lambda / f$Y),
                                   check.names = FALSE))
      out <- ap_show(out)
      out[nrow(out), 2:3] <- ""
      out
    }, align = "r")
    
    output$plot <- renderPlot({
      f <- res()
      par(mar = c(4, 5, 2, 1))
      barplot(f$Y, names.arg = f$name, col = "#1f77b4", ylab = "Quantity Y",
              main = "Aggregate quantity split among families")
    })
  })
}
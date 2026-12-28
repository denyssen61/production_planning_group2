# =====================================================================
# FACILITY LOCATION - WEIGHTED FACTOR RATING AND BREAK-EVEN
# (i)  Weighted score of a site = sum of weight x score.
# (ii) Total cost of a site = fixed cost + variable cost x volume.
# Book examples: cookie factory (Ronald's Playhouse, 6.8) and AC Delco
# (Akron / Bowling Green / Chicago, crossovers at 1,000 and 2,500).
# =====================================================================

loc_ex_factors <- paste(
  "Factor,Weight,The Neighborhood,Sesame Street,Ronald's Playhouse",
  "Material supply,0.1,5,9,8",
  "Quality of life,0.2,9,8,4",
  "Mild climate,0.3,10,6,8",
  "Labor skills,0.4,3,4,7", sep = "\n")

loc_ex_costs <- paste(
  "Site,Fixed cost,Variable cost",
  "Akron,30000,75",
  "Bowling Green,60000,45",
  "Chicago,110000,25", sep = "\n")

# Names of the cheapest site(s) at volume q (several names when they tie)
loc_cheapest_at <- function(s, q) {
  tc <- s$F + s$v * q
  low <- abs(tc - min(tc)) <= 1e-9 * max(1, abs(min(tc)))
  if (sum(low) == 1) s$name[low] else paste(paste(s$name[low], collapse = " = "), "(same cost)")
}

# Volume ranges in which each site is the cheapest
loc_best_ranges <- function(s) {
  pairs <- if (nrow(s) >= 2) utils::combn(nrow(s), 2) else matrix(integer(0), 2, 0)
  cross <- data.frame(Sites = character(0), Q = numeric(0), Note = character(0),
                      stringsAsFactors = FALSE)
  for (k in seq_len(ncol(pairs))) {
    i <- pairs[1, k]; j <- pairs[2, k]
    q <- if (s$v[i] != s$v[j]) (s$F[j] - s$F[i]) / (s$v[i] - s$v[j]) else NA
    note <- if (!is.na(q)) "" else if (s$F[i] == s$F[j]) "identical" else "parallel"
    cross <- rbind(cross, data.frame(Sites = paste(s$name[i], "and", s$name[j]), Q = q, Note = note,
                                     stringsAsFactors = FALSE))
  }
  qs <- sort(unique(c(0, cross$Q[!is.na(cross$Q) & cross$Q > 0])))
  ends <- c(qs[-1], Inf)
  mid <- ifelse(is.finite(ends), (qs + ends) / 2, qs + 1)
  best <- vapply(mid, function(q) loc_cheapest_at(s, q), "")
  keep <- c(TRUE, best[-1] != best[-length(best)])
  from <- qs[keep]; site <- best[keep]
  to <- c(from[-1], Inf)
  label <- ifelse(from == 0 & is.infinite(to), "every volume",
                  ifelse(from == 0, paste("Q <", fac_num(to)),
                         ifelse(is.infinite(to), paste("Q >", fac_num(from)),
                                paste(fac_num(from), "< Q <", fac_num(to)))))
  list(cross = cross, ranges = data.frame(Volume = label, "Cheapest site" = site, check.names = FALSE))
}

loc_factor_ui <- function(id) {
  ns <- NS(id)
  tabsetPanel(
    tabPanel("Weighted factor rating",
             sidebarLayout(
               sidebarPanel(
                 textAreaInput(ns("factors"), "Factors, weights and the score of each site",
                               loc_ex_factors, rows = 7, width = "100%"),
                 helpText("First line: Factor, Weight, then one column per candidate site.")
               ),
               mainPanel(
                 verbatimTextOutput(ns("factor_summary")),
                 h4("Weight x score"),
                 tableOutput(ns("factor_table")),
                 h4("Ranking"),
                 tableOutput(ns("ranking"))
               )
             )
    ),
    tabPanel("Break-even analysis",
             sidebarLayout(
               sidebarPanel(
                 textAreaInput(ns("costs"), "Fixed cost per year and variable cost per unit of each site",
                               loc_ex_costs, rows = 5, width = "100%"),
                 numericInput(ns("Q"), "Expected volume Q (units per year)", 2000, min = 0),
                 numericInput(ns("price"), "Price per unit (optional, for the profit)", 120, min = 0)
               ),
               mainPanel(
                 verbatimTextOutput(ns("be_summary")),
                 plotOutput(ns("be_plot"), height = "360px"),
                 h4("Cheapest site for each volume range"),
                 tableOutput(ns("ranges")),
                 h4("Crossover volumes"),
                 tableOutput(ns("cross")),
                 h4("Total cost at the expected volume"),
                 tableOutput(ns("at_Q"))
               )
             )
    )
  )
}

loc_factor_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    # ---- (i) weighted factor rating ----
    fr <- reactive({
      df <- fac_read_table(input$factors, "Factor table")
      validate(need(ncol(df) >= 3, "Add at least one site column after Factor and Weight."))
      num <- suppressWarnings(apply(as.matrix(df[, -1, drop = FALSE]), 2, as.numeric))
      num <- matrix(num, nrow(df), ncol(df) - 1)
      validate(need(!anyNA(num), "Weights and scores must be numbers."))
      w <- num[, 1]; sc <- num[, -1, drop = FALSE]
      colnames(sc) <- names(df)[-(1:2)]
      list(factor = df[[1]], w = w, scores = sc, total = colSums(w * sc))
    })
    
    output$factor_summary <- renderText({
      r <- fr()
      best <- which.max(r$total)
      paste0("Weighted score WS = sum of weight x score.\n",
             "Sum of the weights: ", fac_num(sum(r$w)), "\n",
             "Preferred site: ", names(r$total)[best], " (", fac_num(r$total[best]), ")")
    })
    
    output$factor_table <- renderTable({
      r <- fr()
      out <- data.frame(Factor = c(r$factor, "Total"), Weight = c(r$w, sum(r$w)), check.names = FALSE)
      for (j in seq_len(ncol(r$scores))) {
        out[[colnames(r$scores)[j]]] <- c(r$scores[, j], NA)
        out[[paste0("w x s (", colnames(r$scores)[j], ")")]] <- c(r$w * r$scores[, j], r$total[j])
      }
      fac_show(out)
    }, align = "r")
    
    output$ranking <- renderTable({
      r <- fr()
      o <- order(r$total, decreasing = TRUE)
      fac_show(data.frame(Rank = seq_along(o), Site = names(r$total)[o], "Weighted score" = r$total[o],
                          check.names = FALSE))
    }, align = "l")
    
    # ---- (ii) break-even ----
    be <- reactive({
      p <- fac_read_points(input$costs, "Cost table", c("F", "v"))
      validate(need(all(p$F >= 0) && all(p$v >= 0), "Fixed and variable costs must be zero or more."),
               need(isTRUE(input$Q >= 0), "Enter the expected volume Q."))
      c(list(sites = p), loc_best_ranges(p))
    })
    
    output$be_summary <- renderText({
      r <- be(); s <- r$sites; Q <- input$Q
      tc <- s$F + s$v * Q
      best <- which.min(tc)
      price <- fac0(input$price)
      paste0("Total cost TC = F + v x Q.\n",
             "At Q = ", fac_num(Q), " the cheapest site is ", loc_cheapest_at(s, Q),
             " (TC = ", fac_num(tc[best]), ").",
             if (price > 0) paste0("\nProfit = ", fac_num(price), " x ", fac_num(Q), " - ",
                                   fac_num(tc[best]), " = ", fac_num(price * Q - tc[best])))
    })
    
    output$be_plot <- renderPlot({
      r <- be(); s <- r$sites
      qmax <- 1.5 * max(c(input$Q, r$cross$Q[!is.na(r$cross$Q) & r$cross$Q > 0], 1))
      ymax <- max(s$F + s$v * qmax)
      cols <- c("#1f77b4", "#ff7f0e", "#2ca02c", "#d62728", "#9467bd", "#8c564b")
      cols <- rep(cols, length.out = nrow(s))
      par(mar = c(5, 6, 2, 1))
      plot(NA, xlim = c(0, qmax), ylim = c(0, ymax), xlab = "Volume Q", ylab = "",
           main = "Total cost lines", las = 1)
      mtext("Total cost", side = 2, line = 4.5)
      for (i in seq_len(nrow(s))) graphics::lines(c(0, qmax), s$F[i] + s$v[i] * c(0, qmax), lwd = 2, col = cols[i])
      abline(v = input$Q, lty = 2, col = "grey40")
      legend("topleft", legend = s$name, col = cols, lwd = 2, bty = "n")
    })
    
    output$ranges <- renderTable(be()$ranges, align = "l")
    
    output$cross <- renderTable({
      cr <- be()$cross
      out <- data.frame(Sites = cr$Sites, "Same total cost at Q =" = fac_num(cr$Q), check.names = FALSE)
      out[[2]][cr$Note == "parallel"] <- "never (same variable cost)"
      out[[2]][cr$Note == "identical"] <- "always (identical cost lines)"
      out[[2]][!is.na(cr$Q) & cr$Q < 0] <- "never for Q > 0"
      out
    }, align = "l")
    
    output$at_Q <- renderTable({
      s <- be()$sites; tc <- s$F + s$v * input$Q
      out <- data.frame(Site = s$name, "Fixed cost" = s$F, "Variable cost" = s$v,
                        "Total cost" = tc, check.names = FALSE)
      out[[" "]] <- ifelse(tc == min(tc), "cheapest", "")
      fac_show(out)
    }, align = "l")
  })
}
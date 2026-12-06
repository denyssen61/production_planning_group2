# =====================================================================
# FACILITY LOCATION - LOAD-DISTANCE AND CENTRE OF GRAVITY
# ld score of a candidate = sum of load x distance to every point.
# Centre of gravity = load-weighted average of x and of y.
# Book examples: five cities (Lima has the smallest ld, 590) and the
# power generators (centre of gravity (12.4, 9.2), ld = 2,662.4).
# =====================================================================

loc_examples <- list(
  "Five cities (load-distance)" = paste(
    "Location,x,y,Load",
    "Cincinnati,11,6,15",
    "Dayton,6,10,20",
    "Cleveland,14,12,30",
    "Toledo,9,12,25",
    "Lima,13,8,40", sep = "\n"),
  "Power generators (centre of gravity)" = paste(
    "Customer,x,y,Load",
    "Three Rivers MI,7,13,5",
    "Fort Wayne IN,8,12,92",
    "Columbus OH,11,10,70",
    "Ashland KY,11,7,35",
    "Kingsport TN,12,4,9",
    "Akron OH,13,11,227",
    "Wheeling WV,14,10,16",
    "Roanoke VA,15,5,153", sep = "\n")
)

loc_dist <- function(x1, y1, x2, y2, type) {
  if (type == "rect") abs(x1 - x2) + abs(y1 - y2) else sqrt((x1 - x2)^2 + (y1 - y2)^2)
}

loc_gravity_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      selectInput(ns("example"), "Book example", names(loc_examples)),
      textAreaInput(ns("points"), "Existing points: name, x, y, load",
                    loc_examples[[1]], rows = 8, width = "100%"),
      radioButtons(ns("cand_mode"), "Candidate sites",
                   c("The existing points" = "same", "Enter candidate sites" = "own")),
      conditionalPanel(
        condition = "input.cand_mode == 'own'", ns = ns,
        textAreaInput(ns("cands"), "Candidate sites: name, x, y",
                      "Site,x,y\nSite 1,10,10\nSite 2,12,8", rows = 5, width = "100%")
      ),
      radioButtons(ns("dist"), "Distance", c("Rectilinear" = "rect", "Euclidean" = "eucl")),
      numericInput(ns("digits"), "Round the centre of gravity to this many decimals", 1, min = 0, max = 6, step = 1)
    ),
    mainPanel(
      verbatimTextOutput(ns("summary")),
      plotOutput(ns("plot"), height = "380px"),
      h4("Load-distance score of each candidate (load x distance)"),
      uiOutput(ns("ld")),
      h4("Centre of gravity"),
      tableOutput(ns("cog")),
      h4("Load-distance score at the centre of gravity"),
      tableOutput(ns("ld_cog"))
    )
  )
}

loc_gravity_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    observeEvent(input$example, {
      updateTextAreaInput(session, "points", value = loc_examples[[input$example]])
    }, ignoreInit = TRUE)
    
    pts <- reactive({
      p <- fac_read_points(input$points, "Points", c("x", "y", "w"))
      validate(need(all(p$w >= 0) && sum(p$w) > 0, "Loads must be zero or more, and not all zero."))
      p
    })
    
    cands <- reactive({
      if (input$cand_mode == "same") pts()[, c("name", "x", "y")]
      else fac_read_points(input$cands, "Candidate sites", c("x", "y"))
    })
    
    cog <- reactive({
      p <- pts(); W <- sum(p$w)
      gx <- sum(p$w * p$x) / W; gy <- sum(p$w * p$y) / W
      dg <- max(0, round(fac0(input$digits)))
      list(x = gx, y = gy, rx = round(gx, dg), ry = round(gy, dg))
    })
    
    ld <- reactive({
      p <- pts(); cd <- cands()
      m <- outer(seq_len(nrow(cd)), seq_len(nrow(p)), function(i, j)
        p$w[j] * loc_dist(cd$x[i], cd$y[i], p$x[j], p$y[j], input$dist))
      dimnames(m) <- list(cd$name, p$name)
      m
    })
    
    dist_name <- reactive(if (input$dist == "rect") "rectilinear" else "Euclidean")
    
    output$summary <- renderText({
      m <- ld(); g <- cog(); tot <- rowSums(m)
      p <- pts()
      ld_g <- sum(p$w * loc_dist(g$rx, g$ry, p$x, p$y, input$dist))
      paste0("Best candidate (smallest ", dist_name(), " ld score): ", names(tot)[which.min(tot)],
             " (ld = ", fac_num(min(tot)), ")\n",
             "Centre of gravity: (", fac_num(g$x, 3), ", ", fac_num(g$y, 3), ")  ->  rounded (",
             fac_num(g$rx, 3), ", ", fac_num(g$ry, 3), "), ld = ", fac_num(ld_g), "\n",
             "The centre of gravity is a good starting point, not always the optimum.")
    })
    
    output$plot <- renderPlot({
      p <- pts(); cd <- cands(); g <- cog(); tot <- rowSums(ld())
      best <- which.min(tot)
      xr <- range(c(p$x, cd$x, g$x)); yr <- range(c(p$y, cd$y, g$y))
      par(mar = c(4, 4, 1, 1))
      plot(p$x, p$y, pch = 21, bg = "#9ecae1", cex = 1 + 3 * sqrt(p$w / max(p$w)),
           xlim = xr + c(-1, 1), ylim = yr + c(-1, 1), xlab = "x", ylab = "y", asp = 1)
      text(p$x, p$y, p$name, pos = 3, cex = 0.8)
      points(cd$x[best], cd$y[best], pch = 0, cex = 3, lwd = 2, col = "#2ca02c")
      points(g$x, g$y, pch = 4, cex = 2, lwd = 3, col = "#d62728")
      legend("bottomright", bty = "n", pch = c(21, 0, 4), pt.bg = c("#9ecae1", NA, NA),
             col = c("black", "#2ca02c", "#d62728"),
             legend = c("Existing points (size = load)", "Best candidate", "Centre of gravity"))
    })
    
    output$ld <- renderUI({
      m <- ld(); tot <- rowSums(m)
      full <- cbind(m, "ld score" = tot)
      styles <- matrix("", nrow(full), ncol(full))
      styles[which.min(tot), ] <- FAC_BEST
      fac_html_table(fac_num(full), styles, "Candidate")
    })
    
    output$cog <- renderTable({
      p <- pts(); g <- cog()
      out <- data.frame(Point = c(p$name, "Total"), Load = c(p$w, sum(p$w)),
                        x = c(p$x, NA), "Load x x" = c(p$w * p$x, sum(p$w * p$x)),
                        y = c(p$y, NA), "Load x y" = c(p$w * p$y, sum(p$w * p$y)),
                        check.names = FALSE)
      fac_show(out)
    }, align = "r")
    
    output$ld_cog <- renderTable({
      p <- pts(); g <- cog()
      d <- loc_dist(g$rx, g$ry, p$x, p$y, input$dist)
      out <- data.frame(Point = p$name, Load = p$w, "|x - x*|" = abs(p$x - g$rx),
                        "|y - y*|" = abs(p$y - g$ry), Distance = d, "Load x distance" = p$w * d,
                        check.names = FALSE)
      out <- rbind(out, data.frame(Point = "Total", Load = sum(p$w), "|x - x*|" = NA, "|y - y*|" = NA,
                                   Distance = NA, "Load x distance" = sum(p$w * d), check.names = FALSE))
      fac_show(out)
    }, align = "r")
  })
}
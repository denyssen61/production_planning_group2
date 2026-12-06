# =====================================================================
# AGGREGATE PLANNING - HEURISTIC PLANS TAB
# Chase, level and mixed plans (+ search for the cheapest mixed plan).
# =====================================================================

# ---------------------------------------------------------------------
# 3) HEURISTIC PLANS
# ---------------------------------------------------------------------
# Zero inventory (chase): W_t = (net D_t - I_(t-1)) / (K n_t)
# net = FALSE ignores the leftover stock of the previous period.
ap_chase_W <- function(p, whole, net = TRUE) {
  nT <- length(p$Dn); W <- numeric(nT); inv <- 0
  for (t in seq_len(nT)) {
    left <- if (net) inv else 0
    w <- max(p$Dn[t] - left, 0) / (p$K * p$n[t])
    if (whole) w <- ap_wceil(w)
    W[t] <- w
    inv <- inv + ap_units(p$K * p$n[t] * w, whole) - p$Dn[t]
  }
  W
}

# Mixed plan: a new constant level starts in each period of 'changes'.
# Each level = the smallest workforce that covers cumulative net demand
# up to every period of its stretch (the critical period decides it).
# No changes = constant workforce (level) plan.
ap_mixed_W <- function(p, changes, whole) {
  nT <- length(p$Dn)
  starts <- sort(unique(c(1, changes[changes >= 2 & changes <= nT])))
  ends <- c(starts[-1] - 1, nT)
  cumD <- cumsum(p$Dn); W <- numeric(nT); cumP <- 0
  for (s in seq_along(starts)) {
    idx <- starts[s]:ends[s]
    w <- max(c((cumD[idx] - cumP) / (p$K * cumsum(p$n[idx])), 0))
    if (whole) w <- ap_wceil(w)
    W[idx] <- w
    cumP <- cumP + sum(ap_units(p$K * p$n[idx] * w, whole))
  }
  W
}

# Tries every set of change periods (up to max_changes changes) and ranks
# them by the cost of the whole-worker plan.
ap_mixed_search <- function(p, max_changes) {
  nT <- length(p$D)
  cand <- if (nT >= 2) 2:nT else integer(0)
  kmax <- min(floor(max_changes), length(cand))
  sets <- list(integer(0))
  for (k in seq_len(kmax))
    sets <- c(sets, lapply(combn(length(cand), k, simplify = FALSE), function(i) cand[i]))
  rows <- lapply(sets, function(ch) {
    W <- ap_mixed_W(p, ch, TRUE)
    pl <- ap_plan(p, W, whole = TRUE)
    data.frame("Workforce changes in" = if (length(ch)) paste(p$names[ch], collapse = ", ") else "none (level plan)",
               "Workforce" = ap_levels_text(p, W, max_runs = 12),
               "Hired" = sum(pl$table$Hired), "Fired" = sum(pl$table$Fired),
               "Total cost" = pl$costs[["Total"]], check.names = FALSE)
  })
  tab <- do.call(rbind, rows)
  ord <- order(tab[["Total cost"]])
  top <- tab[head(ord, 10), ]
  top[["Total cost"]] <- ap_money(top[["Total cost"]])
  top <- cbind(Rank = seq_len(nrow(top)), top)
  list(table = top, best = sets[[ord[1]]], tried = length(sets))
}



# ---- 7b) Heuristic plans --------------------------------------------
ap_heuristic_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      radioButtons(ns("plan"), "Plan",
                   c("Zero inventory (chase)" = "chase",
                     "Constant workforce (level)" = "level",
                     "Mixed plan" = "mixed")),
      conditionalPanel(
        condition = "input.plan == 'chase'", ns = ns,
        checkboxInput(ns("net"), "Use the leftover stock of the previous period: W_t = (net D_t - I_(t-1)) / (K n_t)", TRUE)
      ),
      conditionalPanel(
        condition = "input.plan == 'mixed'", ns = ns,
        radioButtons(ns("mix_mode"), "Where does the workforce change?",
                     c("I will choose the periods" = "manual",
                       "Find the cheapest periods" = "auto")),
        conditionalPanel(
          condition = "input.mix_mode == 'manual'", ns = ns,
          selectizeInput(ns("changes"), "A new workforce level starts in",
                         choices = NULL, multiple = TRUE)
        ),
        conditionalPanel(
          condition = "input.mix_mode == 'auto'", ns = ns,
          numericInput(ns("max_changes"), "Largest number of changes to try", 3, min = 0, step = 1)
        )
      ),
      helpText("Each workforce level is the smallest one that meets cumulative net demand",
               "up to every period of its stretch (the critical period).",
               "Workers are rounded up; whole workers produce whole units.")
    ),
    mainPanel(
      h4("All heuristic plans (whole workers)"),
      tableOutput(ns("compare")),
      h4(textOutput(ns("title"))),
      verbatimTextOutput(ns("summary")),
      plotOutput(ns("cum_plot"), height = "340px"),
      h4("Cost of each item"),
      tableOutput(ns("costs")),
      h4("Plan with whole workers"),
      tableOutput(ns("plan_whole")),
      h4("Original plan (fractional workers)"),
      tableOutput(ns("plan_frac")),
      conditionalPanel(
        condition = "input.plan == 'mixed' && input.mix_mode == 'auto'", ns = ns,
        h4("Cheapest mixed plans found"),
        textOutput(ns("search_info")),
        tableOutput(ns("search"))
      )
    )
  )
}

ap_heuristic_server <- function(id, prob) {
  moduleServer(id, function(input, output, session) {
    
    observeEvent(prob()$names, {
      p <- prob(); nT <- length(p$D)
      ch <- if (nT >= 2) setNames(as.character(2:nT), p$names[2:nT]) else character(0)
      updateSelectizeInput(session, "changes", choices = ch,
                           selected = intersect(input$changes, ch))
    })
    
    search <- reactive({
      req(input$mix_mode == "auto")
      mc <- input$max_changes
      validate(need(isTRUE(mc >= 0), "Enter how many changes to try."))
      withProgress(message = "Trying mixed plans...", ap_mixed_search(prob(), mc))
    })
    
    changes <- reactive({
      if (identical(input$mix_mode, "auto")) search()$best else as.integer(input$changes)
    })
    
    workforce <- function(p, which, whole) {
      switch(which,
             chase = ap_chase_W(p, whole, isTRUE(input$net)),
             level = ap_mixed_W(p, integer(0), whole),
             mixed = ap_mixed_W(p, changes(), whole))
    }
    
    plans <- reactive({
      p <- prob()
      list(frac  = ap_plan(p, workforce(p, input$plan, FALSE), whole = FALSE),
           whole = ap_plan(p, workforce(p, input$plan, TRUE), whole = TRUE))
    })
    
    labels <- c(chase = "Zero inventory (chase) plan", level = "Constant workforce (level) plan",
                mixed = "Mixed plan")
    output$title <- renderText(labels[[input$plan]])
    
    output$summary <- renderText({
      p <- prob(); pl <- plans()
      ratio <- cumsum(p$Dn) / (p$K * cumsum(p$n))
      txt <- c(
        paste0("Workforce (whole workers): ", ap_levels_text(p, pl$whole$W)),
        if (input$plan == "level")
          paste0("W* = max over t of cum. net demand / (K x cum. days) = ",
                 formatC(max(ratio), format = "f", digits = 3), " -> ", ap_wceil(max(ratio)),
                 " workers (critical period: ", p$names[which.max(ratio)], ")"),
        paste0("Total cost: ", ap_money(pl$frac$costs[["Total"]]), " with fractional workers, ",
               ap_money(pl$whole$costs[["Total"]]), " with whole workers"),
        if (min(pl$whole$I) < -1e-9)
          paste0("Note: rounding leaves a small shortage (lowest inventory ",
                 ap_num(min(pl$whole$I)), ").")
      )
      paste(txt, collapse = "\n")
    })
    
    output$compare <- renderTable({
      p <- prob()
      Ws <- list("Zero inventory (chase)" = ap_chase_W(p, TRUE, isTRUE(input$net)),
                 "Constant workforce (level)" = ap_mixed_W(p, integer(0), TRUE),
                 "Mixed (current periods)" = ap_mixed_W(p, changes(), TRUE))
      out <- do.call(rbind, lapply(names(Ws), function(nm) {
        pl <- ap_plan(p, Ws[[nm]], whole = TRUE)
        data.frame(Plan = nm, Workforce = ap_levels_text(p, Ws[[nm]]),
                   Hired = sum(pl$table$Hired), Fired = sum(pl$table$Fired),
                   "Total cost" = pl$costs[["Total"]], check.names = FALSE)
      }))
      best <- out[["Total cost"]] == min(out[["Total cost"]])
      out[["Total cost"]] <- ap_money(out[["Total cost"]])
      out[[" "]] <- ifelse(best, "cheapest", "")
      ap_show(out)
    }, align = "l")
    
    output$cum_plot <- renderPlot({
      p <- prob(); pl <- plans()
      ap_cum_plot(p, list("Cum. production, whole workers" = pl$whole$cum,
                          "Cum. production, fractional workers" = pl$frac$cum),
                  "Cumulative production vs cumulative net demand")
    })
    
    output$costs <- renderTable({
      pl <- plans()
      out <- ap_cost_compare("Original (fractional workers)" = pl$frac$costs,
                             "Whole workers" = pl$whole$costs)
      out$Difference <- ap_money(pl$whole$costs[out$Item] - pl$frac$costs[out$Item])
      out
    }, align = "r")
    
    output$plan_whole <- renderTable(ap_show(plans()$whole$table), align = "r")
    output$plan_frac  <- renderTable(ap_show(plans()$frac$table), align = "r")
    
    output$search_info <- renderText(paste(search()$tried, "plans tried, ranked by the cost with whole workers."))
    output$search <- renderTable(ap_show(search()$table), align = "l")
    
    list(chase = reactive(ap_plan(prob(), workforce(prob(), "chase", TRUE), whole = TRUE)),
         level = reactive(ap_plan(prob(), workforce(prob(), "level", TRUE), whole = TRUE)),
         mixed = reactive(ap_plan(prob(), workforce(prob(), "mixed", TRUE), whole = TRUE)))
  })
}
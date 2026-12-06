# =====================================================================
# FACILITY LAYOUT - ASSIGNMENT MODEL (Hungarian method)
# Machines to locations. M = the pair is not allowed. More locations
# than machines -> dummy machines with zero cost.
# Book example: Example 10.3, Melder Inc. (optimal cost $114 per hour).
# =====================================================================

lay_ex_assign <- paste(
  "Machine,A,B,C,D",
  "Punch press,94,13,62,71",
  "Grinder,62,19,84,96",
  "Lathe,75,88,18,80",
  "Welder,11,M,81,21", sep = "\n")

# Largest number of zero cells that can be chosen with one per row and
# column (augmenting paths). Returns the chosen column of every row (0 = none).
lay_max_matching <- function(Z) {
  n <- nrow(Z); m <- ncol(Z)
  match_col <- integer(m)
  seen <- logical(m)
  try_row <- function(r) {
    for (cc in which(Z[r, ])) {
      if (!seen[cc]) {
        seen[cc] <<- TRUE
        if (match_col[cc] == 0L || try_row(match_col[cc])) {
          match_col[cc] <<- r
          return(TRUE)
        }
      }
    }
    FALSE
  }
  for (r in seq_len(n)) {
    seen <- logical(m)
    try_row(r)
  }
  match_row <- integer(n)
  for (cc in seq_len(m)) if (match_col[cc] > 0) match_row[match_col[cc]] <- cc
  list(row = match_row, col = match_col)
}

# Fewest lines that cover all zeros (as many lines as chosen zeros)
lay_cover_lines <- function(Z, mm) {
  row_seen <- mm$row == 0L
  col_seen <- logical(ncol(Z))
  queue <- which(row_seen)
  while (length(queue) > 0) {
    r <- queue[1]; queue <- queue[-1]
    for (cc in which(Z[r, ] & !col_seen)) {
      col_seen[cc] <- TRUE
      r2 <- mm$col[cc]
      if (r2 > 0 && !row_seen[r2]) { row_seen[r2] <- TRUE; queue <- c(queue, r2) }
    }
  }
  list(rows = !row_seen, cols = col_seen)
}

# The textbook steps. Returns the assignment and every intermediate table.
lay_hungarian <- function(A) {
  steps <- list()
  rmin <- apply(A, 1, min)
  A <- A - rmin
  steps[[1]] <- list(kind = "rows", A = A, mins = rmin)
  cmin <- apply(A, 2, min)
  A <- sweep(A, 2, cmin)
  steps[[2]] <- list(kind = "cols", A = A, mins = cmin)
  repeat {
    Z <- abs(A) < 1e-9
    mm <- lay_max_matching(Z)
    k <- sum(mm$row > 0)
    if (k == nrow(A) || length(steps) > 60) break
    cv <- lay_cover_lines(Z, mm)
    theta <- min(A[!cv$rows, !cv$cols])
    steps[[length(steps) + 1]] <- list(kind = "cover", A = A, rows = cv$rows, cols = cv$cols,
                                       lines = k, theta = theta)
    A[!cv$rows, !cv$cols] <- A[!cv$rows, !cv$cols] - theta
    A[cv$rows, cv$cols] <- A[cv$rows, cv$cols] + theta
  }
  steps[[length(steps) + 1]] <- list(kind = "done", A = A, assign = mm$row)
  list(assign = mm$row, steps = steps)
}

lay_assign_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      textAreaInput(ns("cost"), "Cost of each machine (row) in each location (column)",
                    lay_ex_assign, rows = 8, width = "100%"),
      helpText("First line = location names. Write M where a machine cannot go.",
               "If there are more locations than machines, dummy machines with zero cost are added.")
    ),
    mainPanel(
      verbatimTextOutput(ns("summary")),
      h4("Optimal assignment"),
      tableOutput(ns("result")),
      h4("Hungarian method step by step"),
      uiOutput(ns("steps"))
    )
  )
}

lay_assign_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    res <- reactive({
      mt <- fac_read_matrix(input$cost, "Cost table", allow_M = TRUE, square = FALSE)
      A <- mt$x; isM <- mt$M
      validate(need(nrow(A) <= ncol(A), "There are more machines than locations. Add locations (columns)."))
      n_real <- nrow(A)
      if (ncol(A) > nrow(A)) {
        k <- ncol(A) - nrow(A)
        A <- rbind(A, matrix(0, k, ncol(A), dimnames = list(paste("Dummy", seq_len(k)), colnames(A))))
        isM <- rbind(isM, matrix(FALSE, k, ncol(A)))
      }
      A[isM] <- 1000 * (max(c(A[!isM], 0)) + 1) * nrow(A)   # M = a very large cost
      h <- lay_hungarian(A)
      chosen <- cbind(seq_len(nrow(A)), h$assign)
      validate(need(all(h$assign > 0) && !any(isM[chosen]), "No assignment avoids the M cells."))
      list(A = A, M = isM, h = h, n_real = n_real, chosen = chosen)
    })
    
    cells_of <- function(A, isM) {
      cells <- fac_num(A)
      cells[isM] <- "M"
      cells
    }
    
    output$summary <- renderText({
      r <- res()
      real <- seq_len(r$n_real)
      total <- sum(r$A[r$chosen[real, , drop = FALSE]])
      paste0("Optimal total cost: ", fac_num(total),
             if (nrow(r$A) > r$n_real)
               paste0("\n", nrow(r$A) - r$n_real, " dummy machine(s) added: the locations they get stay empty."))
    })
    
    output$result <- renderTable({
      r <- res()
      rows <- seq_len(nrow(r$A))
      dummy <- rows > r$n_real
      df <- data.frame(Machine = rownames(r$A), Location = colnames(r$A)[r$h$assign],
                       Cost = r$A[r$chosen], check.names = FALSE, stringsAsFactors = FALSE)
      df$Location[dummy] <- paste(df$Location[dummy], "(stays empty)")
      df <- rbind(df, data.frame(Machine = "Total", Location = "", Cost = sum(df$Cost[!dummy])))
      fac_show(df)
    }, align = "l")
    
    output$steps <- renderUI({
      r <- res(); n <- nrow(r$A)
      blocks <- list(
        h5("Step 0: the cost table"),
        fac_html_table(cells_of(r$A, r$M), corner = "Machine")
      )
      for (s in r$h$steps) {
        styles <- matrix("", n, ncol(r$A))
        if (s$kind == "rows") {
          title <- "Step 1: subtract the smallest number of each row"
          note <- paste0("Row minima: ", paste(fac_num(s$mins), collapse = ", "))
        } else if (s$kind == "cols") {
          title <- "Step 2: subtract the smallest number of each column"
          note <- paste0("Column minima: ", paste(fac_num(s$mins), collapse = ", "))
        } else if (s$kind == "cover") {
          title <- paste0("Cover all zeros with the fewest lines: ", s$lines, " lines < ", n,
                          " -> not optimal yet")
          line_names <- c(if (any(s$rows)) paste("rows", paste(rownames(r$A)[s$rows], collapse = ", ")),
                          if (any(s$cols)) paste("columns", paste(colnames(r$A)[s$cols], collapse = ", ")))
          note <- paste0("Lines: ", paste(line_names, collapse = "; "),
                         ". Smallest uncovered number = ", fac_num(s$theta),
                         ": subtract it from the uncovered cells, add it where two lines cross.")
          styles[s$rows, ] <- FAC_LINE
          styles[, s$cols] <- FAC_LINE
          styles[s$rows, s$cols] <- FAC_CROSS
        } else {
          title <- paste0(n, " zeros can be chosen, one in every row and column -> optimal")
          note <- "Read the costs of the chosen cells from the ORIGINAL table (Step 0)."
          styles[r$chosen] <- FAC_BEST
        }
        blocks <- c(blocks, list(h5(title), p(note),
                                 fac_html_table(cells_of(s$A, r$M), styles, "Machine")))
      }
      do.call(tagList, blocks)
    })
  })
}
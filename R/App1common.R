# =====================================================================
# AGGREGATE PLANNING - COMMON PARTS
# Book examples, small helpers, plan accounting (costs) and the plot.
# Used by every other ap_ file, so source it first.
# =====================================================================

# ---------------------------------------------------------------------
# 0) BOOK EXAMPLES (load them from the "Data and costs" tab)
# ---------------------------------------------------------------------
ap_examples <- list(
  "Washing machine plant (class example)" = list(
    period = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug"),
    demand = c(420, 280, 460, 190, 310, 145, 110, 125),
    days   = c(22, 16, 23, 20, 21, 22, 21, 22),
    cH = 800, cF = 1250, cI = 8.5, cR = 75, rmode = "wd", cO = 0, cS = 0,
    W0 = 40, I0 = 200, IT = 100,
    kmode = "past", K = 0.3421, units = 520, workers = 38, kdays = 40,
    tr = list(W = 47, ot = "0", sc = "0")),    # 47 = smallest feasible W (no back orders)
  "Densepack (Nahmias Example 3.2)" = list(
    period = c("Jan", "Feb", "Mar", "Apr", "May", "Jun"),
    demand = c(1280, 640, 900, 1200, 2000, 1400),
    days   = c(20, 24, 18, 26, 22, 15),
    cH = 500, cF = 1000, cI = 80, cR = 0, rmode = "unit", cO = 0, cS = 0,
    W0 = 300, I0 = 500, IT = 600,
    kmode = "past", K = 0.14653, units = 245, workers = 76, kdays = 22,
    tr = list(W = 411, ot = "0", sc = "0")),   # smallest feasible W
  "Kitchen products (Problem 3.30)" = list(
    period = c("Jul", "Aug", "Sep"),
    demand = c(2400, 3000, 800),
    days   = c(23, 16, 20),
    cH = 500, cF = 1000, cI = 40, cR = 0, rmode = "unit", cO = 0, cS = 0,
    W0 = 30, I0 = 600, IT = 800,
    kmode = "direct", K = 2, units = 0, workers = 0, kdays = 0,
    tr = list(W = 62, ot = "0", sc = "0")),    # smallest feasible W
  "Three-year plan (transportation example)" = list(
    period = c("Year 1", "Year 2", "Year 3"),
    demand = c(1500, 2200, 1300),
    days   = c(250, 250, 250),
    cH = 0, cF = 0, cI = 4, cR = 80, rmode = "unit", cO = 100, cS = 140,
    W0 = 10, I0 = 200, IT = 0,
    kmode = "direct", K = 0.48, units = 0, workers = 0, kdays = 0,
    tr = list(W = 10, ot = "80", sc = "500"))   # 0.48 x 250 x 10 = 1,200 units RT
)


# ---------------------------------------------------------------------
# 1) SMALL HELPERS
# ---------------------------------------------------------------------
ap_num0 <- function(x) if (is.null(x) || length(x) == 0 || is.na(x)) 0 else x

# Round workers up. As in the book, 46.00 counts as 46 (a shortfall below
# 0.01 worker is ignored).
ap_wceil <- function(x) ceiling(round(x, 2) - 1e-9)

# Whole workers make whole units (the class tables round production).
ap_units <- function(x, whole) if (whole) round(x) else x

# Net demand: subtract I0 from the first period, add I_T to the last one.
ap_net_demand <- function(D, I0, IT) {
  Dn <- D
  Dn[1] <- Dn[1] - I0
  Dn[length(Dn)] <- Dn[length(Dn)] + IT
  Dn
}

# Show a problem ONCE in a red box (output "check"); the outputs that use the
# returned reactive stay empty instead of repeating the same message.
# Warning box when overtime or subcontracting can be used but its unit cost
# (Data and costs tab) is 0: the model would then treat it as free.
ap_zero_cost_warning <- function(cost, ot_used, sc_used) {
  msg <- c(if (ot_used && cost$O <= 0)
             "Overtime is allowed, but the overtime cost per unit is 0 in the Data and costs tab, so overtime is treated as free.",
           if (sc_used && cost$S <= 0)
             "Subcontracting is allowed, but the subcontracting cost per unit is 0 in the Data and costs tab, so subcontracting is treated as free.")
  if (length(msg))
    div(class = "alert alert-warning", strong("Warning: "), lapply(msg, tags$div),
        "Enter the cost in the Data and costs tab if this is not intended.")
}

ap_guard <- function(res, output) {
  output$check <- renderUI({
    msg <- tryCatch({ res(); "" }, error = function(e) conditionMessage(e))
    if (nzchar(msg)) div(class = "alert alert-danger", style = "font-size:15px;", msg)
  })
  reactive({
    r <- tryCatch(res(), error = function(e) NULL)
    req(r)
    r
  })
}

ap_num <- function(x, digits = 2) {
  x[!is.na(x) & abs(x) < 1e-9] <- 0
  out <- formatC(x, format = "f", digits = digits, big.mark = ",")
  is_whole <- !is.na(x) & abs(x - round(x)) < 1e-9
  out[is_whole] <- formatC(round(x[is_whole]), format = "d", big.mark = ",")
  out
}

ap_money <- function(x) paste0(ifelse(x < -0.005, "-$", "$"), formatC(abs(x), format = "f", digits = 2, big.mark = ","))

ap_show <- function(df) {
  for (j in seq_along(df)) if (is.numeric(df[[j]])) df[[j]] <- ap_num(df[[j]])
  df
}

# One number for every period, or one number per period ("80" or "80, 90, 100")
ap_parse_vec <- function(txt, nT, what) {
  x <- suppressWarnings(as.numeric(trimws(strsplit(as.character(txt), ",")[[1]])))
  if (length(x) == 1) x <- rep(x, nT)
  validate(need(length(x) == nT && !anyNA(x) && all(x >= 0),
                paste0(what, ": enter one number, or one number per period separated by commas.")))
  x
}

# "Jan-Mar: 46, Apr-May: 36, ..." for a workforce vector
ap_levels_text <- function(p, W, max_runs = 4) {
  r <- rle(round(W, 2))
  if (length(r$values) > max_runs) return("changes every period")
  ends <- cumsum(r$lengths); starts <- ends - r$lengths + 1
  lab <- ifelse(starts == ends, p$names[starts], paste0(p$names[starts], "-", p$names[ends]))
  paste0(lab, ": ", ap_num(r$values), collapse = ", ")
}


# ---------------------------------------------------------------------
# 2) PLAN ACCOUNTING (used by every method)
#    Inventory is the real end-of-period stock: I_t = I0 + cum(P + S - D).
#    Holding is charged on it, so I_T is charged once (book rule) and I0
#    carries no cost.
# ---------------------------------------------------------------------
ap_plan <- function(p, W = NULL, P = NULL, O = 0, U = 0, S = 0, whole = FALSE) {
  nT <- length(p$D); cs <- p$cost
  if (is.null(P)) P <- ap_units(p$K * p$n * W, whole)
  O <- rep_len(O, nT); U <- rep_len(U, nT); S <- rep_len(S, nT)
  I <- p$I0 + cumsum(P + S - p$D)
  
  if (is.null(W)) {                       # capacities entered as units: no workforce
    hired <- fired <- rep(0, nT)
    regular <- (if (cs$rmode == "unit") cs$R else cs$R / p$K) * sum(P - O)
  } else {
    Wprev <- c(p$W0, W[-nT])
    hired <- pmax(W - Wprev, 0)
    fired <- pmax(Wprev - W, 0)
    regular <- if (cs$rmode == "unit") cs$R * sum(P - O) else cs$R * sum(p$n * W)
  }
  
  costs <- c("Hiring" = cs$H * sum(hired), "Firing" = cs$F * sum(fired),
             "Holding" = cs$I * sum(pmax(I, 0)), "Regular time" = regular,
             "Overtime" = cs$O * sum(O), "Idle time" = cs$U * sum(U),
             "Subcontracting" = cs$S * sum(S))
  costs <- c(costs, "Total" = sum(costs))
  
  tab <- data.frame(Period = p$names, Days = p$n, Demand = p$D,
                    "Net demand" = p$Dn, check.names = FALSE)
  if (!is.null(W)) { tab$Workers <- W; tab$Hired <- hired; tab$Fired <- fired }
  tab$Production <- P
  if (any(O > 1e-9)) tab[["of which overtime"]] <- O
  if (any(U > 1e-9)) tab[["Idle (units)"]] <- U
  if (any(S > 1e-9)) tab$Subcontracted <- S
  tab$Inventory <- I
  tab[["Cum. production"]] <- cumsum(P + S)
  tab[["Cum. net demand"]] <- cumsum(p$Dn)
  
  list(table = tab, costs = costs, W = W, P = P, S = S, I = I, cum = cumsum(P + S))
}

# Cost of each item, plans side by side (rows that are zero everywhere are dropped)
ap_cost_compare <- function(...) {
  cl <- list(...)
  items <- names(cl[[1]])
  used <- Reduce(`|`, lapply(cl, function(x) abs(x) > 1e-9))
  keep <- items %in% c("Hiring", "Firing", "Holding", "Total") | used
  out <- data.frame(Item = items[keep], check.names = FALSE)
  for (nm in names(cl)) out[[nm]] <- ap_money(cl[[nm]][keep])
  out
}

# Cumulative production vs cumulative net demand
ap_cum_plot <- function(p, series, main) {
  nT <- length(p$Dn); x <- seq_len(nT); cumD <- cumsum(p$Dn)
  cols <- c("#1f77b4", "#ff7f0e", "#2ca02c", "#9467bd")
  yr <- range(c(0, cumD, unlist(series)))
  par(mar = c(6, 5, 3, 1))
  plot(x, cumD, type = "b", pch = 16, lwd = 2, ylim = c(yr[1], yr[2] * 1.05),
       xaxt = "n", xlab = "", ylab = "Cumulative units", main = main)
  axis(1, at = x, labels = p$names, las = 2)
  for (i in seq_along(series))
    graphics::lines(x, series[[i]], type = "b", pch = 1, lwd = 2, lty = i + 1, col = cols[i])
  legend("topleft", bty = "n", lwd = 2,
         legend = c("Cumulative net demand", names(series)),
         col = c("black", cols[seq_along(series)]),
         pch = c(16, rep(1, length(series))), lty = c(1, seq_along(series) + 1))
}
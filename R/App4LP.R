# Aggregate planning as a linear program (Nahmias, Section 3.5)
# Variables in each period t: W (workers), H (hired), F (fired), P (production),
#                             I (inventory), O (overtime units), U (idle units), S (subcontracted units)
#
#   min  sum_t  cH*H + cF*F + cI*I + regular-time cost + cO*O + cU*U + cS*S
#   s.t. W_t = W_(t-1) + H_t - F_t                 (workforce balance)
#        P_t = K*n_t*W_t + O_t - U_t               (production)
#        I_t = I_(t-1) + P_t + S_t - D_t           (inventory balance, no back orders)
#        I_T >= I_end                              (required ending inventory)
#        all variables >= 0
#
# Note: D is the ORIGINAL demand (not net demand), because I_0 is already
# in the inventory balance and I_end is its own constraint.
# Using net demand here as well would count I_0 and I_end twice.

library(lpSolve)

solve_ap_lp <- function(D, n, K, W0, I0, I_end,
                        cH, cF, cI, cR, cR_per = c("worker_day", "unit"),
                        cO = 0, cU = 0, cS = 0,
                        allow_O = FALSE, allow_U = FALSE, allow_S = FALSE,
                        no_firing = FALSE, W_fixed = NULL) {
  cR_per <- match.arg(cR_per)
  Tn <- length(D)
  vars <- c("W", "H", "F", "P", "I", "O", "U", "S")
  nv <- length(vars)
  col <- function(v, t) (t - 1) * nv + match(v, vars)   # column of variable v in period t

  # ---- objective ----
  obj <- numeric(Tn * nv)
  for (t in 1:Tn) {
    obj[col("H", t)] <- cH
    obj[col("F", t)] <- cF
    obj[col("I", t)] <- cI
    obj[col("O", t)] <- cO
    obj[col("U", t)] <- cU
    obj[col("S", t)] <- cS
    if (cR_per == "worker_day") {
      obj[col("W", t)] <- cR * n[t]             # payroll: cR per worker per day
    } else {
      obj[col("W", t)] <- cR * K * n[t]         # cR per regular-time unit = K n_t W_t - U_t
      obj[col("U", t)] <- cU - cR
    }
  }

  # ---- constraints ----
  A <- NULL; dir <- NULL; rhs <- NULL
  add <- function(coefs, d, r) {
    row <- numeric(Tn * nv)
    for (nm in names(coefs)) row[as.integer(nm)] <- coefs[[nm]]
    A   <<- rbind(A, row)
    dir <<- c(dir, d)
    rhs <<- c(rhs, r)
  }
  cf <- function(...) {  # helper: cf(col1, a1, col2, a2, ...) -> named list
    x <- list(...)
    setNames(x[seq(2, length(x), 2)], unlist(x[seq(1, length(x), 2)]))
  }

  for (t in 1:Tn) {
    # (A) workforce balance: W_t - W_(t-1) - H_t + F_t = 0   (t = 1: right side is W0)
    if (t == 1) add(cf(col("W", t), 1, col("H", t), -1, col("F", t), 1), "=", W0)
    else        add(cf(col("W", t), 1, col("W", t - 1), -1, col("H", t), -1, col("F", t), 1), "=", 0)

    # (B) production: P_t - K n_t W_t - O_t + U_t = 0
    add(cf(col("P", t), 1, col("W", t), -K * n[t], col("O", t), -1, col("U", t), 1), "=", 0)

    # (C) inventory: I_t - I_(t-1) - P_t - S_t = -D_t   (t = 1: right side is I0 - D_1)
    if (t == 1) add(cf(col("I", t), 1, col("P", t), -1, col("S", t), -1), "=", I0 - D[t])
    else        add(cf(col("I", t), 1, col("I", t - 1), -1, col("P", t), -1, col("S", t), -1), "=", -D[t])

    # options that are switched off: the variable must be 0
    if (!allow_O) add(cf(col("O", t), 1), "=", 0)
    if (!allow_U) add(cf(col("U", t), 1), "=", 0)
    if (!allow_S) add(cf(col("S", t), 1), "=", 0)
    if (no_firing) add(cf(col("F", t), 1), "=", 0)

    # second solve with whole workers: W_t is fixed
    if (!is.null(W_fixed)) add(cf(col("W", t), 1), "=", W_fixed[t])
  }
  # (E) ending inventory
  add(cf(col("I", Tn), 1), ">=", I_end)

  sol <- lp("min", obj, A, dir, rhs)
  if (sol$status != 0) return(list(feasible = FALSE))

  x <- matrix(sol$solution, nrow = Tn, byrow = TRUE, dimnames = list(NULL, vars))
  # Keep the exact numbers here. Round only when showing the table (round(plan, 2)).
  # If you round first, 46.0025 becomes 46.00 and ceiling() gives 46 instead of 47
  # -> not enough capacity in March -> "No feasible plan".
  list(feasible = TRUE, cost = sol$objval, plan = x)
}

# Fractional LP, then whole workers (round W up and solve again with W fixed)
solve_ap_lp_whole <- function(...) {
  frac <- solve_ap_lp(...)
  if (!frac$feasible) return(list(fractional = frac, whole = list(feasible = FALSE)))
  W_up  <- ceiling(frac$plan[, "W"] - 1e-6)   # 1e-6: so that 46.0000001 stays 46
  whole <- solve_ap_lp(..., W_fixed = W_up)
  list(fractional = frac, whole = whole)
}

# ---------------- test with the class example (washing machine plant) ----------------
if (sys.nframe() == 0) {
  D <- c(420, 280, 460, 190, 310, 145, 110, 125)
  n <- c(22, 16, 23, 20, 21, 22, 21, 22)
  K <- 520 / (38 * 40)

  res <- solve_ap_lp_whole(D = D, n = n, K = K, W0 = 40, I0 = 200, I_end = 100,
                           cH = 800, cF = 1250, cI = 8.5, cR = 75, cR_per = "worker_day")
  cat("Fractional cost:", round(res$fractional$cost, 2), "\n"); print(round(res$fractional$plan, 2))
  cat("\nWhole-worker cost:", round(res$whole$cost, 2), "\n");  print(round(res$whole$plan, 2))

  res2 <- solve_ap_lp_whole(D = D, n = n, K = K, W0 = 40, I0 = 200, I_end = 100,
                            cH = 800, cF = 1250, cI = 8.5, cR = 75, cR_per = "worker_day",
                            allow_U = TRUE)
  cat("\nWith idle time: fractional", round(res2$fractional$cost, 2),
      " whole", round(res2$whole$cost, 2), "\n")
}

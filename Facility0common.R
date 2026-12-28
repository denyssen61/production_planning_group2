# =====================================================================
# FACILITY LAYOUT AND LOCATION - COMMON PARTS
# Reading the tables typed in the text boxes, number formatting and an
# HTML table that can colour single cells. Used by every Layout* and
# Location* file.
# =====================================================================

# Cell colours
FAC_BEST  <- "background-color:#ffd166;font-weight:bold;"   # highlighted / chosen cell
FAC_LINE  <- "background-color:#dbe6f3;"                    # covered by one line
FAC_CROSS <- "background-color:#f4a261;"                    # covered by two lines

# NA / NULL safe number (0 when the input is empty)
fac0 <- function(x) if (is.null(x) || length(x) == 0 || is.na(x)) 0 else x

# Numbers: no decimals for whole numbers, thousands separated by commas
fac_num <- function(x, digits = 2) {
  out <- formatC(x, format = "f", digits = digits, big.mark = ",")
  # is.finite(): Inf, -Inf, NA and NaN are never "whole" (Inf - round(Inf) is NaN,
  # which would put NA into the index below and stop the app)
  whole <- is.finite(x) & abs(x - round(x)) < 1e-9
  out[whole] <- formatC(round(x[whole]), format = "d", big.mark = ",")
  out[is.na(x)] <- ""
  if (is.matrix(x)) out <- matrix(out, nrow(x), ncol(x), dimnames = dimnames(x))
  out
}

fac_show <- function(df, digits = 2) {
  for (j in seq_along(df)) if (is.numeric(df[[j]])) df[[j]] <- fac_num(df[[j]], digits)
  df
}

# A table typed in a text box: first line = column names, one row per line,
# values separated by commas.
fac_read_table <- function(txt, what) {
  df <- tryCatch(utils::read.csv(text = txt, header = TRUE, check.names = FALSE,
                                 stringsAsFactors = FALSE, strip.white = TRUE,
                                 colClasses = "character"),
                 error = function(e) NULL)
  validate(need(!is.null(df) && nrow(df) >= 1 && ncol(df) >= 2,
                paste0(what, ": could not read the table. Put the column names on the first line, ",
                       "one row per line and commas between the values.")))
  df
}

# A matrix with row names in the first column. "-" or an empty cell = 0.
# With allow_M = TRUE, "M" marks a cell that is not allowed.
fac_read_matrix <- function(txt, what, allow_M = FALSE, square = TRUE) {
  df <- fac_read_table(txt, what)
  m0 <- as.matrix(df[, -1, drop = FALSE]); nr <- nrow(m0); nc <- ncol(m0)
  vals <- matrix(trimws(m0), nr, nc)
  vals[is.na(vals) | !grepl("[0-9A-Za-z]", vals)] <- "0"
  isM <- matrix(toupper(vals) == "M", nr, nc)
  validate(need(allow_M || !any(isM), paste0(what, ": M is not allowed in this table.")))
  vals[isM] <- NA
  num <- matrix(suppressWarnings(as.numeric(vals)), nr, nc,
                dimnames = list(df[[1]], names(df)[-1]))
  validate(need(!any(is.na(num) & !isM),
                paste0(what, ": every cell must be a number", if (allow_M) " or M",
                       " (use - or leave it empty for zero).")))
  if (square) validate(need(nrow(num) == ncol(num),
                            paste0(what, ": the table needs as many rows as columns.")))
  list(x = num, M = isM)
}

# Rows of points: a name and some numbers, e.g. cols = c("x", "y", "w")
fac_read_points <- function(txt, what, cols) {
  df <- fac_read_table(txt, what)
  validate(need(ncol(df) >= 1 + length(cols),
                paste0(what, ": each row needs a name and ", length(cols), " numbers.")))
  out <- data.frame(name = df[[1]], stringsAsFactors = FALSE)
  for (k in seq_along(cols)) {
    v <- suppressWarnings(as.numeric(df[[k + 1]]))
    validate(need(!anyNA(v), paste0(what, ": the column '", names(df)[k + 1], "' must contain numbers.")))
    out[[cols[k]]] <- v
  }
  out
}

# HTML table from a character matrix (with row and column names).
# styles: a matrix of the same size with CSS for single cells ("" = none).
fac_html_table <- function(cells, styles = NULL, corner = "") {
  head <- tags$tr(tags$th(corner),
                  lapply(colnames(cells), function(h) tags$th(h, style = "text-align:right;")))
  body <- lapply(seq_len(nrow(cells)), function(i) {
    tags$tr(tags$th(rownames(cells)[i]),
            lapply(seq_len(ncol(cells)), function(j) {
              st <- "text-align:right;"
              if (!is.null(styles) && nzchar(styles[i, j])) st <- paste0(st, styles[i, j])
              tags$td(cells[i, j], style = st)
            }))
  })
  tags$table(class = "table table-condensed table-bordered", style = "width:auto;",
             tags$thead(head), tags$tbody(body))
}

# A matrix with a "Total" column and a "Total" row added
fac_with_totals <- function(m) {
  out <- rbind(cbind(m, Total = rowSums(m)), Total = c(colSums(m), sum(m)))
  dimnames(out) <- list(c(rownames(m), "Total"), c(colnames(m), "Total"))
  out
}
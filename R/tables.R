#' Lay out estimates as a table
#'
#' Turns the result of [estimate_table()] into a data frame with one row per row group and one
#' column per column group.
#'
#' @param x Result of [estimate_table()] or [add_estimates()].
#' @param value What to show: `"estimate"`, `"se"`, `"rse"`, `"moe"`, `"N"` or `"weighted_N"`.
#' @param year,variable Which year and which analysis variable to show. The default is the last year
#'   and the first variable.
#' @return A data frame. The first column, `group`, has the row labels. When there are several row variables, a
#'   column `row_var` before it says which one each row belongs to.
#' @examples
#' x <- estimate_table(acs_example, rows = "SEX", statistic = "mean", variable = "AGEP")
#' as_grid(x)
#' as_grid(x, "N")
#' @export
as_grid <- function(x, value = c("estimate", "se", "rse", "moe", "N", "weighted_N"),
                    year = NULL, variable = NULL) {
  value <- match.arg(value)
  layout_grid(x, as.data.frame(x)[[value]], year, variable)
}

# Put `values`, one per row of x, into the table's cells
layout_grid <- function(x, values, year = NULL, variable = NULL) {
  if (!inherits(x, "survey_estimates")) {
    stop("`x` must be a result of estimate_table() or add_estimates().", call. = FALSE)
  }
  if (is.null(year)) year <- if (all(is.na(x$year))) NA else max(x$year)
  if (is.null(variable)) variable <- x$variable[1]
  pick <- x$year %in% year & x$variable %in% variable
  if (!any(pick)) stop("There are no results for that year and variable.", call. = FALSE)

  rows <- attr(x, "row_levels")
  cols <- attr(x, "col_levels")
  # Drop groups with no cell in this year
  rows <- rows[paste(rows$var, rows$level) %in% paste(x$row_var, x$row)[pick], ]
  cols <- cols[paste(cols$var, cols$level) %in% paste(x$col_var, x$col)[pick], ]

  i <- match(paste(x$row_var, x$row)[pick], paste(rows$var, rows$level))
  j <- match(paste(x$col_var, x$col)[pick], paste(cols$var, cols$level))
  m <- matrix(values[0][NA_integer_], nrow(rows), nrow(cols))
  m[cbind(i, j)] <- values[pick]

  labels <- cols$level
  repeated <- labels %in% labels[duplicated(labels)]
  labels[repeated] <- paste0(cols$var[repeated], ": ", labels[repeated])
  grid <- data.frame(group = rows$level, m, check.names = FALSE, stringsAsFactors = FALSE)
  names(grid) <- c("group", labels)
  if (length(setdiff(unique(rows$var), "(total)")) > 1) {
    grid <- data.frame(row_var = ifelse(rows$var == "(total)", "", rows$var), grid, check.names = FALSE)
  }
  grid
}

#' Add two tables of independent estimates
#'
#' Adds matching cells of two tables that come from independent samples. The standard error is
#' the square root of the sum of the squared standard errors. The Arizona postsecondary
#' attainment table is made this way: the share with a degree from the ACS plus the share with a certificate or license and no
#' degree from the CPS.
#'
#' Cells match when they have the same year, row label and column label. Cells found in only one table are
#' dropped. The sum of two proportions from different samples can be larger than 1.
#'
#' @param a,b Results of [estimate_table()], each with one analysis variable.
#' @param label Name of the new estimate.
#' @return A `survey_estimates` data frame. The columns that end in `_a` and `_b` have the two parts. `N` is the smaller
#'   of the two N. The relative standard error flag is also set when either part has it.
#' @examples
#' degree <- estimate_table(
#'   acs_example, statistic = "mean", variable = "Degree", filter = "AGEP >= 25 & AGEP <= 64",
#'   mutate = "Degree = as.numeric(SCHL >= 20)"
#' )
#' certificate <- estimate_table(
#'   cps_example, statistic = "mean", variable = "CertNoDegree",
#'   design = design_cps_gvf(), filter = "AGE >= 25 & AGE <= 64",
#'   mutate = "CertNoDegree = as.numeric(PROFCERT == 2 & EDUC < 91)"
#' )
#' add_estimates(degree, certificate, label = "Degree or certificate")
#' @export
add_estimates <- function(a, b, label = "Sum") {
  for (x in list(a, b)) {
    if (!inherits(x, "survey_estimates")) stop("Both tables must be results of estimate_table().", call. = FALSE)
    if (length(unique(x$variable)) != 1) stop("Each table must have one analysis variable.", call. = FALSE)
  }
  if (!identical(isTRUE(attr(a, "proportion")), isTRUE(attr(b, "proportion")))) {
    stop("One table has proportions and the other does not, so they cannot be added.", call. = FALSE)
  }
  key <- function(x) paste(x$year, x$row, x$col, sep = "\r")
  i <- which(!duplicated(key(a)))                       # a label can be in two row variables; use the first
  j <- match(key(a)[i], key(b))
  i <- i[!is.na(j)]
  j <- j[!is.na(j)]
  if (length(i) == 0) stop("The tables have no cells with the same year, row label and column label.", call. = FALSE)
  da <- as.data.frame(a)[i, ]
  db <- as.data.frame(b)[j, ]

  out <- data.frame(
    year = da$year, variable = label,
    row_var = da$row_var, row = da$row, col_var = da$col_var, col = da$col,
    estimate = da$estimate + db$estimate,
    se = sqrt(da$se^2 + db$se^2),
    N = pmin(da$N, db$N),
    weighted_N = NA_real_
  )
  out$rse <- ifelse(out$estimate == 0, NA, out$se / abs(out$estimate))
  z <- if (attr(a, "conf_level") == 0.90) 1.645 else stats::qnorm(1 - (1 - attr(a, "conf_level")) / 2)
  out$moe <- z * out$se
  out <- add_flags(out, isTRUE(attr(a, "proportion")))
  out$flag_rse <- out$flag_rse | da$flag_rse | db$flag_rse
  for (v in c("estimate", "se", "N", "weighted_N")) {
    out[[paste0(v, "_a")]] <- da[[v]]
    out[[paste0(v, "_b")]] <- db[[v]]
  }
  first <- c("year", "variable", "row_var", "row", "col_var", "col",
             "estimate", "se", "rse", "moe", "N", "weighted_N")
  out <- out[, c(first, setdiff(names(out), first))]

  structure(
    out,
    class = c("survey_estimates", "data.frame"),
    statistic = attr(a, "statistic"),
    proportion = attr(a, "proportion"),
    conf_level = attr(a, "conf_level"),
    design = paste0("Sum of two independent samples: (a) ", attr(a, "design"), "; (b) ", attr(b, "design")),
    monthly_average = FALSE,
    filter = NULL,
    row_levels = attr(a, "row_levels"),
    col_levels = attr(a, "col_levels"),
    recipe = list(kind = "sum", a = attr(a, "recipe"), b = attr(b, "recipe"), label = label)
  )
}

#' @export
print.survey_estimates <- function(x, ...) {
  shown_year <- if (all(is.na(x$year))) NULL else max(x$year)
  cat("<survey_estimates> ", nrow(x), " cells", sep = "")
  if (!is.null(shown_year)) cat(", years: ", paste(unique(x$year), collapse = ", "), sep = "")
  cat("\nStatistic: ", describe_statistic(x), "\nStandard errors: ", attr(x, "design"), "\n", sep = "")
  if (!is.null(attr(x, "filter"))) cat("Records included: ", attr(x, "filter"), "\n", sep = "")
  cat("\nEstimates for ", x$variable[1], if (!is.null(shown_year)) paste0(", ", shown_year), ":\n", sep = "")
  grid <- as_grid(x)
  numbers <- vapply(grid, is.numeric, logical(1))
  grid[numbers] <- lapply(grid[numbers], signif, 4)
  print(grid, row.names = FALSE)
  cat("\nUse as_grid() for other values, years and variables. Each cell's SE, N and flags are columns of this object.\n")
  invisible(x)
}

describe_statistic <- function(x) {
  s <- attr(x, "statistic")
  if (s == "quantile") return(paste0("quantile (", attr(x, "prob"), ")"))
  if (s == "ratio") return(paste("ratio to", attr(x, "denominator")))
  if (s == "mean" && isTRUE(attr(x, "proportion"))) return("proportion")
  if (s == "percent") return("proportion in each category")
  if (s == "function") return("user's function")
  s
}

#' Lay out estimates as a table
#'
#' Turns the result of [estimate_table()] into a data frame with one row per row group and one
#' column per column group.
#'
#' @param x Result of [estimate_table()] or [add_estimates()].
#' @param value What to show: `"estimate"`, `"se"`, `"ci_lower"`, `"ci_upper"`, `"rse"`, `"moe"`, `"deff"`, `"N"`,
#'   `"weighted_N"` or `"N_clusters"`.
#' @param year,variable Which year and which analysis variable to show. The default is the last year
#'   and the first variable.
#' @return A data frame. The first column, `group`, has the row labels. When there are several row variables, a
#'   column `row_var` before it says which one each row belongs to.
#' @examples
#' # Median personal income by education, from the raw SCHL codes
#' x <- estimate_table(
#'   acs_example, rows = "Education", statistic = "median", variable = "PINCP",
#'   design = design_acs(), year = "YEAR", filter = "AGEP >= 25 & AGEP <= 64",
#'   mutate = "
#'     # SCHL 1 to 15: no diploma; 16 to 19: diploma, GED or some college; 20 and up: a degree
#'     Education = factor(
#'       case_when(
#'         SCHL <= 15 ~ 'No high school diploma',
#'         SCHL <= 19 ~ 'Diploma or some college',
#'         SCHL >= 20 ~ 'Associate degree or higher'
#'       ),
#'       levels = c('No high school diploma', 'Diploma or some college', 'Associate degree or higher')
#'     )
#'   "
#' )
#' as_grid(x)
#' as_grid(x, "N")
#' as_grid(x, year = 2023)
#' @export
as_grid <- function(x, value = c("estimate", "se", "ci_lower", "ci_upper", "rse", "moe", "deff", "N", "weighted_N",
                                 "N_clusters"),
                    year = NULL, variable = NULL) {
  value <- match.arg(value)
  values <- as.data.frame(x)[[value]]
  if (is.null(values)) stop("These results have no ", value, ".", call. = FALSE)
  layout_grid(x, values, year, variable)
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

#' Add or subtract two tables of independent estimates
#'
#' Combines matching cells of two tables that come from independent samples, such as two surveys or two years of
#' one survey. The standard error is the square root of the sum of the squared standard errors, for a sum and for a
#' difference.
#'
#' Cells match when they have the same row label, column label and year. When each table has a single year, the
#' years need not match: that is how two years are subtracted, or two surveys of different years added. Cells found
#' in only one table are dropped. The sum of two proportions from different samples can be larger than 1.
#'
#' @param a,b Results of [estimate_table()], each with one analysis variable.
#' @param label Name of the new estimate.
#' @param operation `"sum"` for a + b, or `"difference"` for a - b.
#' @return A `survey_estimates` data frame. The columns that end in `_a` and `_b` have the two parts. `N` is the smaller
#'   of the two N. The relative standard error flag is also set when either part has it.
#' @examples
#' # Share with a bachelor's degree, and share with an associate degree, from one sample.
#' # Both are from the same sample, so for a real sum use one 0/1 variable instead;
#' # this example shows the mechanics with two years, which are independent samples.
#' make <- function(yr) estimate_table(
#'   acs_example, cols = "SEX", statistic = "mean", variable = "Degree", design = design_acs(),
#'   filter = paste("AGEP >= 25 & YEAR ==", yr), mutate = "Degree = as.numeric(SCHL >= 20)"
#' )
#' change <- add_estimates(make(2024), make(2023), label = "Change from 2023 to 2024",
#'                         operation = "difference")
#' as_grid(change)
#' as_grid(change, "se")
#' @export
add_estimates <- function(a, b, label = "Sum", operation = c("sum", "difference")) {
  operation <- match.arg(operation)
  for (x in list(a, b)) {
    if (!inherits(x, "survey_estimates")) stop("Both tables must be results of estimate_table().", call. = FALSE)
    if (length(unique(x$variable)) != 1) stop("Each table must have one analysis variable.", call. = FALSE)
  }
  if (!identical(isTRUE(attr(a, "proportion")), isTRUE(attr(b, "proportion"))) ||
      !identical(isTRUE(attr(a, "percent")), isTRUE(attr(b, "percent")))) {
    stop("One table has proportions or percents and the other does not, so they cannot be combined.", call. = FALSE)
  }
  # Match years, unless each table has one year (such as two years to subtract)
  single <- length(unique(a$year)) == 1 && length(unique(b$year)) == 1
  by_year <- !single
  key <- function(x) paste(if (by_year) x$year else "", x$row, x$col, sep = "\r")
  i <- which(!duplicated(key(a)))                       # a label can be in two row variables; use the first
  j <- match(key(a)[i], key(b))
  i <- i[!is.na(j)]
  j <- j[!is.na(j)]
  if (length(i) == 0) stop("The tables have no cells with the same row label, column label and year.", call. = FALSE)
  da <- as.data.frame(a)[i, ]
  db <- as.data.frame(b)[j, ]
  sign <- if (operation == "sum") 1 else -1

  out <- data.frame(
    year = if (by_year || identical(a$year[1], b$year[1])) da$year else NA, variable = label,
    row_var = da$row_var, row = da$row, col_var = da$col_var, col = da$col,
    estimate = da$estimate + sign * db$estimate,
    se = sqrt(da$se^2 + db$se^2),
    N = pmin(da$N, db$N),
    weighted_N = NA_real_
  )
  conf_level <- attr(a, "conf_level")
  z <- stats::qnorm(1 - (1 - conf_level) / 2)
  out$moe <- z * out$se
  out$ci_lower <- out$estimate - out$moe
  out$ci_upper <- out$estimate + out$moe
  out$rse <- ifelse(out$estimate == 0, NA, out$se / abs(out$estimate))
  out$deff <- NA_real_
  pct <- isTRUE(attr(a, "percent"))
  out <- add_flags(out, (isTRUE(attr(a, "proportion")) || pct) && operation == "sum", scale = if (pct) 100 else 1)
  out$flag_rse <- out$flag_rse | da$flag_rse | db$flag_rse
  for (v in c("year", "estimate", "se", "N", "weighted_N")) {
    out[[paste0(v, "_a")]] <- da[[v]]
    out[[paste0(v, "_b")]] <- db[[v]]
  }
  if (by_year || identical(a$year[1], b$year[1])) out$year_a <- out$year_b <- NULL
  first <- c("year", "variable", "row_var", "row", "col_var", "col",
             "estimate", "se", "ci_lower", "ci_upper", "rse", "moe", "deff", "N", "weighted_N")
  out <- out[, c(first, setdiff(names(out), first))]
  rownames(out) <- NULL

  structure(
    out,
    class = c("survey_estimates", "data.frame"),
    statistic = attr(a, "statistic"),
    proportion = attr(a, "proportion"),
    percent = attr(a, "percent"),
    conf_level = conf_level,
    ci_method = "wald",
    design = paste0(if (operation == "sum") "Sum" else "Difference", " of two independent samples: (a) ",
                    attr(a, "design"), "; (b) ", attr(b, "design")),
    filter = NULL,
    row_levels = attr(a, "row_levels"),
    col_levels = attr(a, "col_levels"),
    recipe = list(kind = "sum", a = attr(a, "recipe"), b = attr(b, "recipe"), label = label, operation = operation)
  )
}

#' @export
print.survey_estimates <- function(x, ...) {
  shown_year <- if (all(is.na(x$year))) NULL else max(x$year)
  cat("<survey_estimates> ", nrow(x), " cells", sep = "")
  if (!is.null(shown_year)) cat(", years: ", paste(unique(x$year), collapse = ", "), sep = "")
  cat("\nStatistic: ", describe_statistic(x), "\nStandard errors: ", attr(x, "design"), "\n", sep = "")
  filter <- filter_label(attr(x, "filter"))
  if (!is.null(filter)) cat("Records included: ", filter, "\n", sep = "")
  cat("\nEstimates for ", x$variable[1], if (!is.null(shown_year)) paste0(", ", shown_year), ":\n", sep = "")
  grid <- as_grid(x)
  numbers <- vapply(grid, is.numeric, logical(1))
  grid[numbers] <- lapply(grid[numbers], signif, 4)
  print(grid, row.names = FALSE)
  cat("\nas_grid() shows other values, years and variables. Each cell's SE, interval, N and flags are columns of",
      "this object.\n")
  invisible(x)
}

describe_statistic <- function(x) {
  s <- attr(x, "statistic")
  if (s == "quantile") return(paste0("quantile (", attr(x, "prob"), ")"))
  if (s == "ratio") return(paste("ratio to", attr(x, "denominator")))
  if (s == "mean" && isTRUE(attr(x, "proportion"))) return("proportion")
  if (s == "percent") return("proportion in each category")
  if (s == "row_proportion") return("row proportions: the share of each row group in each column group")
  if (s == "col_proportion") return("column proportions: the share of each column group in each row group")
  if (s == "row_percent") return("row percents: the percent of each row group in each column group")
  if (s == "col_percent") return("column percents: the percent of each column group in each row group")
  if (s == "function") return(paste0(attr(x, "statistic_code") %||% "a function", "()"))
  s
}

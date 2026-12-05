#' Make a table of survey estimates
#'
#' Runs [survey::svyby()] for every combination of a row variable, a column variable and a year,
#' and collects the results in one data frame. Every cell comes with its standard error,
#' relative standard error, margin of error, unweighted N, weighted N and information-only
#' flags. No cells are suppressed.
#'
#' @section Statistics:
#' | `statistic` | Result | 'survey' function |
#' |---|---|---|
#' | `"mean"` | Weighted mean. For a 0/1 or TRUE/FALSE variable this is a proportion | [survey::svymean()] |
#' | `"percent"` | Share in each category of a categorical variable | [survey::svymean()] |
#' | `"total"` | Weighted sum | [survey::svytotal()] |
#' | `"count"` | Number of people: the sum of the weights. No variable is needed | [survey::svytotal()] |
#' | `"median"`, `"quantile"` | Quantile of the weighted distribution, `qrule = "math"` | [survey::svyquantile()] |
#' | `"ratio"` | Weighted sum of `variable` divided by weighted sum of `denominator` | [survey::svyratio()] |
#' | a function | Whatever it estimates | Any function that works with [survey::svyby()], such as [survey::svyvar()] |
#'
#' With replicate weights, the standard error of a quantile comes from computing the quantile with each replicate weight
#' (`interval.type = "quantile"`).
#'
#' @section Missing values:
#' Records with a missing value in the analysis variable are left out of the cell and its N.
#' Records with a missing row or column group are left out of that variable's cells, but stay in the total.
#'
#' @section Flags:
#' The flags are information for your own decision about which cells to publish. They mark a
#' relative standard error of 0.25 or more, a proportion of 0.02 or less or 0.98 or more, a
#' standard error of zero, and fewer than 30 records.
#'
#' @param data A data frame with one row per survey record, or a design object from
#'   [survey::svydesign()] or [survey::svrepdesign()].
#' @param rows,cols Names of the variables that define the rows and columns. Several variables
#'   are stacked: each gets its own block of rows or columns.
#' @param statistic One of the statistics below, or a function.
#' @param variable Names of the variables to analyze. Each gets its own table.
#' @param denominator Name of the denominator variable for `"ratio"`.
#' @param design A description such as [design_acs()]. Not used when `data` is a design object.
#' @param filter Condition that selects the records to include, as text, such as
#'   `"AGEP >= 25 & AGEP <= 64"`. The design is made first and then subset, so the sample design stays whole.
#' @param mutate Mutate statements as text, applied first. See [apply_mutate()].
#' @param year Name of the survey year variable, or `NULL` for none. When `data` is a data
#'   frame, each year is treated as a separate sample with its own design.
#' @param row_total,col_total Labels for a row and a column with everyone, or `NULL` for none.
#' @param prob Quantile to estimate when `statistic = "quantile"`.
#' @param conf_level Confidence level for the margin of error. Census and BLS use 90 percent.
#' @param progress Optional function called with a fraction and a message as the work proceeds.
#' @param ... Passed to the 'survey' function when `statistic` is a function.
#' @return A data frame of class `survey_estimates` with one row per cell.
#' @seealso [as_grid()] to lay the cells out as a table, [write_estimates()] to save them, and
#'   [report_survey_estimation()] to do all of this in an app.
#' @examples
#' # acs_example is made-up data in the layout of the 2024 ACS PUMS person file
#' x <- estimate_table(
#'   acs_example,
#'   rows      = "Sex",
#'   cols      = "AgeGroup",
#'   statistic = "mean",
#'   variable  = "AABetter",
#'   design    = design_acs(),
#'   filter    = "AGEP >= 25",
#'   mutate    = "
#'     Sex      = if_else(SEX == 1, 'Male', 'Female'),
#'     AgeGroup = if_else(AGEP < 65, '25 to 64', '65 and over'),
#'     AABetter = as.numeric(SCHL >= 20)
#'   "
#' )
#' x
#' as_grid(x)
#' as_grid(x, "se")
#'
#' # The same cell, straight from the survey package
#' des <- as_survey_design(acs_example, design_acs())
#' survey::svymean(~I(SCHL >= 20), subset(des, AGEP >= 25))
#'
#' # Start from a design object, and use another function from the survey package
#' library(survey)
#' data(api)
#' schools <- svydesign(id = ~dnum, weights = ~pw, data = apiclus1, fpc = ~fpc)
#' as_grid(estimate_table(schools, rows = "stype", statistic = "mean", variable = "api00"))
#' as_grid(estimate_table(schools, rows = "stype", statistic = svyvar, variable = "api00"))
#' @export
estimate_table <- function(data, rows = NULL, cols = NULL,
                           statistic = c("mean", "percent", "total", "count", "median", "quantile", "ratio"),
                           variable = NULL, denominator = NULL,
                           design = design_acs(), filter = NULL, mutate = NULL,
                           year = "YEAR", row_total = "Total", col_total = "Total",
                           prob = 0.5, conf_level = 0.90, progress = NULL, ...) {
  data_name <- paste(deparse(substitute(data)), collapse = " ")
  fun_name <- paste(deparse(substitute(statistic)), collapse = " ")
  fun <- NULL
  if (is.function(statistic)) {
    fun <- statistic
    statistic <- "function"
  } else {
    statistic <- match.arg(statistic)
  }
  if (statistic == "median") prob <- 0.5

  # `ready` is the user's own design object, if there is one; `data` is always a data frame
  ready <- NULL
  if (inherits(data, c("survey.design", "svyrep.design"))) {
    ready <- data
    data <- ready$variables
    design <- new_design(method = "ready", weight = NULL,
                         label = paste("Design object from the survey package:", class(ready)[1]))
  }
  if (!is.null(mutate)) data <- apply_mutate(data, mutate)
  source <- attr(data, "stm_recipe")
  data <- as.data.frame(data)
  if (is.null(ready)) check_design(design, data)
  year_arg <- year
  if (!is.null(year) && !(year %in% names(data))) year <- NULL

  # What save_script() needs to make this table again. Arguments left at their defaults are not written.
  recipe <- list(
    kind = "table", source = source$source, source_note = source$note, mutate = source$mutate,
    data_name = data_name, ready = !is.null(ready),
    args = recipe_args(list(
      rows = rows, cols = cols,
      statistic = if (is.null(fun)) statistic else as.name(fun_name),
      variable = if (statistic != "count") variable, denominator = denominator,
      design = if (is.null(ready)) as.name(design$code),
      filter = if (!is.null(filter) && has_code(filter)) paste(filter, collapse = "\n"),
      year = if (!identical(year_arg, "YEAR")) year_arg %||% as.name("NULL"),
      row_total = if (!identical(row_total, "Total")) row_total %||% as.name("NULL"),
      col_total = if (!identical(col_total, "Total")) col_total %||% as.name("NULL"),
      prob = if (statistic == "quantile") prob,
      conf_level = if (conf_level != 0.90) conf_level,
      ...
    ))
  )

  if (statistic == "count") {
    data[[".everyone"]] <- 1
    variable <- ".everyone"
  }
  check_request(data, rows, cols, variable, denominator, statistic, design, row_total, col_total, prob)

  keep <- filter_rows(data, filter)
  if (!any(keep)) stop("The filter leaves no records.", call. = FALSE)

  row_sets <- group_sets(data, rows, row_total)
  # As in the Arizona attainment tables, the total is the last row and the first column
  col_sets <- group_sets(data, cols, col_total)
  col_sets <- col_sets[order(names(col_sets) != "(total)")]
  years <- if (is.null(year)) NA else sort(unique(data[[year]][keep]))

  jobs <- length(years) * length(row_sets) * length(col_sets) * length(variable)
  done <- 0
  out <- list()

  for (yr in years) {
    in_year <- if (is.na(yr)) rep(TRUE, nrow(data)) else data[[year]] %in% yr

    # A design holding only row numbers. The variables for each block are added in fit_block().
    if (is.null(ready)) {
      des <- as_survey_design(data[in_year, , drop = FALSE], design)
    } else {
      des <- ready
      in_year_or_all <- in_year
      in_year <- rep(TRUE, nrow(data))
    }
    use_year <- if (is.null(ready)) keep[in_year] else keep & in_year_or_all
    months <- if (design$method == "gvf") length(unique(data[[design$month]][in_year])) else 1
    gvf <- if (design$method == "gvf") gvf_setup(design, months, yr) else NULL

    for (v in variable) {
      for (r in names(row_sets)) {
        for (k in names(col_sets)) {
          done <- done + 1
          if (!is.null(progress)) {
            progress(done / jobs, paste(c(if (!is.na(yr)) yr, r, "by", k), collapse = " "))
          }
          cells <- fit_block(
            des, use_year, statistic, fun, prob,
            y = data[[v]][in_year],
            z = if (statistic == "ratio") data[[denominator]][in_year] else NULL,
            row = row_sets[[r]][in_year], col = col_sets[[k]][in_year], ...
          )
          if (is.null(cells)) next
          if (!is.null(gvf)) cells <- gvf_se(cells, gvf, statistic, months, row_total, col_total)

          cells$year <- yr
          cells$variable <- if (statistic == "count") "People" else if (statistic == "percent") paste0(v, ": ", cells$category) else v
          cells$category <- NULL
          cells$row_var <- r
          cells$col_var <- k
          out[[length(out) + 1]] <- cells
        }
      }
    }
  }

  out <- do.call(rbind, out)
  if (is.null(out)) stop("No cell has any records.", call. = FALSE)

  # Census and BLS print 1.645 for 90 percent
  z <- if (conf_level == 0.90) 1.645 else stats::qnorm(1 - (1 - conf_level) / 2)
  out$rse <- ifelse(out$estimate == 0, NA, out$se / abs(out$estimate))
  out$moe <- z * out$se

  proportion <- statistic == "percent" ||
    (statistic == "mean" && all(vapply(variable, function(v) is_binary(data[[v]][keep]), logical(1))))
  out <- add_flags(out, proportion)

  first <- c("year", "variable", "row_var", "row", "col_var", "col",
             "estimate", "se", "rse", "moe", "N", "weighted_N")
  out <- out[, c(first, setdiff(names(out), first))]
  rownames(out) <- NULL

  structure(
    out,
    class           = c("survey_estimates", "data.frame"),
    statistic       = statistic,
    prob            = prob,
    denominator     = denominator,
    proportion      = proportion,
    conf_level      = conf_level,
    design          = design$label,
    monthly_average = design$method == "gvf",
    filter          = filter,
    row_levels      = level_order(row_sets),
    col_levels      = level_order(col_sets),
    recipe          = recipe
  )
}

# Arguments as R code. Names hold code that is written as it is.
recipe_args <- function(args) {
  args <- args[!vapply(args, is.null, logical(1))]
  lapply(args, function(a) if (is.name(a)) as.character(a) else code_value(a))
}

# ---- Checks and groups --------------------------------------------------------------------

check_request <- function(data, rows, cols, variable, denominator, statistic, design,
                          row_total, col_total, prob) {
  unknown <- setdiff(c(rows, cols, variable, denominator), names(data))
  if (length(unknown) > 0) {
    stop("Not in the data: ", paste(unknown, collapse = ", "),
         ". Check the spelling, or create the variable with a mutate statement.", call. = FALSE)
  }
  if (is.null(rows) && is.null(row_total)) stop("Choose a row variable or a total row.", call. = FALSE)
  if (is.null(cols) && is.null(col_total)) stop("Choose a column variable or a total column.", call. = FALSE)
  if (length(variable) == 0) stop("Choose a variable to analyze.", call. = FALSE)
  if (statistic == "ratio" && length(denominator) != 1) {
    stop("A ratio needs one denominator variable.", call. = FALSE)
  }
  if (!is.numeric(prob) || prob <= 0 || prob >= 1) {
    stop("The quantile must be between 0 and 1.", call. = FALSE)
  }
  for (v in c(variable, denominator)) {
    if (statistic == "percent") {
      if (length(unique(data[[v]])) > 50) {
        stop("`", v, "` has more than 50 different values. Group them with a mutate statement first.", call. = FALSE)
      }
    } else if (!is.numeric(data[[v]]) && !is.logical(data[[v]])) {
      stop("`", v, "` is not a number. Use statistic = \"percent\" for the share in each category, or create a ",
           "0/1 variable, such as `InGroup = as.numeric(", v, " == \"a category\")`.", call. = FALSE)
    }
  }
  if (design$method == "gvf") {
    if (!(statistic %in% c("mean", "percent", "total", "count"))) {
      stop("The CPS generalized variance function does not cover this statistic. ",
           "Use a mean, percent, total or count.", call. = FALSE)
    }
    binary <- vapply(variable, function(v) statistic == "percent" || is_binary(data[[v]]), logical(1))
    if (!all(binary)) {
      stop("The CPS generalized variance function covers proportions and counts. `", variable[!binary][1],
           "` must be 0/1 or TRUE/FALSE.", call. = FALSE)
    }
  }
  invisible(TRUE)
}

is_binary <- function(x) is.logical(x) || (is.numeric(x) && all(x %in% c(0, 1, NA)))

# A named list of grouping factors: one per variable, then the total
group_sets <- function(data, vars, total) {
  sets <- list()
  for (v in vars) {
    x <- data[[v]]
    if (!is.factor(x)) x <- factor(x)
    if (nlevels(x) > 200) {
      stop("`", v, "` has ", nlevels(x), " different values. Group them with a mutate statement first.", call. = FALSE)
    }
    sets[[v]] <- x
  }
  if (!is.null(total)) sets[["(total)"]] <- factor(rep(total, nrow(data)))
  sets
}

level_order <- function(sets) {
  do.call(rbind, lapply(names(sets), function(s) data.frame(var = s, level = levels(sets[[s]]))))
}

# ---- One block: one analysis variable, one row variable, one column variable, one year -----

fit_block <- function(des, use, statistic, fun, prob, y, z, row, col, ...) {
  use <- use & !is.na(row) & !is.na(col) & !is.na(y)
  if (!is.null(z)) use <- use & !is.na(z)
  if (!any(use)) return(NULL)

  categories <- NULL
  if (statistic == "percent") {
    y <- if (is.factor(y)) y else factor(y)
    categories <- levels(y)
    # svymean() needs at least two categories
    if (length(categories) == 1) y <- rep(1, length(y))
  } else {
    y <- as.numeric(y)
  }

  # Only the variables svyby() needs are kept, because it copies them for every group
  des$variables <- data.frame(.y = y, .row = row, .col = col)
  if (!is.null(z)) des$variables$.z <- as.numeric(z)

  # Subset the design, not the data
  des <- des[use, ]

  # survey warns when a replicate weight sums to zero in a small cell and drops that replicate.
  # Such cells have few records, which N and the flags show.
  fit <- suppressWarnings(switch(statistic,
    mean = , percent = survey::svyby(~.y, ~.row + .col, des, survey::svymean),
    total = , count  = survey::svyby(~.y, ~.row + .col, des, survey::svytotal),
    ratio            = survey::svyby(~.y, ~.row + .col, des, survey::svyratio, denominator = ~.z),
    median = , quantile = survey::svyby(
      ~.y, ~.row + .col, des, survey::svyquantile, quantiles = prob, qrule = "math",
      interval.type = if (inherits(des, "svyrep.design")) "quantile" else "mean", ci = TRUE),
    "function"       = survey::svyby(~.y, ~.row + .col, des, fun, ...)
  ))

  estimate <- as.vector(stats::coef(fit))
  se <- as.vector(as.matrix(survey::SE(fit)))
  groups <- data.frame(row = as.character(fit$.row), col = as.character(fit$.col))
  times <- length(estimate) / nrow(groups)
  if (times != round(times) || (times > 1 && statistic != "percent")) {
    stop("The function must return one estimate for each group.", call. = FALSE)
  }

  cells <- groups[rep(seq_len(nrow(groups)), times), ]
  if (!is.null(categories)) cells$category <- rep(categories, each = nrow(groups))
  cells$estimate <- estimate
  cells$se <- se

  # When everyone in a cell has the same value, rounding in the sums can leave a proportion of
  # 1 - 1e-16 or a standard error of 1e-17. Make them exact, so that the flags see them.
  if (statistic == "percent" || (statistic == "mean" && all(y[use] %in% c(0, 1)))) {
    near <- abs(cells$estimate - round(cells$estimate)) < 1e-12
    cells$estimate[near] <- round(cells$estimate[near])
  }
  cells$se[!is.na(cells$se) & cells$se < 1e-12 * pmax(abs(cells$estimate), 1)] <- 0

  # N and weighted N of each cell
  cell_id <- paste(row[use], col[use], sep = "\r")
  w <- as.vector(stats::weights(des, "sampling"))
  n <- tapply(w, cell_id, length)
  weighted_n <- tapply(w, cell_id, sum)
  at <- paste(cells$row, cells$col, sep = "\r")
  cells$N <- as.vector(n[at])
  cells$weighted_N <- as.vector(weighted_n[at])
  cells
}

# ---- CPS generalized variance function ----------------------------------------------------

# Parameters for one year of data
gvf_setup <- function(design, months, yr) {
  npop <- design$npop$npop[match(yr, design$npop$year)]
  if (is.na(npop)) {
    stop("There is no population total for ", if (is.na(yr)) "data without a year" else yr,
         ". Add it with design_cps_gvf(npop = ...). See ?cps_npop.", call. = FALSE)
  }
  p <- design$params
  list(
    npop = npop,
    ab   = p$alpha + p$beta * npop,
    f    = if (months >= 11) p$f_yearly else if (months >= 3) p$f_quarterly else rep(1, nrow(p)),
    params = p
  )
}

# Replace the standard errors of a block and turn sums over months into monthly averages
gvf_se <- function(cells, gvf, statistic, months, row_total, col_total) {
  i <- gvf_row(cells, gvf$params, gvf$f^2 * gvf$ab, row_total, col_total)
  cells$weighted_N <- cells$weighted_N / months

  if (statistic %in% c("mean", "percent")) {
    p <- cells$estimate
    variance <- gvf$ab[i] / cells$weighted_N * p * (1 - p)
  } else {
    cells$estimate <- cells$estimate / months
    x <- cells$estimate
    variance <- gvf$ab[i] * (x - x^2 / gvf$npop)
  }
  cells$se <- gvf$f[i] * sqrt(pmax(variance, 0))
  cells$gvf_group <- gvf$params$group[i]
  cells
}

# Which row of the parameter table each cell uses
gvf_row <- function(cells, params, size, row_total, col_total) {
  known <- strsplit(tolower(paste(params$group, params$also, sep = "|")), "|", fixed = TRUE)
  lookup <- stats::setNames(rep(seq_along(known), lengths(known)), unlist(known))
  by_col <- lookup[tolower(cells$col)]
  by_row <- lookup[tolower(cells$row)]
  total <- which(params$group == "Total")
  highest <- which.max(size)

  in_total_col <- if (is.null(col_total)) rep(FALSE, nrow(cells)) else cells$col == col_total
  i <- ifelse(in_total_col,
              ifelse(is.na(by_row), total, by_row),
              ifelse(is.na(by_col), highest, by_col))
  unname(i)
}

# ---- Flags --------------------------------------------------------------------------------

add_flags <- function(x, proportion, rse_limit = 0.25, n_limit = 30) {
  x$flag_rse <- !is.na(x$rse) & x$rse >= rse_limit
  x$flag_extreme <- proportion & !is.na(x$estimate) & (x$estimate <= 0.02 | x$estimate >= 0.98)
  x$flag_se_zero <- is.na(x$se) | x$se == 0
  x$flag_small_n <- x$N < n_limit
  x
}

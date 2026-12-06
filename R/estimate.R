#' Make a table of survey estimates
#'
#' Runs [survey::svyby()] for every combination of a row variable, a column variable and a year,
#' and collects the results in one data frame. Every cell comes with its standard error, confidence interval,
#' relative standard error, margin of error, design effect, unweighted N, weighted N and information-only
#' flags. No cells are suppressed.
#'
#' @section Statistics:
#' | `statistic` | Result | 'survey' function |
#' |---|---|---|
#' | `"mean"` | Weighted mean. For a 0/1 or TRUE/FALSE variable this is a proportion | [survey::svymean()] |
#' | `"percent"` | Share in each category of a categorical variable | [survey::svymean()] |
#' | `"total"` | Weighted sum | [survey::svytotal()] |
#' | `"count"` | Number of people: the sum of the weights. No variable is needed | [survey::svytotal()] |
#' | `"row_proportion"`, `"row_percent"` | Share of the row group that is in the column group: each row adds to 1 (or 100) within each block of columns. No variable is needed | [survey::svymean()] |
#' | `"col_proportion"`, `"col_percent"` | Share of the column group that is in the row group: each column adds to 1 (or 100) within each block of rows. No variable is needed | [survey::svymean()] |
#' | `"median"`, `"quantile"` | Quantile of the weighted distribution, `qrule = "math"` | [survey::svyquantile()] |
#' | `"ratio"` | Weighted sum of `variable` divided by weighted sum of `denominator` | [survey::svyratio()] |
#' | `"variance"` | Population variance | [survey::svyvar()] |
#' | a function, or its name | Whatever it estimates, one number per cell | Any function that works with [survey::svyby()], such as [survey::svyciprop()] or [survey::svyvar()]; its other arguments go in `...` or `args` |
#'
#' With replicate weights, the standard error of a quantile comes from computing the quantile with each replicate
#' weight (`interval.type = "quantile"`).
#'
#' @section Row and column proportions:
#' A row proportion is the weighted share of a row group's members that are in a column group, estimated as a
#' subgroup (domain) of the whole design, with its standard error. In the total column it is 1, and the total row
#' has the shares of everyone. Column proportions are the same with rows and columns switched. Records missing the row
#' or the column variable are left out of that block. The percent versions are the proportions, standard errors and
#' intervals times 100. A share of zero is an estimate, so such cells are shown with N = 0.
#'
#' @section Confidence intervals:
#' Intervals are the estimate plus and minus the margin of error, as [stats::confint()] gives them for the 'survey'
#' package. For proportions, `ci_method` can instead name a method of [survey::svyciprop()], such as `"logit"` or
#' `"beta"`, which keep the interval between 0 and 1.
#'
#' @section Missing values:
#' Records with a missing value in the analysis variable are left out of the cell and its N.
#' Records with a missing row or column group are left out of that variable's cells, but stay in the total.
#'
#' @section Several years or samples:
#' When `year` names a variable, each of its values is a separate sample: each gets its own design and its own
#' cells. Use it for files of several years stacked together.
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
#' @param statistic One of the statistics below, or a function of the 'survey' package or its name.
#' @param variable Names of the variables to analyze. Each gets its own table.
#' @param ... Other arguments for `statistic` when it is a function, such as `method = "beta"` for
#'   [survey::svyciprop()].
#' @param args The same as `...`, typed as text, such as `"method = 'beta'"`.
#' @param denominator Name of the denominator variable for `"ratio"`.
#' @param design A description such as [design_taylor()] or [design_replicate()]. Not used when `data` is a design
#'   object.
#' @param filter Condition that selects the records to estimate for, as text, such as
#'   `"AGEP >= 25 & AGEP <= 64"`. The design is made first and then subset, so the sample design stays whole.
#' @param mutate Mutate statements as text, applied first. See [apply_mutate()].
#' @param year Name of a variable whose values are separate samples, such as the survey year, or `NULL`.
#' @param row_total,col_total Labels for a row and a column with everyone, or `NULL` for none.
#' @param prob Quantile to estimate when `statistic = "quantile"`.
#' @param conf_level Confidence level of the intervals and the margin of error. The Census Bureau publishes
#'   90 percent margins of error.
#' @param ci_method `"wald"`, or a method of [survey::svyciprop()] for intervals of proportions.
#' @param progress Optional function called with a fraction and a message as the work proceeds.
#' @return A data frame of class `survey_estimates` with one row per cell.
#' @seealso [as_grid()] to lay the cells out as a table, [write_estimates()] to save them,
#'   [estimate_survey()] for any other function of the 'survey' package, and [report_survey_estimation()] to do all
#'   of this in an app.
#' @examples
#' # ---- Replicate weights: ACS PUMS ----
#' # acs_example is made-up data in the layout of the ACS PUMS person file, with its
#' # 80 replicate weights. The mutate statements turn its raw codes into the rows,
#' # the columns and the 0/1 variable whose mean is the share.
#' # Share of people age 25 to 64 with an associate's degree or higher, by state (rows),
#' # and by race/ethnicity, English ability, poverty and disability (blocks of columns).
#' x <- estimate_table(
#'   acs_example,
#'   rows      = "State",
#'   cols      = c("RaceEth", "LEP", "Poverty130", "Any_Disability"),
#'   statistic = "mean",
#'   variable  = "AABetter",
#'   design    = design_acs(),
#'   filter    = "AGEP >= 25 & AGEP <= 64",
#'   year      = "YEAR",
#'   row_total = "All six states",
#'   mutate    = "
#'     # State FIPS codes
#'     State = factor(STATE, levels = c(4, 6, 8, 32, 35, 49),
#'                    labels = c('Arizona', 'California', 'Colorado', 'Nevada', 'New Mexico', 'Utah')),
#'
#'     # Race/ethnicity: anyone of Hispanic origin (HISP > 1) is Hispanic;
#'     # the other groups come from RAC1P
#'     RaceEth = factor(
#'       case_when(
#'         HISP > 1       ~ 'Hispanic',
#'         RAC1P == 1     ~ 'White',
#'         RAC1P == 2     ~ 'Black',
#'         RAC1P %in% 3:5 ~ 'Native American',
#'         RAC1P %in% 6:7 ~ 'Asian',
#'         RAC1P %in% 8:9 ~ 'Other'
#'       ),
#'       levels = c('White', 'Hispanic', 'Black', 'Native American', 'Asian', 'Other')
#'     ),
#'
#'     # English ability (ENG). Missing for people who speak only English,
#'     # so they are in neither column (but are in the Total column)
#'     LEP = factor(
#'       case_when(
#'         ENG %in% 1:2 ~ 'Proficient in English',
#'         ENG %in% 3:4 ~ 'Limited English Proficiency'
#'       ),
#'       levels = c('Limited English Proficiency', 'Proficient in English')
#'     ),
#'
#'     # Poverty ratio (POVPIP). Missing for people in group quarters
#'     Poverty130 = factor(
#'       case_when(
#'         POVPIP <  130 ~ '<130% of FPL',
#'         POVPIP >= 130 ~ '>=130% FPL'
#'       ),
#'       levels = c('<130% of FPL', '>=130% FPL')
#'     ),
#'
#'     # Any of the six disability items equal to 1 ('yes')
#'     Any_Disability = factor(
#'       if_else(
#'         DDRS == 1 | DEAR == 1 | DEYE == 1 | DOUT == 1 | DPHY == 1 | DREM == 1,
#'         'Has Disability', 'No Disability'
#'       ),
#'       levels = c('No Disability', 'Has Disability')
#'     ),
#'
#'     # Associate's degree or better: SCHL 20 associate's, 21 bachelor's, 22 to 24 graduate
#'     AABetter = as.numeric(SCHL >= 20)
#'   "
#' )
#' x
#' as_grid(x)
#' as_grid(x, "se")
#' as_grid(x, "N")
#'
#' # ---- Taylor series: CPS basic monthly ----
#' # cps_example is made-up data in the layout of an IPUMS-CPS basic monthly extract:
#' # 12 months of 2024. It has no replicate weights, so the standard errors come from
#' # Taylor series linearization, with households (CPSID) as clusters, because a household
#' # is interviewed in several months. apply_subset() keeps people age 25 to 64 who were
#' # asked about certificates (PROFCERT 99 = not asked).
#' cps <- apply_subset(cps_example, filter = "AGE >= 25 & AGE <= 64 & PROFCERT %in% 1:2")
#'
#' # Share with a certificate or license and no degree, by state (rows),
#' # and by race/ethnicity and disability (blocks of columns)
#' y <- estimate_table(
#'   cps,
#'   rows      = "State",
#'   cols      = c("RaceCats", "DiffCat"),
#'   statistic = "mean",
#'   variable  = "NoDegCred",
#'   design    = design_taylor("WTFINL", psu = "CPSID"),
#'   year      = "YEAR",
#'   row_total = "All six states",
#'   mutate    = "
#'     State = factor(STATEFIP, levels = c(4, 6, 8, 32, 35, 49),
#'                    labels = c('Arizona', 'California', 'Colorado', 'Nevada', 'New Mexico', 'Utah')),
#'
#'     # Race/ethnicity: any Hispanic origin (HISPAN 100 to 612) is Hispanic;
#'     # the other groups come from RACE
#'     RaceCats = factor(
#'       case_when(
#'         HISPAN > 0                ~ 'Hispanic',
#'         RACE == 100               ~ 'White',
#'         RACE == 200               ~ 'Black',
#'         RACE == 300               ~ 'Native American',
#'         RACE >= 650 & RACE <= 652 ~ 'Asian',
#'         RACE >= 700               ~ 'Other'
#'       ),
#'       levels = c('White', 'Hispanic', 'Black', 'Native American', 'Asian', 'Other')
#'     ),
#'
#'     # Any difficulty (DIFFANY 1 = no, 2 = yes)
#'     DiffCat = factor(
#'       case_when(
#'         DIFFANY == 1 ~ 'No difficulty',
#'         DIFFANY == 2 ~ 'Has difficulty'
#'       ),
#'       levels = c('No difficulty', 'Has difficulty')
#'     ),
#'
#'     # Certificate or license (PROFCERT 2 = yes) and no degree: below an associate's
#'     # (EDUC < 91), or college without a degree (EDUC 100 to 110 or 120 to 122)
#'     NoDegCred = as.numeric(
#'       PROFCERT == 2 &
#'         (EDUC < 91 | (EDUC >= 100 & EDUC <= 110) | (EDUC >= 120 & EDUC <= 122))
#'     )
#'   "
#' )
#' y
#' as_grid(y, "se")
#' as_grid(y, "N_clusters")   # households behind each cell
#'
#' # The same cell, straight from the survey package
#' des <- as_survey_design(acs_example[acs_example$YEAR == 2024, ], design_acs())
#' survey::svymean(~I(SCHL >= 20), subset(des, AGEP >= 25 & AGEP <= 64))
#'
#' # Any function that works with svyby(): here a proportion with a logit interval
#' estimate_table(acs_example, rows = "SEX", statistic = "svyciprop", variable = "Degree",
#'                method = "logit", design = design_acs(), year = "YEAR",
#'                mutate = "Degree = as.numeric(SCHL >= 20)")
#'
#' # Strata and finite population corrections (data from the survey package)
#' data(api, package = "survey")
#' as_grid(estimate_table(apistrat, rows = "stype", statistic = "mean", variable = "api00",
#'                        design = design_taylor("pw", strata = "stype", fpc = "fpc")))
#' @export
estimate_table <- function(data, rows = NULL, cols = NULL,
                           statistic = c("mean", "percent", "total", "count", "row_proportion", "col_proportion",
                                         "row_percent", "col_percent", "median", "quantile", "ratio", "variance"),
                           variable = NULL, ..., args = NULL, denominator = NULL, design = NULL, filter = NULL,
                           mutate = NULL, year = NULL, row_total = "Total", col_total = "Total", prob = 0.5,
                           conf_level = 0.95, ci_method = "wald", progress = NULL) {
  data_name <- paste(trimws(deparse(substitute(data))), collapse = " ")
  stat <- resolve_statistic(statistic, paste(deparse(substitute(statistic)), collapse = " "))
  statistic <- stat$name
  fun <- stat$fun
  if (statistic == "median") prob <- 0.5
  ci_method <- match.arg(ci_method, c("wald", "logit", "likelihood", "asin", "beta", "mean", "xlogit"))

  # Other arguments for a function: those given in ... and those typed in `args`
  extra_code <- c(dots_code(substitute(list(...))), lapply(parse_args(args), deparse_code))
  extra <- c(list(...), lapply(parse_args(args), eval, envir = survey_env()))

  # `ready` is the user's own design object, if there is one; `data` is always a data frame
  ready <- NULL
  if (inherits(data, c("survey.design", "svyrep.design"))) {
    ready <- data
    data <- ready$variables
    design <- new_design(method = "ready", weight = NULL,
                         label = paste("Design object from the survey package:", class(ready)[1]))
  }
  if (is.null(design)) {
    stop("Give a design, such as design_taylor(\"weight\"), design_replicate() or design_acs(). See ?design_taylor.",
         call. = FALSE)
  }
  if (!is.null(mutate)) data <- apply_mutate(data, mutate)
  source <- attr(data, "stm_recipe")
  data <- as.data.frame(data)
  check_design(design, data)
  keep <- filter_rows(data, filter %||% "")
  if (!any(keep)) stop("The filter leaves no records.", call. = FALSE)
  year <- check_year(year, data, keep)

  # What save_script() needs to make this table again. Arguments left at their defaults are not written.
  recipe <- list(
    kind = "table", source = source$source, source_note = source$note, steps = source$steps,
    data_name = data_name, ready = !is.null(ready), design = design,
    args = c(
      recipe_args(list(
        rows = rows, cols = cols,
        statistic = if (statistic == "function") stat$code else statistic,
        variable = if (!(statistic %in% no_variable_statistics)) variable, denominator = denominator,
        filter = if (!is.null(filter) && has_code(filter)) as_code_string(filter),
        year = year,
        row_total = if (!identical(row_total, "Total")) row_total %||% as.name("NULL"),
        col_total = if (!identical(col_total, "Total")) col_total %||% as.name("NULL"),
        prob = if (statistic == "quantile") prob,
        conf_level = if (conf_level != 0.95) conf_level,
        ci_method = if (ci_method != "wald") ci_method
      )),
      extra_code
    )
  )

  if (statistic %in% no_variable_statistics) {
    data[[".everyone"]] <- 1
    variable <- ".everyone"
  }
  share <- statistic %in% c("row_proportion", "col_proportion", "row_percent", "col_percent")
  scale <- if (statistic %in% c("row_percent", "col_percent")) 100 else 1
  check_request(data, rows, cols, variable, denominator, statistic, row_total, col_total, prob)

  row_sets <- group_sets(data, rows, row_total)
  # The total is the last row and the first column
  col_sets <- group_sets(data, cols, col_total)
  col_sets <- col_sets[order(names(col_sets) != "(total)")]
  years <- if (is.null(year)) NA else sort(unique(data[[year]][keep]))
  proportion <- statistic %in% c("percent", "row_proportion", "col_proportion") || statistic == "function" && identical(stat$code, "svyciprop") ||
    (statistic == "mean" && all(vapply(variable, function(v) is_binary(data[[v]][keep]), logical(1))))
  use_ciprop <- ci_method != "wald" && statistic == "mean" && proportion

  jobs <- length(years) * length(row_sets) * length(col_sets) * length(variable)
  done <- 0
  out <- list()

  with_lonely_psu(design, for (yr in years) {
    in_year <- if (is.na(yr)) rep(TRUE, nrow(data)) else data[[year]] %in% yr

    # A design holding only row numbers. The variables for each block are added in fit_block().
    if (is.null(ready)) {
      des <- as_survey_design(data[in_year, , drop = FALSE], design)
      use_year <- keep[in_year]
    } else {
      des <- ready
      use_year <- keep & in_year
      in_year <- rep(TRUE, nrow(data))
    }

    for (v in variable) {
      for (r in names(row_sets)) {
        for (k in names(col_sets)) {
          done <- done + 1
          if (!is.null(progress)) {
            progress(done / jobs, paste(c(if (!is.na(yr)) yr, r, "by", k), collapse = " "))
          }
          cells <- fit_block(
            des, use_year, statistic, fun, prob, extra, conf_level, use_ciprop, ci_method,
            y = data[[v]][in_year],
            z = if (statistic == "ratio") data[[denominator]][in_year] else NULL,
            row = row_sets[[r]][in_year], col = col_sets[[k]][in_year]
          )
          if (is.null(cells)) next
          cells$year <- yr
          cells$variable <- switch(statistic,
            count = "Count", row_proportion = "Row proportions", col_proportion = "Column proportions",
            row_percent = "Row percents", col_percent = "Column percents",
            percent = paste0(v, ": ", cells$category), v)
          cells$category <- NULL
          cells$row_var <- r
          cells$col_var <- k
          out[[length(out) + 1]] <- cells
        }
      }
    }
  })

  out <- do.call(rbind, out)
  if (is.null(out)) stop("No cell has any records.", call. = FALSE)

  if (scale != 1) {
    for (v in c("estimate", "se", "ci_lower", "ci_upper")) out[[v]] <- scale * out[[v]]
  }
  z <- stats::qnorm(1 - (1 - conf_level) / 2)
  out$rse <- ifelse(out$estimate == 0, NA, out$se / abs(out$estimate))
  out$moe <- z * out$se
  wald <- is.na(out$ci_lower)
  out$ci_lower[wald] <- out$estimate[wald] - out$moe[wald]
  out$ci_upper[wald] <- out$estimate[wald] + out$moe[wald]
  out <- add_flags(out, proportion || scale == 100, scale = scale)

  first <- c("year", "variable", "row_var", "row", "col_var", "col",
             "estimate", "se", "ci_lower", "ci_upper", "rse", "moe", "deff", "N", "weighted_N")
  out <- out[, c(first, setdiff(names(out), first))]
  rownames(out) <- NULL

  structure(
    out,
    class           = c("survey_estimates", "data.frame"),
    statistic       = statistic,
    statistic_code  = stat$code,
    prob            = prob,
    denominator     = denominator,
    proportion      = proportion,
    percent         = scale == 100,
    conf_level      = conf_level,
    ci_method       = if (use_ciprop) ci_method else "wald",
    design          = design$label,
    filter          = filter,
    filter_label    = filter_label(filter),
    row_levels      = level_order(row_sets),
    col_levels      = level_order(col_sets),
    recipe          = recipe
  )
}

# The statistic as a name, the function that computes it (for "function"), and its code for scripts
resolve_statistic <- function(statistic, code) {
  builtin <- c("mean", "percent", "total", "count", "row_proportion", "col_proportion", "row_percent", "col_percent",
               "median", "quantile", "ratio", "variance")
  if (is.function(statistic)) {
    return(list(name = "function", fun = statistic, code = sub("^survey::", "", code)))
  }
  if (!is.character(statistic) || length(statistic) == 0) stop("`statistic` must be a name or a function.", call. = FALSE)
  statistic <- statistic[1]
  if (statistic %in% builtin) {
    return(list(name = statistic, fun = NULL, code = statistic))
  }
  list(name = "function", fun = find_function(statistic), code = statistic)
}

# A function named in text: in the survey package, in stats or dplyr, or in the user's session
find_function <- function(name) {
  name <- trimws(sub("^survey::", "", name))
  fun <- get0(name, envir = survey_env(), mode = "function")
  if (is.null(fun)) {
    stop("There is no function called `", name, "`. Check the spelling, such as svyciprop or svyglm.", call. = FALSE)
  }
  fun
}

# Statistics that need no analysis variable
no_variable_statistics <- c("count", "row_proportion", "col_proportion", "row_percent", "col_percent")

# Arguments as R code. Names hold code that is written as it is.
recipe_args <- function(args) {
  args <- args[!vapply(args, is.null, logical(1))]
  lapply(args, function(a) if (is.name(a)) as.character(a) else if (inherits(a, "code_string")) a else code_value(a))
}

# The code of arguments given in ...
dots_code <- function(call) {
  exprs <- as.list(call)[-1]
  lapply(exprs, deparse_code)
}

deparse_code <- function(expr) paste(trimws(deparse(expr, width.cutoff = 500L)), collapse = " ")

# Text written into a script as a string that keeps its lines and comments
as_code_string <- function(text) {
  text <- paste(text, collapse = "\n")
  structure(code_string(text), class = "code_string")
}

check_year <- function(year, data, keep = rep(TRUE, nrow(data))) {
  if (!is.null(year) && nzchar(year)) {
    if (!(year %in% names(data))) stop("Not in the data: ", year, ".", call. = FALSE)
    if (anyNA(data[[year]])) stop("`", year, "` is missing for some records.", call. = FALSE)
    return(year)
  }
  found <- names(data)[tolower(names(data)) == "year"]
  if (length(found) > 0 && length(unique(data[[found[1]]][keep])) > 1) {
    warning("The data have several values of ", found[1], ". If each is a separate sample, give year = \"",
            found[1], "\", so that each is estimated with its own design.", call. = FALSE)
  }
  NULL
}

# ---- Checks and groups --------------------------------------------------------------------

check_request <- function(data, rows, cols, variable, denominator, statistic, row_total, col_total, prob) {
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

fit_block <- function(des, use, statistic, fun, prob, extra, conf_level, use_ciprop, ci_method, y, z, row, col) {
  use <- use & !is.na(row) & !is.na(col) & !is.na(y)
  if (!is.null(z)) use <- use & !is.na(z)
  if (!any(use)) return(NULL)

  categories <- NULL
  if (statistic == "percent") {
    y <- if (is.factor(y)) droplevels(y) else factor(y)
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
  if (statistic %in% c("row_proportion", "col_proportion", "row_percent", "col_percent")) {
    cells <- share_cells(des, across = substr(statistic, 1, 3))
    return(cell_counts(cells, des, row, col, use))
  }
  with_deff <- statistic %in% c("mean", "percent", "total")
  if (statistic == "function" && identical(fun, survey::svyciprop)) {
    # Keep svyciprop's own interval, at the table's confidence level
    if (is.null(extra$vartype)) extra$vartype <- c("se", "ci")
    if (is.null(extra$level)) extra$level <- conf_level
  }

  # survey warns when a replicate weight sums to zero in a small cell and drops that replicate.
  # Such cells have few records, which N and the flags show.
  fit <- suppressWarnings(switch(statistic,
    mean = , percent = survey::svyby(~.y, ~.row + .col, des, survey::svymean, deff = TRUE),
    total            = survey::svyby(~.y, ~.row + .col, des, survey::svytotal, deff = TRUE),
    count            = survey::svyby(~.y, ~.row + .col, des, survey::svytotal),
    ratio            = survey::svyby(~.y, ~.row + .col, des, survey::svyratio, denominator = ~.z),
    variance         = survey::svyby(~.y, ~.row + .col, des, survey::svyvar),
    median = , quantile = survey::svyby(
      ~.y, ~.row + .col, des, survey::svyquantile, quantiles = prob, qrule = "math",
      interval.type = if (inherits(des, "svyrep.design")) "quantile" else "mean", ci = TRUE),
    "function"       = do.call(survey::svyby, c(list(~.y, ~.row + .col, des, fun), extra))
  ))

  estimate <- as.vector(stats::coef(fit))
  se <- as.vector(as.matrix(survey::SE(fit)))
  groups <- data.frame(row = as.character(fit$.row), col = as.character(fit$.col))
  times <- length(estimate) / nrow(groups)
  if (times != round(times) || (times > 1 && statistic != "percent")) {
    stop("The function must return one estimate for each group.", call. = FALSE)
  }

  cells <- groups[rep(seq_len(nrow(groups)), times), , drop = FALSE]
  if (!is.null(categories)) cells$category <- rep(categories, each = nrow(groups))
  cells$estimate <- estimate
  cells$se <- se
  cells$ci_lower <- NA_real_
  cells$ci_upper <- NA_real_
  cells$deff <- NA_real_
  if (with_deff) {
    d <- as.vector(as.matrix(survey::deff(fit)))
    cells$deff <- ifelse(is.finite(d), d, NA_real_)
  }
  if (all(c("ci_l", "ci_u") %in% names(fit)) && times == 1) {
    cells$ci_lower <- as.vector(fit$ci_l)
    cells$ci_upper <- as.vector(fit$ci_u)
  }

  # Intervals for proportions from svyciprop()
  if (use_ciprop) {
    ci <- suppressWarnings(survey::svyby(~.y, ~.row + .col, des, survey::svyciprop, method = ci_method,
                                         level = conf_level, vartype = "ci"))
    at <- match(paste(cells$row, cells$col), paste(ci$.row, ci$.col))
    cells$ci_lower <- ci$ci_l[at]
    cells$ci_upper <- ci$ci_u[at]
  }

  # When everyone in a cell has the same value, rounding in the sums can leave a proportion of
  # 1 - 1e-16 or a standard error of 1e-17. Make them exact, so that the flags see them.
  if (statistic == "percent" || (statistic == "mean" && all(y[use] %in% c(0, 1)))) {
    near <- abs(cells$estimate - round(cells$estimate)) < 1e-12
    cells$estimate[near] <- round(cells$estimate[near])
  }
  cells$se[!is.na(cells$se) & cells$se < 1e-12 * pmax(abs(cells$estimate), 1)] <- 0
  cell_counts(cells, des, row, col, use)
}

# Shares of the row groups (across = "row") or column groups (across = "col") of one block, from svymean() of the
# other variable's categories within each group
share_cells <- function(des, across) {
  by <- droplevels(factor(des$variables[[if (across == "row") ".row" else ".col"]]))
  of <- droplevels(factor(des$variables[[if (across == "row") ".col" else ".row"]]))
  categories <- levels(of)
  if (length(categories) == 1) {
    # Everyone in the group is in the one category, such as the total column
    cells <- data.frame(by = levels(by), of = categories, estimate = 1, se = 0, deff = NA_real_)
  } else {
    des$variables$.of <- of
    des$variables$.by <- by
    fit <- suppressWarnings(survey::svyby(~.of, ~.by, des, survey::svymean, deff = TRUE))
    groups <- as.character(fit$.by)
    d <- as.vector(as.matrix(survey::deff(fit)))
    cells <- data.frame(by = rep(groups, length(categories)), of = rep(categories, each = length(groups)),
                        estimate = as.vector(stats::coef(fit)), se = as.vector(as.matrix(survey::SE(fit))),
                        deff = ifelse(is.finite(d), d, NA_real_))
  }
  out <- if (across == "row") data.frame(row = cells$by, col = cells$of) else data.frame(row = cells$of, col = cells$by)
  out$estimate <- cells$estimate
  out$se <- cells$se
  out$ci_lower <- NA_real_
  out$ci_upper <- NA_real_
  out$deff <- cells$deff
  near <- abs(out$estimate - round(out$estimate)) < 1e-12
  out$estimate[near] <- round(out$estimate[near])
  out$se[!is.na(out$se) & out$se < 1e-12] <- 0
  out
}

# N, weighted N and number of clusters of each cell. A cell can have no records, such as a share of zero.
cell_counts <- function(cells, des, row, col, use) {
  cell_id <- paste(row[use], col[use], sep = "\r")
  w <- as.vector(stats::weights(des, "sampling"))
  at <- paste(cells$row, cells$col, sep = "\r")
  zero <- function(x) ifelse(is.na(x), 0, x)
  cells$N <- zero(as.vector(tapply(w, cell_id, length)[at]))
  cells$weighted_N <- zero(as.vector(tapply(w, cell_id, sum)[at]))
  clusters <- cluster_ids(des)
  if (!is.null(clusters)) {
    cells$N_clusters <- zero(as.vector(tapply(clusters, cell_id, function(x) length(unique(x)))[at]))
  }
  rownames(cells) <- NULL
  cells
}

# The first-stage cluster of each record in a design with clusters, within its stratum; NULL without clusters
cluster_ids <- function(des) {
  if (!inherits(des, "survey.design2") || is.null(des$cluster)) {
    return(NULL)
  }
  ids <- des$cluster[[1]]
  if (!anyDuplicated(ids)) {
    return(NULL)                         # each record is its own cluster
  }
  paste(des$strata[[1]], ids, sep = "\r")
}

# ---- Flags --------------------------------------------------------------------------------

add_flags <- function(x, proportion, rse_limit = 0.25, n_limit = 30, scale = 1) {
  x$flag_rse <- !is.na(x$rse) & x$rse >= rse_limit
  x$flag_extreme <- proportion & !is.na(x$estimate) & (x$estimate <= 0.02 * scale | x$estimate >= 0.98 * scale)
  x$flag_se_zero <- is.na(x$se) | x$se == 0
  x$flag_small_n <- x$N < n_limit
  x
}

#' Run any function of the survey package
#'
#' Prepares the data, makes the design, keeps the records of a subgroup and runs a function of the 'survey'
#' package, such as [survey::svyglm()], [survey::svychisq()], [survey::svyttest()] or [survey::svyquantile()].
#' The result has a tidy table of the estimates, the output the 'survey' package prints, the objects it returns, and
#' the R script that makes them again.
#'
#' The function is called as `fun(formula, design = des, ...)`, where `des` is the design of the records that meet
#' `filter`. Any function whose arguments are a formula (or none) and a design can be used: those named
#' above and [survey::svymean()], [survey::svytotal()], [survey::svyratio()], [survey::svyby()],
#' [survey::svyciprop()], [survey::svyvar()], [survey::svytable()], [survey::svyolr()], [survey::svycoxph()],
#' [survey::svyranktest()], [survey::svyloglin()], [survey::svykm()] and others. Functions that work on a result,
#' such as [survey::regTermTest()], [survey::svycontrast()] or [stats::anova()], go in `then`.
#'
#' @section The tidy table:
#' One row per estimate, with `estimate`, `se`, `rse` (standard error / estimate), `ci_lower`, `ci_upper` and, for
#' models and tests, `statistic`,
#' `df` and `p_value`. Tests (class `htest`, such as the result of `svychisq()`) give one row. Tables of counts
#' (`svytable()`) give one row per cell. For results with no estimates, such as survival curves, the table is
#' empty and `output` has what the 'survey' package prints.
#'
#' @param data A data frame with one row per survey record, or a design object from
#'   [survey::svydesign()] or [survey::svrepdesign()].
#' @param fun A function of the 'survey' package, or its name, such as `"svyglm"`.
#' @param formula The formula, as a formula or as text, such as `Degree ~ SEX + AGEP`. `NULL` for functions without
#'   one.
#' @param ... Other arguments for `fun`, such as `family = quasibinomial()` for [survey::svyglm()].
#' @param args The same as `...`, typed as text, such as `"family = quasibinomial()"`.
#' @param then Optional R code, as text, run on the result, which is called `fit`, such as
#'   `"regTermTest(fit, ~SEX)"`.
#' @param design,filter,mutate,year As in [estimate_table()].
#' @param conf_level Confidence level of the intervals.
#' @return A `survey_result`: a list with `results` (the tidy table), `fits` (the objects returned by `fun`, one per
#'   year), `then` (the results of `then`), and `output` (the printed output). [save_script()] and
#'   [write_estimates()] work with it.
#' @examples
#' # Logistic regression of having a degree on sex and age, adults 25 to 64
#' fit <- estimate_survey(
#'   acs_example, fun = "svyglm", formula = "Degree ~ Female + AGEP", family = quasibinomial(),
#'   design = design_acs(), filter = "AGEP >= 25 & AGEP <= 64 & YEAR == 2024",
#'   mutate = "
#'     Degree = as.numeric(SCHL >= 20)
#'     Female = as.numeric(SEX == 2)
#'   ",
#'   then = "regTermTest(fit, ~Female)"
#' )
#' fit
#' fit$output
#'
#' # Rao-Scott test of independence of sex and school enrollment
#' estimate_survey(acs_example, fun = "svychisq", formula = ~SEX + SCH, design = design_acs(),
#'                 filter = "YEAR == 2024")
#'
#' # Several years: each is its own sample
#' estimate_survey(acs_example, fun = "svyquantile", formula = ~PINCP, quantiles = c(0.25, 0.5, 0.75),
#'                 design = design_acs(), year = "YEAR", filter = "AGEP >= 25")
#' @export
estimate_survey <- function(data, fun, formula = NULL, ..., args = NULL, then = NULL, design = NULL, filter = NULL,
                            mutate = NULL, year = NULL, conf_level = 0.95) {
  data_name <- paste(trimws(deparse(substitute(data))), collapse = " ")
  caller <- parent.frame()
  fun_code <- if (is.character(fun)) trimws(fun[1]) else paste(deparse(substitute(fun)), collapse = "")
  fun_code <- sub("^survey::", "", fun_code)
  f <- if (is.function(fun)) fun else find_function(fun_code)
  fun_name <- if (make.names(fun_code) == fun_code) fun_code else ".fun"

  formula_code <- NULL
  if (!is.null(formula)) {
    if (is.character(formula)) {
      formula_code <- trimws(paste(formula, collapse = " "))
      if (!nzchar(formula_code)) {
        formula <- NULL
        formula_code <- NULL
      } else {
        if (!grepl("~", formula_code, fixed = TRUE)) formula_code <- paste("~", formula_code)
        formula <- tryCatch(stats::as.formula(formula_code),
                            error = function(e) stop("The formula is not valid: ", conditionMessage(e), call. = FALSE))
      }
    } else {
      formula_code <- paste(deparse(formula, width.cutoff = 500L), collapse = " ")
    }
  }
  extra <- c(as.list(substitute(list(...)))[-1], parse_args(args))
  extra_code <- lapply(extra, deparse_code)
  then <- if (!is.null(then) && has_code(then)) paste(then, collapse = "\n") else NULL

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

  recipe <- list(
    kind = "survey", source = source$source, source_note = source$note, steps = source$steps,
    data_name = data_name, ready = !is.null(ready), design = design, fun = fun_code,
    call_text = paste0(fun_code, "(", paste(c(formula_code, "design = des", arg_strings(extra_code)), collapse = ", "),
                       ")"),
    args = c(
      list(fun = code_value(fun_code), formula = formula_code),
      extra_code,
      recipe_args(list(
        then = if (!is.null(then)) as_code_string(then),
        filter = if (!is.null(filter) && has_code(filter)) as_code_string(filter),
        year = year,
        conf_level = if (conf_level != 0.95) conf_level
      ))
    )
  )
  if (is.null(names(recipe$args))) names(recipe$args) <- rep("", length(recipe$args))
  recipe$args <- recipe$args[!vapply(recipe$args, is.null, logical(1))]

  years <- if (is.null(year)) NA else sort(unique(data[[year]][keep]))
  fits <- list()
  followups <- list()
  outputs <- list()
  tables <- list()
  counts <- list()

  with_lonely_psu(design, for (yr in years) {
    in_year <- if (is.na(yr)) rep(TRUE, nrow(data)) else data[[year]] %in% yr
    if (is.null(ready)) {
      des <- as_survey_design(data[in_year, , drop = FALSE], design)
      use <- keep[in_year]
    } else {
      des <- ready
      use <- keep & in_year
    }
    des <- des[use, ]
    label <- if (is.na(yr)) "All" else as.character(yr)

    # The call, written with names so that printed results show it plainly
    env <- survey_env_from(caller)
    env$des <- des
    env[[fun_name]] <- f
    call <- as.call(c(list(as.name(fun_name)), if (!is.null(formula)) list(formula), list(design = quote(des)), extra))
    fit <- tryCatch(
      eval(call, env),
      error = function(e) stop(fun_code, "() failed", if (!is.na(yr)) paste0(" for ", yr), ": ", root_message(e),
                               call. = FALSE)
    )
    fits[[label]] <- fit
    outputs[[label]] <- printed(fit)
    tables[[label]] <- tidy_result(fit, conf_level)
    if (!is.null(then)) {
      env$fit <- fit
      follow <- tryCatch(
        eval(parse(text = then, keep.source = FALSE), env),
        error = function(e) stop("The code in `then` failed: ", root_message(e), call. = FALSE)
      )
      followups[[label]] <- follow
      outputs[[label]] <- c(outputs[[label]], "", paste("#", gsub("\n", " ", then)), printed(follow))
      more <- tidy_result(follow, conf_level)
      if (!is.null(more)) {
        more$part <- "then"
        if (!is.null(tables[[label]])) tables[[label]]$part <- fun_code
        tables[[label]] <- bind_rows_fill(tables[[label]], more)
      }
    }
    w <- as.vector(stats::weights(des, "sampling"))
    counts[[label]] <- data.frame(year = yr, N = length(w), weighted_N = sum(w))
  })

  results <- NULL
  for (label in names(tables)) {
    if (is.null(tables[[label]])) next
    part <- data.frame(year = if (is.na(years[1])) NA else years[match(label, as.character(years))], tables[[label]],
                       check.names = FALSE)
    results <- bind_rows_fill(results, part)
  }
  if (is.null(results)) results <- data.frame(year = numeric(), term = character(), estimate = numeric())
  if (!is.null(results$se)) results$rse <- ifelse(is.na(results$estimate) | results$estimate == 0, NA,
                                                  results$se / abs(results$estimate))
  first <- intersect(c("year", "part", "term", "estimate", "se", "rse", "ci_lower", "ci_upper", "statistic",
                       "statistic_name",
                       "df", "df2", "p_value"), names(results))
  results <- results[, c(first, setdiff(names(results), first)), drop = FALSE]
  rownames(results) <- NULL

  structure(
    list(results = results, fits = fits, then = followups, output = outputs, n = do.call(rbind, counts)),
    class = "survey_result",
    fun = fun_code,
    call_text = recipe$call_text,
    design = design$label,
    filter = filter,
    filter_label = filter_label(filter),
    conf_level = conf_level,
    recipe = recipe
  )
}

# Arguments as they are written in a call: `name = value`, or `value` without a name
arg_strings <- function(codes) {
  if (length(codes) == 0) return(character())
  values <- unlist(codes, use.names = FALSE)
  arg_names <- names(codes) %||% rep("", length(codes))
  ifelse(nzchar(arg_names), paste0(arg_names, " = ", values), values)
}

# survey and dplyr functions, then the caller's own objects
survey_env_from <- function(caller) {
  env <- new.env(parent = caller)
  for (pkg in c("dplyr", "survey")) {
    for (name in getNamespaceExports(pkg)) assign(name, getExportedValue(pkg, name), envir = env)
  }
  env
}

printed <- function(x) {
  has_summary <- any(vapply(class(x), function(k) !is.null(utils::getS3method("summary", k, optional = TRUE)),
                            logical(1)))
  shown <- if (has_summary && !inherits(x, c("svystat", "svyby", "htest", "svyrep.stat", "table"))) {
    tryCatch(summary(x), error = function(e) x)
  } else {
    x
  }
  utils::capture.output(print(shown))
}

bind_rows_fill <- function(a, b) {
  if (is.null(a)) return(b)
  if (is.null(b)) return(a)
  for (v in setdiff(names(b), names(a))) a[[v]] <- if (nrow(a) == 0) b[[v]][0] else NA
  for (v in setdiff(names(a), names(b))) b[[v]] <- if (nrow(b) == 0) a[[v]][0] else NA
  rbind(a, b[, names(a), drop = FALSE])
}

# One row per estimate, from whatever the survey package returned
tidy_result <- function(fit, conf_level) {
  z <- stats::qnorm(1 - (1 - conf_level) / 2)

  if (inherits(fit, "htest")) {
    stat <- fit$statistic
    par <- fit$parameter
    return(data.frame(
      term = trimws(gsub("\\s+", " ", fit$method %||% "test")),
      estimate = if (length(fit$estimate) == 1) unname(fit$estimate) else NA_real_,
      se = NA_real_,
      ci_lower = if (length(fit$conf.int) == 2) fit$conf.int[1] else NA_real_,
      ci_upper = if (length(fit$conf.int) == 2) fit$conf.int[2] else NA_real_,
      statistic = unname(stat[1]),
      statistic_name = names(stat)[1] %||% "",
      df = if (length(par) >= 1) unname(par[1]) else NA_real_,
      df2 = if (length(par) >= 2) unname(par[2]) else NA_real_,
      p_value = fit$p.value %||% NA_real_
    ))
  }
  if (inherits(fit, "regTermTest")) {
    return(data.frame(
      term = if (is.character(fit$test.terms)) paste(fit$test.terms, collapse = " + ") else deparse_code(fit$test.terms),
      estimate = NA_real_, se = NA_real_,
      ci_lower = NA_real_, ci_upper = NA_real_,
      statistic = unname(fit$Ftest %||% fit$chisq %||% NA_real_),
      statistic_name = if (!is.null(fit$Ftest)) "F" else "Chisq",
      df = unname(fit$df %||% NA_real_), df2 = unname(fit$ddf %||% NA_real_), p_value = unname(fit$p)
    ))
  }
  if (inherits(fit, c("svytable", "table"))) {
    d <- as.data.frame.table(fit, stringsAsFactors = FALSE)
    margins <- setdiff(names(d), "Freq")
    term <- if (length(margins) == 0) "Total" else do.call(paste, c(lapply(margins, function(m) paste0(m, "=", d[[m]])), sep = ", "))
    return(data.frame(term = term, estimate = d$Freq, se = NA_real_, ci_lower = NA_real_, ci_upper = NA_real_))
  }

  # Models: the coefficient table of summary()
  s <- tryCatch(summary(fit), error = function(e) NULL)
  cf <- if (is.list(s) && !inherits(s, "data.frame")) s$coefficients else NULL
  if (is.matrix(cf) && ncol(cf) >= 2 && !is.null(colnames(cf)) && !inherits(fit, c("svystat", "svyby"))) {
    cols <- colnames(cf)
    se_col <- c(grep("^robust se$", cols), grep("std\\.? ?err", cols, ignore.case = TRUE),
                grep("^se\\(", cols))[1]
    if (is.na(se_col)) se_col <- 2
    stat_col <- grep("(t|z) value|^z$|^t$", cols)[1]
    p_col <- grep("^Pr\\(|^p$|^p-value", cols)[1]
    out <- data.frame(term = rownames(cf), estimate = cf[, 1], se = cf[, se_col])
    ci <- tryCatch(stats::confint(fit, level = conf_level), error = function(e) NULL)
    if (is.matrix(ci) && nrow(ci) == nrow(cf) && identical(rownames(ci), rownames(cf))) {
      out$ci_lower <- ci[, 1]
      out$ci_upper <- ci[, 2]
    } else {
      out$ci_lower <- out$estimate - z * out$se
      out$ci_upper <- out$estimate + z * out$se
    }
    out$statistic <- if (!is.na(stat_col)) cf[, stat_col] else out$estimate / out$se
    out$statistic_name <- if (!is.na(stat_col)) cols[stat_col] else "z"
    out$p_value <- if (!is.na(p_col)) cf[, p_col] else NA_real_
    rownames(out) <- NULL
    return(out)
  }

  # Estimates with standard errors: svymean, svytotal, svyby, svyquantile, svyratio, svyciprop, svycontrast, ...
  est <- tryCatch(stats::coef(fit), error = function(e) NULL)
  if (!is.numeric(est) || length(est) == 0) return(NULL)
  se <- tryCatch(as.vector(as.matrix(survey::SE(fit))), error = function(e) NULL)
  if (length(se) != length(est)) {
    v <- tryCatch(stats::vcov(fit), error = function(e) NULL)
    se <- if (is.matrix(v) && nrow(v) == length(est)) sqrt(diag(v)) else rep(NA_real_, length(est))
  }
  terms <- names(est) %||% paste0("estimate ", seq_along(est))
  out <- data.frame(term = terms, estimate = as.vector(est), se = as.vector(se))
  ci <- attr(fit, "ci")                                       # svyciprop keeps its own interval
  if (length(ci) == 2 && length(est) == 1) {
    out$ci_lower <- unname(ci[1])
    out$ci_upper <- unname(ci[2])
  } else {
    out$ci_lower <- out$estimate - z * out$se
    out$ci_upper <- out$estimate + z * out$se
  }
  rownames(out) <- NULL
  out
}

#' @export
print.survey_result <- function(x, ...) {
  cat("<survey_result> ", attr(x, "call_text"), "\n", sep = "")
  cat("Standard errors: ", attr(x, "design"), "\n", sep = "")
  filter <- filter_label(attr(x, "filter"))
  if (!is.null(filter)) cat("Records included: ", filter, "\n", sep = "")
  n <- x$n
  cat("N: ", paste0(ifelse(is.na(n$year), "", paste0(n$year, " ")), format(n$N, big.mark = ","), collapse = "; "),
      "\n\n", sep = "")
  r <- x$results
  if (all(is.na(r$year))) r$year <- NULL
  if (nrow(r) == 0) {
    cat(x$output[[1]], sep = "\n")
  } else {
    numbers <- vapply(r, is.numeric, logical(1))
    r[numbers] <- lapply(r[numbers], signif, 4)
    print(r, row.names = FALSE)
  }
  cat("\n$output has what the survey package prints, and $fits the objects it returns.\n")
  invisible(x)
}

#' @export
as.data.frame.survey_result <- function(x, ...) x$results

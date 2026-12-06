# The Any Survey Function analysis: surveytablemaker::estimate_survey() with JASP's options

.stmFunctionOptions <- c("fun", "funOther", "formula", "args", "filter", "then", "confLevel")

SurveyFunction <- function(jaspResults, dataset = NULL, options, ...) {
  compute <- c(.stmDataOptions, .stmDesignOptions, .stmFunctionOptions)
  .stmApply(jaspResults, options)

  # The function is run only when Run is pressed, and its results kept until it is pressed again
  done <- .stmOnPress(jaspResults, "stateFunction", options, "runNow", compute, function() .stmRunFunction(options))
  .stmStatus(jaspResults, done, options, compute, gettext("Any Survey Function"), gettext(paste(
    "Say where the data are and how the sample was drawn, choose a function of the survey package, and type its",
    "formula, such as <code>Degree ~ Female + AGEP</code> for <code>svyglm</code> or <code>~ SEX + SCH</code> for",
    "<code>svychisq</code>. Other arguments, such as <code>family = quasibinomial()</code>, go in 'Other arguments'.",
    "Press <b>Apply</b> to see the prepared data, and <b>Run</b> to run the function."
  )))
  result <- done$result
  if (is.null(result)) return()

  .stmResultsTable(jaspResults, result)
  if (isTRUE(options$showOutput)) {
    lines <- unlist(lapply(names(result$output), function(n) c(if (n != "All") paste("====", n, "===="), result$output[[n]], "")))
    html <- .stmPre(lines, gettext("Output of the survey package"), c("runNow", "showOutput"))
    html$position <- 2
    jaspResults[["output"]] <- html
  }
  if (isTRUE(options$showScript)) .stmScriptHtml(jaspResults, result, position = 10)
  .stmSave(jaspResults, options, done, position = 11)
  return()
}

.stmRunFunction <- function(options) {
  if (!.stmReady(options)) .quitAnalysis(gettext("Type the path of the data file, under Data."))
  if (is.null(.stmBlank(options$formula))) .quitAnalysis(gettext("Type the formula, under Survey Function."))
  warnings <- character()
  result <- .stmTry(withCallingHandlers({
    data <- .stmPrepare(options)
    fun <- if (identical(options$fun, "other")) .stmBlank(options$funOther) else options$fun
    if (is.null(fun)) .quitAnalysis(gettext("Type the name of the function."))
    surveytablemaker::estimate_survey(
      data, fun = fun, formula = .stmBlank(options$formula), args = options$args %||% "", then = options$then %||% "",
      design = .stmDesign(options), filter = options$filter %||% "", year = .stmBlank(options$yearVariable),
      conf_level = .stmConfLevel(options$confLevel)
    )
  }, warning = function(w) {
    warnings <<- c(warnings, conditionMessage(w))
    invokeRestart("muffleWarning")
  }))
  attr(result, "jasp_warnings") <- unique(warnings)
  result
}

.stmResultsTable <- function(jaspResults, result) {
  r <- result$results
  if (all(is.na(r$year))) r$year <- NULL
  r <- r[, vapply(r, function(x) !all(is.na(x)), logical(1)), drop = FALSE]
  level <- paste0(100 * attr(result, "conf_level"), "%")

  table <- createJaspTable(title = attr(result, "call_text"))
  table$dependOn("runNow")
  table$position <- 1
  titles <- c(year = gettext("Year"), part = "", term = "", estimate = gettext("Estimate"), se = gettext("SE"),
              ci_lower = gettext("Lower"), ci_upper = gettext("Upper"), statistic = gettext("Statistic"),
              statistic_name = "", df = gettext("df"), df2 = gettext("df2"), p_value = gettext("p"))
  for (v in names(r)) {
    title <- if (v %in% names(titles)) titles[[v]] else v
    if (v == "p_value") {
      table$addColumnInfo(name = v, title = title, type = "pvalue")
    } else if (v %in% c("ci_lower", "ci_upper")) {
      table$addColumnInfo(name = v, title = title, type = "number", format = "sf:4",
                          overtitle = gettextf("%s confidence interval", level))
    } else if (v %in% c("estimate", "se", "statistic", "df", "df2")) {
      table$addColumnInfo(name = v, title = title, type = "number", format = "sf:4")
    } else if (is.numeric(r[[v]])) {
      table$addColumnInfo(name = v, title = title, type = if (v == "year") "string" else "number")
      if (v == "year") r[[v]] <- as.character(r[[v]])
    } else {
      table$addColumnInfo(name = v, title = title, type = "string", combine = v %in% c("year", "part"))
      r[[v]] <- ifelse(is.na(r[[v]]), "", as.character(r[[v]]))
    }
  }
  if (nrow(r) > 0) table$setData(r)

  n <- result$n
  table$addFootnote(gettextf("Standard errors: %s.", attr(result, "design")))
  filter <- attr(result, "filter_label")
  if (!is.null(filter)) table$addFootnote(gettextf("Records included: %s.", filter))
  table$addFootnote(gettextf("N (unweighted records): %s.",
                             paste0(ifelse(is.na(n$year), "", paste0(n$year, " ")), format(n$N, big.mark = ","),
                                    collapse = "; ")))
  if (nrow(r) == 0) table$addFootnote(gettext("This function gives no table of estimates. See its output below."))
  for (w in attr(result, "jasp_warnings")) table$addFootnote(w)
  jaspResults[["results"]] <- table
}

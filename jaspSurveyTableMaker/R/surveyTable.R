# The Survey Table analysis: surveytablemaker::estimate_table() with JASP's options

.stmTableOptions <- c("rows", "rowTotal", "rowTotalLabel", "columns", "colTotal", "colTotalLabel", "statistic",
                      "variables", "denominator", "quantile", "statFunction", "statArgs", "filter", "confLevel",
                      "ciMethod")

SurveyTable <- function(jaspResults, dataset = NULL, options, ...) {
  compute <- c(.stmDataOptions, .stmDesignOptions, .stmTableOptions)
  ready <- .stmReady(options) &&
    (options$statistic %in% c("count", "row_proportion", "row_percent", "col_proportion", "col_percent") ||
       !is.null(.stmNames(options$variables)))

  if (!ready) {
    intro <- createJaspHtml(text = gettext(paste(
      "Say where the data are, how the sample was drawn, and what to estimate: choose the statistic and type the",
      "variables to estimate it from. Create new variables with mutate statements, such as",
      "<code>Degree = as.numeric(SCHL &gt;= 20)</code>, and use them as rows, columns or analysis variables."
    )), title = gettext("Survey Table"))
    intro$dependOn(compute)
    jaspResults[["intro"]] <- intro
    return()
  }

  result <- .stmTableState(jaspResults, options, compute)
  .stmGridTables(jaspResults, options, result, compute)
  if (isTRUE(options$showAllCells)) .stmAllCells(jaspResults, result, compute)
  if (isTRUE(options$showCheck)) .stmCheckTables(jaspResults, options)
  if (isTRUE(options$showScript)) .stmScriptHtml(jaspResults, result, c(compute, "showScript"), position = 10)
  .stmSave(jaspResults, options, result, compute, position = 11)
  return()
}

.stmTableState <- function(jaspResults, options, compute) {
  if (!is.null(jaspResults[["stateTable"]])) {
    return(jaspResults[["stateTable"]]$object)
  }
  warnings <- character()
  result <- .stmTry(withCallingHandlers({
    data <- .stmPrepare(options)
    statistic <- options$statistic %||% "mean"
    surveytablemaker::estimate_table(
      data,
      rows        = .stmNames(options$rows),
      cols        = .stmNames(options$columns),
      statistic   = if (statistic == "function") .stmBlank(options$statFunction) %||% "svyciprop" else statistic,
      variable    = .stmNames(options$variables),
      args        = if (statistic == "function") options$statArgs,
      denominator = .stmBlank(options$denominator),
      design      = .stmDesign(options),
      filter      = options$filter %||% "",
      year        = .stmBlank(options$yearVariable),
      row_total   = if (isTRUE(options$rowTotal)) .stmBlank(options$rowTotalLabel) %||% "Total",
      col_total   = if (isTRUE(options$colTotal)) .stmBlank(options$colTotalLabel) %||% "Total",
      prob        = options$quantile %||% 0.5,
      conf_level  = .stmConfLevel(options$confLevel),
      ci_method   = options$ciMethod %||% "wald"
    )
  }, warning = function(w) {
    warnings <<- c(warnings, conditionMessage(w))
    invokeRestart("muffleWarning")
  }))
  attr(result, "jasp_warnings") <- unique(warnings)
  state <- createJaspState(result)
  state$dependOn(compute)
  jaspResults[["stateTable"]] <- state
  result
}

.stmGridTables <- function(jaspResults, options, result, compute) {
  shown <- list(
    c("showEstimates", "estimate",   gettext("Estimates")),
    c("showSE",        "se",         gettext("Standard errors")),
    c("showCI",        "ci",         gettextf("%s%% confidence intervals", 100 * attr(result, "conf_level"))),
    c("showRSE",       "rse",        gettext("Relative standard errors (SE / estimate)")),
    c("showMOE",       "moe",        gettextf("%s%% margins of error", 100 * attr(result, "conf_level"))),
    c("showDeff",      "deff",       gettext("Design effects")),
    c("showN",         "N",          gettext("N (unweighted records)")),
    c("showWeightedN", "weighted_N", gettext("Weighted N (sum of weights)")),
    c("showClusters",  "N_clusters", gettext("Number of clusters"))
  )
  shown <- Filter(function(s) isTRUE(options[[s[1]]]), shown)
  shown <- Filter(function(s) s[2] == "ci" || (!is.null(result[[s[2]]]) && !all(is.na(result[[s[2]]]))), shown)

  container <- createJaspContainer(title = gettext("Tables"))
  container$dependOn(c(compute, vapply(shown, `[`, "", 1), "showEstimates", "showSE", "showCI", "showRSE", "showMOE",
                       "showDeff", "showN", "showWeightedN", "showClusters", "markFlags"))
  container$position <- 1
  jaspResults[["tables"]] <- container

  notes <- c(
    gettextf("Standard errors: %s.", attr(result, "design")),
    if (!is.null(attr(result, "filter_label"))) {
      gettextf("Records included: %s.", attr(result, "filter_label"))
    },
    attr(result, "jasp_warnings")
  )

  k <- 0
  for (v in unique(result$variable)) {
    for (yr in unique(result$year[result$variable == v])) {
      k <- k + 1
      title <- paste0(v, if (!is.na(yr)) paste0(", ", yr))
      group <- createJaspContainer(title = title)
      container[[paste0("block", k)]] <- group
      for (i in seq_along(shown)) {
        table <- .stmGridTable(result, shown[[i]][2], shown[[i]][3], yr, v,
                               mark = isTRUE(options$markFlags) && shown[[i]][2] == "estimate")
        for (note in notes) table$addFootnote(note)
        group[[paste0("table", i)]] <- table
      }
    }
  }
}

# One value of every cell of one variable and year, laid out like the table
.stmGridTable <- function(result, value, title, year, variable, mark) {
  proportion <- isTRUE(attr(result, "proportion"))
  percent <- isTRUE(attr(result, "percent"))
  counts <- attr(result, "statistic") %in% c("total", "count")
  format <- switch(value,
    estimate = , ci = if (proportion) "dp:1;pc" else if (percent) "dp:1" else if (counts) "dp:0" else "dp:3",
    se = , moe = if (proportion) "dp:2;pc" else if (percent) "dp:2" else if (counts) "dp:0" else "dp:3",
    rse = "dp:3", deff = "dp:2", weighted_N = "dp:0", NULL
  )
  type <- if (value %in% c("N", "N_clusters")) "integer" else "number"

  grid <- surveytablemaker::as_grid(result, if (value == "ci") "ci_lower" else value, year = year, variable = variable)
  upper <- if (value == "ci") surveytablemaker::as_grid(result, "ci_upper", year = year, variable = variable)
  label_cols <- intersect(c("row_var", "group"), names(grid))
  value_cols <- setdiff(names(grid), label_cols)
  levels <- .stmLevels(result, year, variable)
  overtitle <- ifelse(levels$cols$var == "(total)", NA, levels$cols$var)

  table <- createJaspTable(title = title)
  if ("row_var" %in% names(grid)) {
    table$addColumnInfo(name = "row_var", title = gettext("Rows"), type = "string", combine = TRUE)
  }
  table$addColumnInfo(name = "group", title = "", type = "string")
  ids <- paste0("c", seq_along(value_cols))
  for (j in seq_along(value_cols)) {
    if (value == "ci") {
      table$addColumnInfo(name = paste0(ids[j], "l"), title = gettext("Lower"), type = type, format = format,
                          overtitle = value_cols[j])
      table$addColumnInfo(name = paste0(ids[j], "u"), title = gettext("Upper"), type = type, format = format,
                          overtitle = value_cols[j])
    } else {
      info <- list(name = ids[j], title = levels$cols$level[j], type = type)
      if (!is.null(format)) info$format <- format
      if (!is.na(overtitle[j])) info$overtitle <- overtitle[j]
      do.call(table$addColumnInfo, info)
    }
  }

  cell <- function(x) if (is.na(x)) "" else x
  for (i in seq_len(nrow(grid))) {
    row <- list(group = grid$group[i])
    if ("row_var" %in% names(grid)) row$row_var <- grid$row_var[i]
    for (j in seq_along(value_cols)) {
      if (value == "ci") {
        row[[paste0(ids[j], "l")]] <- cell(grid[[value_cols[j]]][i])
        row[[paste0(ids[j], "u")]] <- cell(upper[[value_cols[j]]][i])
      } else {
        row[[ids[j]]] <- cell(grid[[value_cols[j]]][i])
      }
    }
    table$addRows(row, rowNames = paste0("r", i))
  }

  if (mark) {
    cells <- as.data.frame(result)
    cells <- cells[cells$year %in% year & cells$variable == variable, ]
    flagged <- cells$flag_rse | cells$flag_extreme | cells$flag_se_zero | cells$flag_small_n
    i <- match(paste(cells$row_var, cells$row), paste(levels$rows$var, levels$rows$level))
    j <- match(paste(cells$col_var, cells$col), paste(levels$cols$var, levels$cols$level))
    for (k in which(flagged & !is.na(i) & !is.na(j))) {
      table$addFootnote(gettext("Relative standard error of 0.25 or more, a proportion of 2% or less or 98% or more, a standard error of zero, or fewer than 30 records."),
                        colNames = ids[j[k]], rowNames = paste0("r", i[k]))
    }
  }
  table
}

# The row and column groups that have cells in one year and variable, in the order of the table
.stmLevels <- function(result, year, variable) {
  pick <- result$year %in% year & result$variable %in% variable
  rows <- attr(result, "row_levels")
  cols <- attr(result, "col_levels")
  list(
    rows = rows[paste(rows$var, rows$level) %in% paste(result$row_var, result$row)[pick], ],
    cols = cols[paste(cols$var, cols$level) %in% paste(result$col_var, result$col)[pick], ]
  )
}

.stmAllCells <- function(jaspResults, result, compute) {
  cells <- as.data.frame(result)
  if (all(is.na(cells$year))) cells$year <- NULL
  table <- .stmDataTable(cells, gettext("All cells"))
  table$dependOn(c(compute, "showAllCells"))
  table$position <- 2
  jaspResults[["allCells"]] <- table
}

.stmCheckTables <- function(jaspResults, options) {
  if (!is.null(jaspResults[["check"]])) return()
  container <- createJaspContainer(title = gettext("Counts of the new variables (N, unweighted records)"))
  container$dependOn(c(.stmDataOptions, "yearVariable", "showCheck"))
  container$position <- 3
  jaspResults[["check"]] <- container

  made <- names(.stmTry(surveytablemaker::parse_mutate(options$createVariables %||% "")))
  if (length(made) == 0) {
    container[["none"]] <- createJaspHtml(text = gettext("There are no new variables to count. Create them under 'Create Variables and Keep Records'."))
    return()
  }
  data <- .stmTry(.stmPrepare(options))
  made <- intersect(made, names(data))
  year <- .stmBlank(options$yearVariable)
  counts <- .stmTry(surveytablemaker::check_variables(data, made, by = if (!is.null(year) && year %in% names(data)) year))
  for (v in names(counts)) container[[v]] <- .stmDataTable(counts[[v]], v)
}

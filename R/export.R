#' Save results to Excel, with the script that made them
#'
#' Writes an Excel workbook, and an R script with the same name that ends in `.R`.
#'
#' For a table from [estimate_table()] or [add_estimates()] the workbook has:
#'
#' * one sheet for each value of the cells, laid out like the table, with a block for each analysis variable and
#'   year: `Estimates`, `Standard errors`, `CI lower`, `CI upper`, `Relative SE` (standard error / estimate),
#'   `Margins of error`, `Design effects`, `N` (the survey records behind each estimate), `Weighted N`, `Clusters`
#'   (for designs with clusters), and `Flags` (the flags each cell meets);
#' * `All cells`: one row per cell, with the flags;
#' * `About`: the statistic, the weights and the records included;
#' * `Script`: the R code that makes the table again.
#'
#' For a result of [estimate_survey()] it has `Results` (the tidy table), `Output` (what the 'survey' package
#' prints), `About` and `Script`.
#'
#' @param x Result of [estimate_table()], [add_estimates()] or [estimate_survey()].
#' @param file Path of the workbook. It should end in `.xlsx`.
#' @param title Title to put at the top of each sheet.
#' @param script `TRUE` to save the script next to the workbook.
#' @param overwrite `TRUE` to replace existing files.
#' @return The paths of the files written, invisibly.
#' @examples
#' # Share of 16 to 24 year olds neither working nor in school, by state
#' x <- estimate_table(
#'   acs_example, rows = "STATE", statistic = "mean", variable = "Disconnected",
#'   design = design_acs(), year = "YEAR", filter = "AGEP >= 16 & AGEP <= 24",
#'   mutate = "
#'     # ESR 3 unemployed, 6 not in labor force. SCH 1 not enrolled; 2 and 3 enrolled.
#'     Disconnected = as.numeric(ESR %in% c(3, 6) & SCH == 1)
#'   "
#' )
#' files <- write_estimates(x, tempfile(fileext = ".xlsx"), title = "Made-up data")
#' files
#' @export
write_estimates <- function(x, file, title = NULL, script = TRUE, overwrite = FALSE) {
  if (!inherits(x, c("survey_estimates", "survey_result"))) {
    stop("`x` must be a result of estimate_table(), add_estimates() or estimate_survey().", call. = FALSE)
  }
  if (!grepl("\\.xlsx$", file, ignore.case = TRUE)) file <- paste0(file, ".xlsx")
  script_file <- sub("\\.xlsx$", ".R", file, ignore.case = TRUE)
  planned <- c(file, if (script) script_file)
  if (!overwrite && any(file.exists(planned))) {
    stop(paste(planned[file.exists(planned)], collapse = " and "),
         " already exists. Use overwrite = TRUE to replace it.", call. = FALSE)
  }

  wb <- openxlsx::createWorkbook()
  bold <- openxlsx::createStyle(textDecoration = "bold")
  if (inherits(x, "survey_result")) {
    result_sheets(wb, x, title, bold)
  } else {
    table_sheets(wb, x, title, bold)
  }

  code <- table_script(x, excel_file = basename(file))
  openxlsx::addWorksheet(wb, "Script")
  openxlsx::writeData(wb, "Script", code)
  openxlsx::setColWidths(wb, "Script", cols = 1, widths = 120)

  openxlsx::saveWorkbook(wb, file, overwrite = overwrite)
  if (script) save_script(x, script_file, excel_file = basename(file), overwrite = overwrite)
  invisible(planned)
}

table_sheets <- function(wb, x, title, bold) {
  ratio <- isTRUE(attr(x, "proportion"))
  pct <- isTRUE(attr(x, "percent"))
  level <- paste0(100 * attr(x, "conf_level"), "%")
  number <- if (ratio) "0.0%" else if (pct) "0.0\"%\"" else "#,##0.0##"
  spread <- if (ratio) "0.00%" else if (pct) "0.00" else "#,##0.0##"

  # One sheet for each value of the cells. Each sheet has every variable and year, laid out like the table.
  sheets <- data.frame(
    value  = c("estimate", "se", "ci_lower", "ci_upper", "rse", "moe", "deff", "N", "weighted_N", "N_clusters",
               "flags"),
    sheet  = c("Estimates", "Standard errors", "CI lower", "CI upper", "Relative SE", "Margins of error",
               "Design effects", "N", "Weighted N", "Clusters", "Flags"),
    title  = c("Estimates", "Standard errors", paste(level, "confidence intervals: lower limit"),
               paste(level, "confidence intervals: upper limit"),
               "Relative standard errors: standard error / estimate. Larger is less reliable; 0.25 or more is flagged",
               paste(level, "margins of error: half the width of the confidence interval"),
               "Design effects: the variance of the estimate divided by the variance of a simple random sample",
               "N: the number of survey records (cases) behind each estimate",
               "Weighted N: the sum of the weights of those records, an estimate of the number of people",
               "Number of clusters (primary sampling units) with records in each cell",
               "Flags of each cell (empty when none): RSE = relative standard error of 0.25 or more; extreme = proportion of 2% or less or 98% or more; SE zero = standard error of zero; small N = fewer than 30 records"),
    format = c(number, spread, number, number, "0.000", spread, "0.00", "#,##0", "#,##0", "#,##0", "@")
  )
  have <- vapply(sheets$value, function(v) v == "flags" || (!is.null(x[[v]]) && !all(is.na(x[[v]]))), logical(1))
  sheets <- sheets[have, ]
  flags <- flag_text(x)

  for (k in seq_len(nrow(sheets))) {
    sheet <- sheets$sheet[k]
    openxlsx::addWorksheet(wb, sheet)
    head <- c(title %||% "Survey estimates", sheets$title[k], about_lines(x))
    openxlsx::writeData(wb, sheet, head, startRow = 1)
    openxlsx::addStyle(wb, sheet, bold, rows = 1:2, cols = 1)
    r <- length(head) + 2
    for (v in unique(x$variable)) {
      for (yr in unique(x$year[x$variable == v])) {
        heading <- paste0(v, if (!is.na(yr)) paste0(", ", yr))
        grid <- if (sheets$value[k] == "flags") {
          layout_grid(x, flags, year = yr, variable = v)
        } else {
          as_grid(x, sheets$value[k], year = yr, variable = v)
        }
        openxlsx::writeData(wb, sheet, heading, startRow = r)
        openxlsx::addStyle(wb, sheet, bold, rows = r, cols = 1)
        openxlsx::writeData(wb, sheet, grid, startRow = r + 1, headerStyle = bold, keepNA = TRUE,
                            na.string = "no records")
        first_number <- if ("row_var" %in% names(grid)) 3 else 2
        openxlsx::addStyle(wb, sheet, openxlsx::createStyle(numFmt = sheets$format[k]),
                           rows = (r + 2):(r + 1 + nrow(grid)), cols = first_number:ncol(grid), gridExpand = TRUE)
        r <- r + nrow(grid) + 3
      }
    }
    openxlsx::setColWidths(wb, sheet, cols = 1:2, widths = 24)
    openxlsx::setColWidths(wb, sheet, cols = 3:60, widths = if (sheets$value[k] == "flags") 22 else 14)
  }

  cells <- as.data.frame(x)
  if (all(is.na(cells$year))) cells$year <- NULL
  openxlsx::addWorksheet(wb, "All cells")
  openxlsx::writeData(wb, "All cells", cells, headerStyle = bold, keepNA = TRUE, na.string = "")
  openxlsx::freezePane(wb, "All cells", firstRow = TRUE)
  openxlsx::setColWidths(wb, "All cells", cols = seq_along(cells), widths = 15)

  openxlsx::addWorksheet(wb, "About")
  openxlsx::writeData(wb, "About", c(title %||% "Survey estimates", about_lines(x), "",
                                     paste0(sheets$sheet, ": ", sheets$title), flag_lines()))
  openxlsx::setColWidths(wb, "About", cols = 1, widths = 120)
}

# The flags of each cell as text, such as "RSE; small N"
flag_text <- function(x) {
  parts <- cbind(ifelse(x$flag_rse, "RSE", ""), ifelse(x$flag_extreme, "extreme", ""),
                 ifelse(x$flag_se_zero, "SE zero", ""), ifelse(x$flag_small_n, "small N", ""))
  apply(parts, 1, function(p) paste(p[nzchar(p)], collapse = "; "))
}

result_sheets <- function(wb, x, title, bold) {
  about <- c(
    title %||% paste0("Results of ", attr(x, "fun"), "()"),
    paste("Call:", attr(x, "call_text")),
    paste("Standard errors:", attr(x, "design")),
    if (!is.null(filter_label(attr(x, "filter")))) paste("Records included:", filter_label(attr(x, "filter"))),
    paste0("Confidence level: ", 100 * attr(x, "conf_level"), "%"),
    paste0("N (unweighted records)", ifelse(is.na(x$n$year), "", paste0(", ", x$n$year)), ": ",
           format(x$n$N, big.mark = ","), "; weighted N: ", format(round(x$n$weighted_N), big.mark = ","))
  )
  results <- x$results
  if (all(is.na(results$year))) results$year <- NULL
  openxlsx::addWorksheet(wb, "Results")
  openxlsx::writeData(wb, "Results", about[1], startRow = 1)
  openxlsx::addStyle(wb, "Results", bold, rows = 1, cols = 1)
  openxlsx::writeData(wb, "Results", results, startRow = 3, headerStyle = bold, keepNA = TRUE, na.string = "")
  openxlsx::setColWidths(wb, "Results", cols = seq_along(results), widths = 16)

  openxlsx::addWorksheet(wb, "Output")
  shown <- unlist(lapply(names(x$output), function(n) c(if (n != "All") paste("====", n, "===="), x$output[[n]], "")))
  openxlsx::writeData(wb, "Output", shown)
  openxlsx::addStyle(wb, "Output", openxlsx::createStyle(fontName = "Courier New"), rows = seq_along(shown), cols = 1)
  openxlsx::setColWidths(wb, "Output", cols = 1, widths = 120)

  openxlsx::addWorksheet(wb, "About")
  openxlsx::writeData(wb, "About", about)
  openxlsx::setColWidths(wb, "About", cols = 1, widths = 120)
}

about_lines <- function(x) {
  filter <- attr(x, "filter")
  c(
    paste("Statistic:", describe_statistic(x)),
    paste("Standard errors:", attr(x, "design")),
    paste0("Confidence level: ", 100 * attr(x, "conf_level"), "%",
           if (!identical(attr(x, "ci_method"), "wald")) paste0(" (", attr(x, "ci_method"), " intervals for proportions)")),
    if (!is.null(filter_label(filter))) paste("Records included:", filter_label(filter)),
    "No cells are suppressed. N is the number of survey records; weighted N is the sum of their weights."
  )
}

flag_lines <- function() {
  c("",
    "Flags in the 'All cells' sheet. They are information only.",
    "flag_rse: relative standard error of 0.25 or more",
    "flag_extreme: proportion of 0.02 or less, or 0.98 or more",
    "flag_se_zero: standard error of zero or missing, which happens in cells with few records",
    "flag_small_n: fewer than 30 records")
}

# Excel sheet names have at most 31 characters, some characters are not allowed, and names must differ
sheet_name <- function(name, used) {
  name <- substr(gsub("[][*?:/\\\\]", " ", name), 1, 28)
  candidate <- name
  i <- 2
  while (tolower(candidate) %in% tolower(used)) {
    candidate <- paste(name, i)
    i <- i + 1
  }
  candidate
}

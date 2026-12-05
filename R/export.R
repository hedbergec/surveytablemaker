#' Save a table to Excel, with the script that made it
#'
#' Writes an Excel workbook, and an R script with the same name that ends in `.R`. The workbook has:
#'
#' * one sheet for each analysis variable, with blocks for the estimates, standard errors,
#'   relative standard errors, margins of error, N and weighted N of every year;
#' * `All cells`: one row per cell, with the flags;
#' * `About`: the statistic, the weights and the records included;
#' * `Script`: the R code that makes the table again.
#'
#' @param x Result of [estimate_table()] or [add_estimates()].
#' @param file Path of the workbook. It should end in `.xlsx`.
#' @param title Title to put at the top of each sheet.
#' @param script `TRUE` to save the script next to the workbook.
#' @param overwrite `TRUE` to replace existing files.
#' @return The paths of the files written, invisibly.
#' @examples
#' x <- estimate_table(acs_example, rows = "SEX", statistic = "mean", variable = "AGEP")
#' files <- write_estimates(x, tempfile(fileext = ".xlsx"), title = "Mean age by sex")
#' files
#' @export
write_estimates <- function(x, file, title = NULL, script = TRUE, overwrite = FALSE) {
  if (!inherits(x, "survey_estimates")) {
    stop("`x` must be a result of estimate_table() or add_estimates().", call. = FALSE)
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
  ratio <- isTRUE(attr(x, "proportion"))
  level <- paste0(100 * attr(x, "conf_level"), "%")
  blocks <- data.frame(
    value  = c("estimate", "se", "rse", "moe", "N", "weighted_N"),
    title  = c("Estimates", "Standard errors", "Relative standard errors (SE / estimate)",
               paste(level, "margins of error"), "N (unweighted records)",
               if (isTRUE(attr(x, "monthly_average"))) "Weighted N (monthly average)" else "Weighted N (sum of weights)"),
    format = c(if (ratio) "0.0%" else "#,##0.0##", if (ratio) "0.00%" else "#,##0.0##", "0.000",
               if (ratio) "0.00%" else "#,##0.0##", "#,##0", "#,##0")
  )
  if (all(is.na(x$weighted_N))) blocks <- blocks[blocks$value != "weighted_N", ]

  used <- character()
  for (v in unique(x$variable)) {
    sheet <- sheet_name(v, c(used, "All cells", "About", "Script"))
    used <- c(used, sheet)
    openxlsx::addWorksheet(wb, sheet)
    openxlsx::writeData(wb, sheet, c(title %||% v, about_lines(x)), startRow = 1)
    openxlsx::addStyle(wb, sheet, bold, rows = 1, cols = 1)
    r <- length(about_lines(x)) + 3

    for (yr in unique(x$year[x$variable == v])) {
      for (b in seq_len(nrow(blocks))) {
        heading <- paste0(if (!is.na(yr)) paste0(yr, ": "), blocks$title[b])
        grid <- as_grid(x, blocks$value[b], year = yr, variable = v)
        openxlsx::writeData(wb, sheet, heading, startRow = r)
        openxlsx::addStyle(wb, sheet, bold, rows = r, cols = 1)
        openxlsx::writeData(wb, sheet, grid, startRow = r + 1, headerStyle = bold, keepNA = TRUE, na.string = "no records")
        first_number <- if ("row_var" %in% names(grid)) 3 else 2
        openxlsx::addStyle(wb, sheet, openxlsx::createStyle(numFmt = blocks$format[b]),
                           rows = (r + 2):(r + 1 + nrow(grid)), cols = first_number:ncol(grid), gridExpand = TRUE)
        r <- r + nrow(grid) + 4
      }
    }
    openxlsx::setColWidths(wb, sheet, cols = 1:2, widths = 24)
    openxlsx::setColWidths(wb, sheet, cols = 3:40, widths = 14)
  }

  cells <- as.data.frame(x)
  if (all(is.na(cells$year))) cells$year <- NULL
  openxlsx::addWorksheet(wb, "All cells")
  openxlsx::writeData(wb, "All cells", cells, headerStyle = bold, keepNA = TRUE, na.string = "")
  openxlsx::freezePane(wb, "All cells", firstRow = TRUE)
  openxlsx::setColWidths(wb, "All cells", cols = seq_along(cells), widths = 15)

  openxlsx::addWorksheet(wb, "About")
  openxlsx::writeData(wb, "About", c(title %||% "Survey estimates", about_lines(x), flag_lines()))
  openxlsx::setColWidths(wb, "About", cols = 1, widths = 120)

  code <- table_script(x, excel_file = basename(file))
  openxlsx::addWorksheet(wb, "Script")
  openxlsx::writeData(wb, "Script", code)
  openxlsx::setColWidths(wb, "Script", cols = 1, widths = 120)

  openxlsx::saveWorkbook(wb, file, overwrite = overwrite)
  if (script) save_script(x, script_file, excel_file = basename(file), overwrite = overwrite)
  invisible(planned)
}

about_lines <- function(x) {
  filter <- attr(x, "filter")
  c(
    paste("Statistic:", describe_statistic(x)),
    paste("Standard errors:", attr(x, "design")),
    if (!is.null(filter)) paste("Records included:", filter),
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

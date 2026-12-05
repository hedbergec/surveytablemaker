#' Write a script that reproduces a table
#'
#' Every result remembers how it was made: the files that were read, the mutate statements, and the settings of the
#' table. `save_script()` writes these as an R script that makes the same table again.
#' `table_script()` returns the script as text. [write_estimates()] and the app save a script
#' next to every Excel file.
#'
#' The script knows about steps done with [read_acs_pums()], [read_cps_ipums()], [read_survey_file()],
#' [apply_mutate()] and [estimate_table()]. If you changed the data in another way, or started
#' from your own design object, the script has a comment where you need to add that step.
#'
#' @param x Result of [estimate_table()] or [add_estimates()].
#' @param file Path of the script to write. It should end in `.R`.
#' @param excel_file Name of the Excel file the script should write, or `NULL` for none.
#' @param overwrite `TRUE` to replace an existing file.
#' @return `save_script()` returns the path, invisibly. `table_script()` returns a character
#'   vector with one element per line.
#' @examples
#' x <- estimate_table(
#'   acs_example, rows = "Sex", statistic = "mean", variable = "Degree",
#'   mutate = "
#'     Sex    = if_else(SEX == 1, 'Male', 'Female')
#'     Degree = as.numeric(SCHL >= 20)
#'   "
#' )
#' cat(table_script(x), sep = "\n")
#'
#' # The script makes the same table
#' file <- save_script(x, tempfile(fileext = ".R"))
#' again <- new.env()
#' source(file, local = again)
#' all.equal(as_grid(x), as_grid(again$result))
#' @export
save_script <- function(x, file, excel_file = NULL, overwrite = FALSE) {
  if (file.exists(file) && !overwrite) {
    stop(file, " already exists. Use overwrite = TRUE to replace it.", call. = FALSE)
  }
  writeLines(table_script(x, excel_file), file, useBytes = TRUE)
  invisible(file)
}

#' @rdname save_script
#' @export
table_script <- function(x, excel_file = NULL) {
  recipe <- attr(x, "recipe")
  if (is.null(recipe)) stop("This result has no record of how it was made.", call. = FALSE)

  top <- c(
    paste0("# Written by surveytablemaker ", utils::packageVersion("surveytablemaker"), " on ", format(Sys.Date())),
    paste0("# with ", R.version.string, ", survey ", utils::packageVersion("survey"),
           " and dplyr ", utils::packageVersion("dplyr")),
    "#",
    "# To install the package:",
    "#   install.packages(c(\"devtools\", \"remotes\"))",
    "#   devtools::install_github(\"hedbergec/surveytablemaker\")",
    "",
    "library(surveytablemaker)",
    "library(dplyr)",
    if (uses_survey(recipe)) "library(survey)",
    ""
  )
  body <- recipe_lines(recipe, "result", "")
  view <- c("# View the estimates and their standard errors", "as_grid(result)", "as_grid(result, \"se\")")
  if (!is.null(excel_file)) {
    view <- c(view, "", "# Save the table",
              paste0("write_estimates(result, ", deparse(excel_file), ", script = FALSE, overwrite = TRUE)"))
  }
  c(top, body, view)
}

# The survey package must be attached for the user's own design object or function
uses_survey <- function(recipe) {
  if (recipe$kind == "sum") return(uses_survey(recipe$a) || uses_survey(recipe$b))
  recipe$ready || !grepl("^\"", recipe$args$statistic)
}

# Lines that make one result. `suffix` keeps the objects of two tables apart.
recipe_lines <- function(recipe, name, suffix) {
  if (recipe$kind == "sum") {
    return(c(
      "# ---- First table ----", "", recipe_lines(recipe$a, "table_a", "_a"),
      "# ---- Second table ----", "", recipe_lines(recipe$b, "table_b", "_b"),
      "# ---- Sum of the two tables ----", "",
      paste0(name, " <- add_estimates(table_a, table_b, label = ", deparse(recipe$label), ")"), ""
    ))
  }

  data <- paste0("survey_data", suffix)
  lines <- "# Read the data"
  if (is.null(recipe$source)) {
    lines <- c(lines,
               "# The script does not know how this object was made. Add the steps that make it here.",
               paste0(data, " <- ", recipe$data_name))
  } else {
    lines <- c(lines, recipe$source_note, paste0(data, " <- ", recipe$source))
  }
  lines <- c(lines, "")

  if (length(recipe$mutate) > 0) {
    lines <- c(lines, "# Create the variables")
    if (recipe$ready) {
      lines <- c(lines, paste0(data, "$variables <- ", data, "$variables |>"))
    } else {
      lines <- c(lines, paste0(data, " <- ", data, " |>"))
    }
    statements <- unlist(Map(format_statement, names(recipe$mutate), recipe$mutate,
                             seq_along(recipe$mutate) < length(recipe$mutate)), use.names = FALSE)
    lines <- c(lines, "  mutate(", paste0("    ", statements), "  )", "")
  }

  args <- recipe$args
  arg_lines <- paste0("  ", c(data, paste0(format(names(args)), " = ", unlist(args))))
  arg_lines[-length(arg_lines)] <- paste0(arg_lines[-length(arg_lines)], ",")
  c(lines, "# Estimate the table", paste0(name, " <- estimate_table("), arg_lines, ")", "")
}

# `name = expression`, with one argument per line when it is long
format_statement <- function(name, expr, comma) {
  one <- paste(deparse(expr, width.cutoff = 500L), collapse = " ")
  end <- if (comma) "," else ""
  if (nchar(name) + nchar(one) <= 90 || !is.call(expr) || is.name(expr[[1]]) && !is_plain_function(expr[[1]])) {
    return(paste0(name, " = ", one, end))
  }
  args <- as.list(expr)[-1]
  arg_names <- names(args) %||% rep("", length(args))
  inner <- character()
  for (i in seq_along(args)) {
    last <- i == length(args)
    if (nzchar(arg_names[i])) {
      inner <- c(inner, format_statement(arg_names[i], args[[i]], !last))
    } else {
      piece <- format_statement("", args[[i]], !last)
      piece[1] <- sub("^ = ", "", piece[1])
      inner <- c(inner, piece)
    }
  }
  c(paste0(name, " = ", paste(deparse(expr[[1]]), collapse = ""), "("), paste0("  ", inner), paste0(")", end))
}

# TRUE for a function written as f(x), FALSE for an operator such as + or %in%
is_plain_function <- function(f) make.names(as.character(f)) == as.character(f) && !(as.character(f) %in% c("if", "for", "function"))

# R code for a call: code_call("f", list("a.csv", x = 1)) gives f("a.csv", x = 1). NULL arguments are left out.
code_call <- function(fun, args) {
  arg_names <- names(args) %||% rep("", length(args))
  keep <- !vapply(args, is.null, logical(1))
  values <- vapply(args[keep], code_value, character(1))
  shown <- ifelse(nzchar(arg_names[keep]), paste0(arg_names[keep], " = ", values), values)
  paste0(fun, "(", paste(shown, collapse = ", "), ")")
}

code_value <- function(value) {
  if (is.data.frame(value)) value <- as.list(value)
  if (is.list(value)) return(code_call("data.frame", value))
  paste(trimws(deparse(unname(value), width.cutoff = 500L)), collapse = " ")
}

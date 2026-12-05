#' Write a script that reproduces a result
#'
#' Every result remembers how it was made: the files that were read, the variables created, the records kept, the
#' weights and standard errors, and the settings of the estimate. `save_script()` writes these as an R script, with
#' comments, that makes the same result again. `table_script()` returns the script as text. [write_estimates()],
#' [write_survey_file()] and the app save a script next to every file they write.
#'
#' The script knows about steps done with [read_acs_pums()], [read_cps_ipums()], [read_survey_file()],
#' [set_data_source()], [apply_mutate()], [apply_subset()], [estimate_table()], [estimate_survey()] and
#' [add_estimates()]. Comments typed in mutate statements and conditions are kept. If you changed the data in
#' another way, or started from your own design object, the script has a comment where you need to add that step.
#'
#' @param x Result of [estimate_table()], [add_estimates()] or [estimate_survey()], or a data frame made with the
#'   functions above.
#' @param file Path of the script to write. It should end in `.R`.
#' @param excel_file Name of the Excel file the script should write, or `NULL` for none.
#' @param overwrite `TRUE` to replace an existing file.
#' @return `save_script()` returns the path, invisibly. `table_script()` returns a character
#'   vector with one element per line.
#' @examples
#' x <- estimate_table(
#'   acs_example, rows = "RaceEth", statistic = "mean", variable = "Degree",
#'   design = design_acs(), year = "YEAR", filter = "AGEP >= 25 & AGEP <= 64",
#'   mutate = "
#'     # HISP 2 to 24 is a Hispanic origin. RAC1P is race: 1 White, 2 Black.
#'     RaceEth = case_when(
#'       HISP > 1   ~ 'Hispanic',
#'       RAC1P == 1 ~ 'White',
#'       RAC1P == 2 ~ 'Black',
#'       TRUE       ~ 'Another group'      # every other race code
#'     )
#'     # SCHL 20 and up: associate degree or higher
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
  code <- if (inherits(x, c("survey_estimates", "survey_result"))) table_script(x, excel_file) else data_script(x)
  writeLines(code, file, useBytes = TRUE)
  invisible(file)
}

#' @rdname save_script
#' @export
table_script <- function(x, excel_file = NULL) {
  recipe <- attr(x, "recipe")
  if (is.null(recipe)) stop("This result has no record of how it was made.", call. = FALSE)

  what <- switch(recipe$kind, table = "a table of survey estimates", sum = "the sum of two tables of estimates",
                 survey = paste0("the results of ", recipe$fun, "() from the survey package"))
  body <- recipe_lines(recipe, "result", "")
  view <- if (recipe$kind == "survey") {
    c(section("Look at the results"),
      "result                  # the estimates, with standard errors and confidence intervals",
      "result$output           # what the survey package prints",
      "result$fits             # the objects the survey package returns, one per year")
  } else {
    c(section("Look at the results"),
      "result                  # the estimates, laid out as a table",
      "as_grid(result, \"se\")   # standard errors. Also \"ci_lower\", \"ci_upper\", \"rse\", \"moe\", \"deff\", \"N\", \"weighted_N\"",
      "as.data.frame(result)   # every cell, with its flags")
  }
  if (!is.null(excel_file)) {
    view <- c(view, "", section("Save the results"),
              paste0("write_estimates(result, ", deparse(excel_file), ", script = FALSE, overwrite = TRUE)"))
  }
  c(script_header(what), body, view)
}

# A script that makes a data set and saves it as a CSV file
data_script <- function(data, csv_file = NULL) {
  recipe <- attr(data, "stm_recipe")
  if (is.null(recipe)) stop("These data have no record of how they were made.", call. = FALSE)
  body <- data_lines(recipe, "survey_data", "data", ready = FALSE)
  save <- if (!is.null(csv_file)) {
    c(section("Save the data"),
      "# Blank cells in the file are missing values",
      paste0("data.table::fwrite(survey_data, ", deparse(csv_file), ", na = \"\")"))
  } else {
    c(section("Look at the data"), "dim(survey_data)")
  }
  c(script_header("a prepared data set"), body, save)
}

script_header <- function(what) {
  c(
    paste0("# This script makes ", what, "."),
    paste0("# Written by surveytablemaker ", utils::packageVersion("surveytablemaker"), " on ", format(Sys.Date()),
           ", with ", R.version.string, ","),
    paste0("# survey ", utils::packageVersion("survey"), " and dplyr ", utils::packageVersion("dplyr"), "."),
    "# Run it from top to bottom to make the same results again.",
    "#",
    "# To install the package:",
    "#   install.packages(c(\"devtools\", \"remotes\"))",
    "#   devtools::install_github(\"hedbergec/surveytablemaker\")",
    "",
    "library(surveytablemaker)   # reading files, designs, tables and scripts",
    "library(dplyr)              # mutate(), filter() and select()",
    "library(survey)             # the estimates and standard errors",
    ""
  )
}

section <- function(title) paste0("# ---- ", title, " ", strrep("-", max(3, 72 - nchar(title))))

# Lines that make one result. `suffix` keeps the objects of two tables apart.
recipe_lines <- function(recipe, name, suffix) {
  if (recipe$kind == "sum") {
    return(c(
      "# The sum adds two tables from independent samples, so each is made first.", "",
      section("First table"), "", recipe_lines(recipe$a, "table_a", "_a"),
      section("Second table"), "", recipe_lines(recipe$b, "table_b", "_b"),
      section(paste(if (identical(recipe$operation, "difference")) "Difference" else "Sum", "of the two tables")),
      "# Matching cells are combined. The standard error is the square root of the sum of the squared",
      "# standard errors, which is right for independent samples.",
      paste0(name, " <- add_estimates(table_a, table_b, label = ", deparse(recipe$label),
             if (identical(recipe$operation, "difference")) ", operation = \"difference\"", ")"), ""
    ))
  }

  data <- paste0(if (recipe$ready) "design_object" else "survey_data", suffix)
  design <- paste0("design", suffix)
  lines <- data_lines(recipe, data, recipe$data_name, recipe$ready)
  if (!recipe$ready) lines <- c(lines, design_lines(recipe$design, design))

  args <- recipe$args
  if (!recipe$ready) {
    # The design goes after the settings of the estimate
    args <- c(args, list(design = design))
  }
  arg_lines <- paste0("  ", c(data, arg_strings(args)))
  arg_lines[-length(arg_lines)] <- paste0(arg_lines[-length(arg_lines)], ",")

  if (recipe$kind == "survey") {
    explain <- c(
      paste0("# estimate_survey() makes the design, keeps the records of the filter (if any) as a subgroup of the"),
      "# whole design, and runs this function of the survey package:",
      paste0("#   ", recipe$call_text),
      if (!is.null(recipe$args$year)) "# once for each year, each year with its own design."
    )
    return(c(lines, section(paste0("Run ", recipe$fun, "()")), explain,
             paste0(name, " <- estimate_survey("), arg_lines, ")", ""))
  }
  c(lines, section("Estimate the table"), table_comments(recipe$args),
    paste0(name, " <- estimate_table("), arg_lines, ")", "")
}

table_comments <- function(args) {
  stat <- gsub("\"", "", args$statistic %||% "mean")
  what <- switch(stat,
    mean = "the weighted mean (a proportion for a 0/1 variable)",
    percent = "the share in each category",
    row_proportion = "the share of the row group that is in the column group (each row adds to 1)",
    col_proportion = "the share of the column group that is in the row group (each column adds to 1)",
    row_percent = "the percent of the row group that is in the column group (each row adds to 100)",
    col_percent = "the percent of the column group that is in the row group (each column adds to 100)",
    total = "the weighted total",
    count = "the number of people (the sum of the weights)",
    median = "the median",
    quantile = "a quantile",
    ratio = "a ratio of two weighted totals",
    variance = "the population variance",
    paste0("the result of ", stat, "() from the survey package")
  )
  c(
    paste0("# Each cell is ", what, ", for one row group and one column group."),
    "# Each row or column variable is a block of rows or columns; the totals include everyone.",
    if (!is.null(args$filter)) {
      c("# Only the records that meet the filter are estimated. The design keeps all records, so the",
        "# standard errors are those of a subgroup (domain) of the whole sample.")
    },
    if (!is.null(args$year)) "# Each value of the year variable is a separate sample, with its own design."
  )
}

# Read the data and repeat the steps done to it
data_lines <- function(recipe, data, data_name, ready) {
  lines <- section("Read the data")
  if (ready) {
    lines <- c(lines,
               "# The results were made from a design object of the survey package. Make it here, for example",
               "# with svydesign() or svrepdesign().",
               paste0(data, " <- ", data_name))
  } else if (is.null(recipe$source)) {
    lines <- c(lines,
               "# The script does not know how these data were made. Add the steps that make them here.",
               paste0(data, " <- ", data_name))
  } else {
    lines <- c(lines, recipe$source_note, paste0(data, " <- ", recipe$source))
  }
  lines <- c(lines, "")
  target <- if (ready) paste0(data, "$variables") else data
  for (step in recipe$steps) lines <- c(lines, step_lines(step, target), "")
  lines
}

step_lines <- function(step, data) {
  if (step$kind == "mutate") {
    return(c(
      section("Create variables"),
      "# Each statement makes one new variable from variables already in the data.",
      paste0(data, " <- ", data, " |>"),
      "  mutate(",
      piece_lines(step$pieces, step$after, named = TRUE),
      "  )"
    ))
  }
  lines <- c(
    section("Keep records and variables"),
    if (!is.null(step$pieces)) {
      c("# Records that do not meet the conditions, or where they are missing, are dropped",
        paste0("# (", format(step$n_before, big.mark = ","), " records before, ", format(step$n_after, big.mark = ","),
               " after)."))
    },
    if (!is.null(step$select)) "# Only the variables listed are kept.",
    paste0(data, " <- ", data, " |>")
  )
  if (!is.null(step$pieces)) {
    lines <- c(lines, "  filter(", piece_lines(step$pieces, step$after, named = FALSE),
               paste0("  )", if (!is.null(step$select)) " |>"))
  }
  if (!is.null(step$select)) {
    names_code <- ifelse(make.names(step$select) == step$select, step$select, paste0("`", step$select, "`"))
    lines <- c(lines, "  select(", paste0("    ", wrap_names(names_code)), "  )")
  }
  lines
}

# Statements or conditions with their comments, indented for a mutate( ) or filter( ) call
piece_lines <- function(pieces, after, named) {
  out <- character()
  for (i in seq_along(pieces)) {
    p <- pieces[[i]]
    code <- reindent(p$code, p$indent %||% 0)
    if (named) {
      label <- if (make.names(p$name) == p$name) p$name else paste0("`", p$name, "`")
      code[1] <- paste0(label, " = ", code[1])
    }
    if (i < length(pieces)) code[length(code)] <- paste0(code[length(code)], ",")
    if (length(p$trailing) > 0) code[length(code)] <- paste0(code[length(code)], "  ", paste(p$trailing, collapse = " "))
    if (length(p$before) > 0 && i > 1) out <- c(out, "")
    out <- c(out, indent4(trimws(p$before)), indent4(code))
  }
  c(out, indent4(trimws(after)))
}

indent4 <- function(x) if (length(x) == 0) character() else paste0("    ", x)

# The first line as it is. Later lines keep their place relative to where the statement started (`margin`, the
# number of spaces before it), or to the least indented line if that is further left.
reindent <- function(code, margin = 0) {
  code <- sub("\\s+$", "", code)
  if (length(code) <= 1) return(trimws(code))
  rest <- code[-1]
  filled <- rest[nzchar(trimws(rest))]
  least <- if (length(filled) == 0) 0 else min(nchar(filled) - nchar(sub("^ +", "", filled)))
  margin <- min(margin, least)
  c(trimws(code[1]), ifelse(nzchar(trimws(rest)), substring(rest, margin + 1), ""))
}

wrap_names <- function(x, width = 90) {
  lines <- character()
  current <- ""
  for (i in seq_along(x)) {
    piece <- paste0(x[i], if (i < length(x)) ",")
    if (nchar(current) > 0 && nchar(current) + nchar(piece) + 1 > width) {
      lines <- c(lines, current)
      current <- piece
    } else {
      current <- if (nchar(current) == 0) piece else paste(current, piece)
    }
  }
  c(lines, current)
}

design_lines <- function(design, name) {
  c(
    section("Weights and standard errors"),
    paste0("# ", design$label),
    paste0("#   ", design_details(design)),
    paste0(name, " <- ", design$code),
    ""
  )
}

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

# A string literal that keeps the lines of the text, for conditions with comments
code_string <- function(text) {
  text <- gsub("\\", "\\\\", text, fixed = TRUE)
  text <- gsub("\"", "\\\"", text, fixed = TRUE)
  paste0("\"", text, "\"")
}

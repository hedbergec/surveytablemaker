#' Create variables from mutate statements written as text
#'
#' Reads statements typed by a user and adds the variables to a data frame. Three styles are
#' accepted:
#'
#' * one statement per line: `Adult = AGEP >= 18`
#' * statements separated by commas, as they appear inside `mutate()`
#' * a complete `mutate()` call or pipeline, such as `acs |> mutate(Adult = AGEP >= 18)`
#'
#' Every 'dplyr' function can be used in a statement, as can anything loaded in the R session. Later statements can
#' use variables created by earlier ones. Comments are kept: the script written by [save_script()] has the
#' statements with their comments, inside a `mutate()` call.
#'
#' @param data A data frame.
#' @param text Character vector with the statements.
#' @return `apply_mutate()` returns `data` with the new variables. `parse_mutate()` returns a
#'   named list of expressions.
#' @seealso [apply_subset()] to keep some records or variables, [check_variables()] to check new variables.
#' @examples
#' # Recodes of the raw codes in an ACS PUMS person file (here the made-up acs_example).
#' # The codes are in ?acs_example and the Census PUMS Data Dictionary.
#' acs <- apply_mutate(acs_example, "
#'   # Race and ethnicity from the Hispanic origin (HISP) and race (RAC1P) questions.
#'   # HISP 1 is not Hispanic; 2 to 24 are Mexican, Puerto Rican, Cuban and other origins.
#'   RaceEth = case_when(
#'     HISP > 1       ~ 'Hispanic',
#'     RAC1P == 1     ~ 'White',
#'     RAC1P == 2     ~ 'Black',
#'     RAC1P %in% 3:5 ~ 'American Indian or Alaska Native',
#'     RAC1P %in% 6:7 ~ 'Asian or Pacific Islander',
#'     RAC1P %in% 8:9 ~ 'Another race or two or more races'
#'   ),
#'
#'   # Highest level of school (SCHL). SCHL is missing for children under 3.
#'   Education = case_when(
#'     SCHL <= 15 ~ 'No high school diploma',
#'     SCHL <= 17 ~ 'High school diploma or GED',
#'     SCHL <= 19 ~ 'Some college, no degree',
#'     SCHL == 20 ~ 'Associate degree',
#'     SCHL >= 21 ~ 'Bachelor degree or higher'
#'   ),
#'
#'   # Working: ESR 1, 2, 4 and 5 are employed (civilian or armed forces)
#'   Working = ESR %in% c(1, 2, 4, 5)
#' ")
#'
#' # Check each new variable against the codes it was made from.
#' # A code in the wrong group, or a code left as NA, shows up here.
#' table(acs$HISP, acs$RaceEth, useNA = "ifany")
#' table(acs$SCHL, acs$Education, useNA = "ifany")
#'
#' # The same groups from an IPUMS CPS file. The codes differ:
#' # HISPAN 0 is not Hispanic, 100 to 612 are Hispanic origins, 901 and 902 are unknown.
#' cps <- apply_mutate(cps_example, "
#'   RaceEth = case_when(
#'     HISPAN >= 100 & HISPAN <= 612 ~ 'Hispanic',
#'     RACE == 100                   ~ 'White',
#'     RACE == 200                   ~ 'Black',
#'     RACE == 300                   ~ 'American Indian or Alaska Native',
#'     RACE %in% c(651, 652)         ~ 'Asian or Pacific Islander',
#'     RACE >= 801                   ~ 'Another race or two or more races'
#'   )
#' ")
#' table(cps$RACE, cps$RaceEth, useNA = "ifany")
#' @export
apply_mutate <- function(data, text) {
  if (!is.data.frame(data)) stop("`data` must be a data frame.", call. = FALSE)
  block <- read_block(text, "mutate")
  if (length(block$pieces) == 0) {
    return(data)
  }
  recipe <- attr(data, "stm_recipe")
  env <- statement_env()
  for (piece in block$pieces) {
    quo <- rlang::new_quosure(piece$expr, env)
    data <- tryCatch(
      dplyr::mutate(data, !!piece$name := !!quo),
      error = function(e) {
        stop("Could not create `", piece$name, "`: ", root_message(e), call. = FALSE)
      }
    )
  }
  attr(data, "stm_recipe") <- recipe
  add_step(data, list(kind = "mutate", pieces = block$pieces, after = block$after))
}

#' @rdname apply_mutate
#' @export
parse_mutate <- function(text) {
  pieces <- read_block(text, "mutate")$pieces
  stats::setNames(lapply(pieces, `[[`, "expr"), vapply(pieces, `[[`, "", "name"))
}

#' Keep some records or some variables
#'
#' Makes a smaller data set: the records that meet a condition, and the variables you name. The step is
#' remembered, so the script written by [save_script()] or [write_survey_file()] does it again.
#'
#' @section Keep records here, or in the table?:
#' Records dropped here are gone before the survey design is made. That is right when the records you drop are
#' whole parts of the sample, such as other states in a national file, or when the standard errors come from
#' replicate weights. With strata and clusters (Taylor series), dropping records of a subgroup can change the
#' standard errors. To estimate for a subgroup, such as adults 25 to 64, use the `filter` of [estimate_table()] or
#' [estimate_survey()] instead: it keeps the whole design and estimates for the subgroup ("domain").
#'
#' @param data A data frame.
#' @param filter Condition as text, such as `"STATE == 4"`. Several conditions, on separate lines or
#'   separated by commas, must all be met. Records where the condition is missing are dropped.
#' @param select Names of the variables to keep, or `NULL` for all. Keep the weights, replicate weights, strata
#'   and clusters that the design needs.
#' @return The records and variables kept.
#' @examples
#' # Keep Arizona (state FIPS code 4) and the variables a table needs
#' az <- apply_subset(
#'   acs_example,
#'   filter = "STATE == 4",
#'   select = c("YEAR", "STATE", "AGEP", "SEX", "SCHL", "PWGTP", paste0("PWGTP", 1:80))
#' )
#' dim(az)
#' @export
apply_subset <- function(data, filter = NULL, select = NULL) {
  if (!is.data.frame(data)) stop("`data` must be a data frame.", call. = FALSE)
  recipe <- attr(data, "stm_recipe")
  block <- if (has_code(filter %||% "")) read_block(filter, "filter", named = FALSE) else NULL
  keep <- filter_rows(data, filter %||% "")
  if (!any(keep)) stop("The condition keeps no records.", call. = FALSE)
  select <- select[nzchar(select)]
  if (length(select) == 0) select <- NULL
  unknown <- setdiff(select, names(data))
  if (length(unknown) > 0) stop("Not in the data: ", paste(unknown, collapse = ", "), ".", call. = FALSE)

  n_before <- nrow(data)
  data <- data[keep, if (is.null(select)) names(data) else select, drop = FALSE]
  rownames(data) <- NULL
  attr(data, "stm_recipe") <- recipe
  if (is.null(block) && is.null(select)) {
    return(data)
  }
  add_step(data, list(kind = "subset", pieces = block$pieces, after = block$after, select = select,
                      n_before = n_before, n_after = nrow(data)))
}

#' Check new variables
#'
#' Counts the records in each value of each variable, by year if there is one, so that a recode can be
#' checked against the codes it was made from. Numbers with many values are summarized instead.
#'
#' @param data A data frame.
#' @param variables Names of the variables to check.
#' @param filter Optional condition as text: only these records are counted.
#' @param by Optional name of a variable whose values become columns, such as a survey year.
#' @return A named list with one data frame per variable. The counts are N, the number of records, not
#'   weighted estimates.
#' @examples
#' acs <- apply_mutate(acs_example, "Adult = if_else(AGEP >= 18, 'Adult', 'Child')")
#' check_variables(acs, c("Adult", "SCHL"), by = "YEAR")
#' @export
check_variables <- function(data, variables, filter = NULL, by = NULL) {
  unknown <- setdiff(c(variables, by), names(data))
  if (length(unknown) > 0) stop("Not in the data: ", paste(unknown, collapse = ", "), ".", call. = FALSE)
  keep <- filter_rows(data, filter %||% "")
  group <- if (is.null(by)) rep("N", nrow(data)) else data[[by]]
  out <- lapply(stats::setNames(variables, variables), function(v) variable_counts(data[[v]][keep], group[keep]))
  out
}

# N by value and group for one variable
variable_counts <- function(v, group) {
  if (is.numeric(v) && length(unique(v)) > 15) {
    s <- tapply(v, group, function(x) {
      if (all(is.na(x))) return(c(0, length(x), NA, NA, NA))
      c(sum(!is.na(x)), sum(is.na(x)), range(x, na.rm = TRUE), mean(x, na.rm = TRUE))
    })
    m <- do.call(cbind, s)
    return(data.frame(value = c("records with a value", "missing", "smallest", "largest", "mean (unweighted)"),
                      signif(m, 5), check.names = FALSE))
  }
  m <- table(addNA(factor(v), ifany = TRUE), group)
  rows <- rownames(m)
  rows[is.na(rows)] <- "(missing)"
  data.frame(value = rows, unclass(m), check.names = FALSE, row.names = NULL)
}

#' Save a data set as a CSV file, with the script that made it
#'
#' Writes the data to a CSV file and, next to it, an R script that reads the original file and repeats every step:
#' the variables created with [apply_mutate()] and the records and variables kept with [apply_subset()]. A smaller
#' file is easier to open in other programs, such as JASP.
#'
#' @param data A data frame.
#' @param file Path of the CSV file.
#' @param script `TRUE` to save the script, with the same name ending in `.R`.
#' @param overwrite `TRUE` to replace existing files.
#' @return The paths of the files written, invisibly.
#' @examples
#' small <- apply_subset(acs_example, "STATE == 4",
#'                       c("YEAR", "AGEP", "SCHL", "PWGTP", paste0("PWGTP", 1:80)))
#' files <- write_survey_file(small, tempfile(fileext = ".csv"))
#' files
#' @export
write_survey_file <- function(data, file, script = TRUE, overwrite = FALSE) {
  if (!is.data.frame(data)) stop("`data` must be a data frame.", call. = FALSE)
  if (!grepl("\\.csv$", file, ignore.case = TRUE)) file <- paste0(file, ".csv")
  script_file <- sub("\\.csv$", ".R", file, ignore.case = TRUE)
  planned <- c(file, if (script) script_file)
  if (!overwrite && any(file.exists(planned))) {
    stop(paste(planned[file.exists(planned)], collapse = " and "),
         " already exists. Use overwrite = TRUE to replace it.", call. = FALSE)
  }
  data.table::fwrite(as.data.frame(data), file, na = "")
  if (script) writeLines(data_script(data, basename(file)), script_file, useBytes = TRUE)
  invisible(planned)
}

#' Say how a data set was made
#'
#' Scripts written by [save_script()] start by reading the data. The functions [read_survey_file()],
#' [read_acs_pums()] and [read_cps_ipums()] record that step themselves. For data read or made another way, give
#' the R code that makes it here, so that the script can repeat it.
#'
#' @param data A data frame.
#' @param code R code, as text, that makes the data, such as `"readr::read_csv('my_file.csv')"`.
#' @param note Optional comment for the script.
#' @return `data`, with the code recorded.
#' @examples
#' my_data <- set_data_source(acs_example, "surveytablemaker::acs_example")
#' @export
set_data_source <- function(data, code, note = NULL) {
  recipe <- attr(data, "stm_recipe") %||% list(steps = list())
  recipe$source <- code
  recipe$note <- note
  attr(data, "stm_recipe") <- recipe
  data
}

# ---- Recipes: how the data were made --------------------------------------------------------

add_step <- function(data, step) {
  recipe <- attr(data, "stm_recipe") %||% list(source = NULL, note = NULL, steps = list())
  recipe$steps <- c(recipe$steps, list(step))
  attr(data, "stm_recipe") <- recipe
  data
}

# ---- Reading statements, with their source text and comments ---------------------------------

# A block of statements (mutate) or conditions (filter). Each piece has the expression, its name, the source text of
# the expression, and the comments that belong to it. `after` holds comments at the end of the block.
read_block <- function(text, wrapper, named = TRUE) {
  text <- paste(text %||% "", collapse = "\n")
  text <- gsub("\r\n?", "\n", text)
  text <- gsub("\t", "  ", text, fixed = TRUE)                # parse data counts a tab as up to 8 columns

  lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
  parsed <- tryCatch(parse(text = text, keep.source = TRUE), error = identity)
  if (inherits(parsed, "error")) {
    # Statements separated by commas are not valid on their own, but are inside mutate( ) or filter( )
    lines <- c(paste0(wrapper, "("), lines, ")")
    inside <- tryCatch(parse(text = lines, keep.source = TRUE), error = identity)
    if (inherits(inside, "error")) {
      what <- if (named) "These statements are" else "The condition is"
      stop(what, " not valid R code. Check for a missing comma, quote or parenthesis.\n",
           conditionMessage(parsed), call. = FALSE)
    }
    parsed <- inside
  }
  if (length(parsed) == 0) {
    return(list(pieces = list(), after = character()))
  }

  pieces <- list()
  for (expr in as.list(parsed)) {
    pieces <- c(pieces, if (named) read_statement(expr) else read_condition(expr, wrapper))
  }
  locate_sources(pieces, parsed, lines, wrapper, named)
}

# One top-level expression: an assignment, a mutate() call, or a pipeline that contains mutate()
read_statement <- function(expr) {
  if (is_call_to(expr, "mutate")) {
    return(read_mutate_call(expr))
  }
  if (is.call(expr) && as.character(expr[[1]])[1] %in% c("=", "<-")) {
    if (contains_call(expr[[3]], "mutate")) {                 # acs <- acs |> mutate(...)
      return(read_statement(expr[[3]]))
    }
    if (is.name(expr[[2]]) || is.character(expr[[2]])) {
      return(list(list(name = as.character(expr[[2]]), expr = expr[[3]])))
    }
  }
  if (is.call(expr) && identical(expr[[1]], as.name("%>%"))) {
    left <- if (contains_call(expr[[2]], "mutate")) read_statement(expr[[2]]) else list()
    right <- if (is_call_to(expr[[3]], "mutate")) read_mutate_call(expr[[3]]) else list()
    return(c(left, right))
  }
  stop("Every statement needs a name, such as `Adult = AGEP >= 18`. This one has none: ",
       paste(deparse(expr), collapse = " "), call. = FALSE)
}

read_mutate_call <- function(expr) {
  args <- as.list(expr)[-1]
  arg_names <- names(args) %||% rep("", length(args))
  pieces <- list()
  for (i in seq_along(args)) {
    if (identical(args[[i]], quote(expr = ))) next                  # a trailing comma leaves an empty argument
    if (nzchar(arg_names[i])) {
      pieces <- c(pieces, list(list(name = arg_names[i], expr = args[[i]])))
    } else if (contains_call(args[[i]], "mutate")) {                 # mutate(mutate(acs, a = 1), b = 2)
      pieces <- c(pieces, read_statement(args[[i]]))
    } else if (!(i == 1 && is.name(args[[i]]))) {                    # the first unnamed argument can be the data
      stop("Every statement needs a name, such as `Adult = AGEP >= 18`. This one has none: ",
           paste(deparse(args[[i]]), collapse = " "), call. = FALSE)
    }
  }
  pieces
}

# One top-level expression of a filter: a condition, or a filter( ) call holding conditions
read_condition <- function(expr, wrapper) {
  if (is_call_to(expr, wrapper)) {
    args <- as.list(expr)[-1]
    args <- args[!vapply(args, identical, logical(1), quote(expr = ))]
    return(lapply(args, function(a) list(name = NULL, expr = a)))
  }
  list(list(name = NULL, expr = expr))
}

is_call_to <- function(expr, name) {
  is.call(expr) && utils::tail(as.character(expr[[1]]), 1) == name
}

contains_call <- function(expr, name) {
  name %in% all.names(expr)
}

# Find the source text and comments of each piece. If anything does not line up, the pieces keep
# deparsed code and the comments go first, so the script is still right.
locate_sources <- function(pieces, parsed, lines, wrapper, named) {
  found <- tryCatch(source_spans(parsed, lines, wrapper, named), error = function(e) NULL)
  same <- !is.null(found) && length(found) == length(pieces) &&
    (!named || identical(vapply(found, `[[`, "", "name"), vapply(pieces, `[[`, "", "name")))
  comments <- tryCatch(comment_tokens(parsed), error = function(e) NULL)

  if (!same) {
    for (i in seq_along(pieces)) {
      pieces[[i]]$code <- deparse(pieces[[i]]$expr, width.cutoff = 80L)
      pieces[[i]]$indent <- 0
      pieces[[i]]$before <- if (i == 1 && !is.null(comments)) comments$text else character()
      pieces[[i]]$trailing <- character()
    }
    return(list(pieces = pieces, after = character()))
  }

  # Comments are used up in order: those before a piece, those inside it (already in its text), and one at
  # the end of its last line
  if (is.null(comments)) comments <- data.frame(line1 = integer(), col1 = integer(), line2 = integer(),
                                                col2 = integer(), text = character())
  for (i in seq_along(pieces)) {
    f <- found[[i]]
    pieces[[i]]$code <- span_text(lines, f$value)
    pieces[[i]]$indent <- f$start[2] - 1                 # where the statement started on its line
    is_before <- position_before(comments, f$start)
    is_inside <- !is_before & (comments$line1 < f$value[3] | (comments$line1 == f$value[3] & comments$col1 < f$value[4]))
    is_trailing <- !is_before & !is_inside & comments$line1 == f$value[3]
    pieces[[i]]$before <- comments$text[is_before]
    pieces[[i]]$trailing <- comments$text[is_trailing]
    comments <- comments[!(is_before | is_inside | is_trailing), , drop = FALSE]
  }
  list(pieces = pieces, after = comments$text)
}

position_before <- function(tokens, start) {
  tokens$line2 < start[1] | (tokens$line2 == start[1] & tokens$col2 < start[2])
}

comment_tokens <- function(parsed) {
  pd <- utils::getParseData(parsed, includeText = TRUE)
  pd <- pd[pd$token == "COMMENT", c("line1", "col1", "line2", "col2", "text")]
  pd[order(pd$line1, pd$col1), , drop = FALSE]
}

# Positions of each piece: where it starts (its name, or the condition) and where its value is
source_spans <- function(parsed, lines, wrapper, named) {
  pd <- utils::getParseData(parsed, includeText = TRUE)
  pd <- pd[order(pd$line1, pd$col1, -pd$line2, -pd$col2), ]
  kids <- split(pd, pd$parent)
  children <- function(id) {
    k <- kids[[as.character(id)]]
    if (is.null(k)) pd[0, ] else k[order(k$line1, k$col1), ]
  }
  pos <- function(row) c(row$line1, row$col1, row$line2, row$col2)
  is_call_node <- function(id, fun) {
    k <- children(id)
    if (nrow(k) == 0 || k$token[1] != "expr") return(FALSE)
    inner <- children(k$id[1])
    any(inner$token == "SYMBOL_FUNCTION_CALL" & inner$text == fun)
  }

  out <- list()
  # Arguments of mutate( ) or filter( ) calls, anywhere
  calls <- pd$id[pd$token == "expr"]
  calls <- calls[vapply(calls, is_call_node, logical(1), fun = wrapper)]
  for (id in calls) {
    k <- children(id)
    k <- k[k$token != "COMMENT", ]
    open <- which(k$token == "'('")[1]
    args <- k[seq(open + 1, nrow(k) - 1), ]
    # Split the arguments at the commas
    group <- cumsum(args$token == "','")
    for (g in unique(group)) {
      a <- args[group == g & args$token != "','", ]
      if (nrow(a) == 0) next
      if (named && nrow(a) >= 3 && a$token[2] == "EQ_SUB") {
        value <- a[3, ]
        out[[length(out) + 1]] <- list(name = unquote(a$text[1]), start = pos(a[1, ])[1:2], value = pos(value))
      } else if (!named) {
        out[[length(out) + 1]] <- list(name = NULL, start = pos(a[1, ])[1:2], value = pos(a[1, ]))
      }
    }
  }
  # Top-level assignments and conditions
  tops <- pd[pd$parent == 0 & pd$token != "COMMENT", ]
  for (i in seq_len(nrow(tops))) {
    k <- children(tops$id[i])
    if (named) {
      if (nrow(k) == 3 && k$token[2] %in% c("EQ_ASSIGN", "LEFT_ASSIGN") && !contains_call(parsed[[i]][[3]], "mutate")) {
        lhs <- children(k$id[1])
        out[[length(out) + 1]] <- list(name = unquote(lhs$text[1]), start = pos(k[1, ])[1:2], value = pos(k[3, ]))
      }
    } else if (!is_call_node(tops$id[i], wrapper)) {
      out[[length(out) + 1]] <- list(name = NULL, start = pos(tops[i, ])[1:2], value = pos(tops[i, ]))
    }
  }
  starts <- vapply(out, function(o) o$start[1] * 1e6 + o$start[2], numeric(1))
  out[order(starts)]
}

unquote <- function(x) {
  gsub("^[`'\"]|[`'\"]$", "", x)
}

# The text from (line1, col1) to (line2, col2)
span_text <- function(lines, p) {
  if (p[1] == p[3]) {
    return(substr(lines[p[1]], p[2], p[4]))
  }
  c(substring(lines[p[1]], p[2]), if (p[3] > p[1] + 1) lines[(p[1] + 1):(p[3] - 1)], substr(lines[p[3]], 1, p[4]))
}

# ---- Conditions ------------------------------------------------------------------------------

# The rows that meet a condition typed as text. Missing counts as not met.
filter_rows <- function(data, text) {
  text <- paste(text, collapse = "\n")
  if (!has_code(text)) {
    return(rep(TRUE, nrow(data)))
  }
  conditions <- read_block(text, "filter", named = FALSE)$pieces
  keep <- rep(TRUE, nrow(data))
  env <- statement_env()
  for (piece in conditions) {
    expr <- piece$expr
    if (is.call(expr) && identical(expr[[1]], as.name("="))) {
      stop("Use == in a condition to test whether two values are equal.", call. = FALSE)
    }
    value <- tryCatch(
      rlang::eval_tidy(rlang::new_quosure(expr, env), data),
      error = function(e) stop("The condition failed: ", root_message(e), call. = FALSE)
    )
    if (!is.logical(value) || !(length(value) %in% c(1, nrow(data)))) {
      stop("A condition must be TRUE or FALSE for each record, such as `AGEP >= 25 & AGEP <= 64`.", call. = FALSE)
    }
    keep <- keep & value
  }
  keep & !is.na(keep)
}

# TRUE when text holds something other than spaces and comments
has_code <- function(text) {
  text <- paste(text, collapse = "\n")
  parsed <- tryCatch(parse(text = text, keep.source = FALSE), error = function(e) text)
  length(parsed) != 0
}

# Statements are evaluated where every dplyr function can be found, then the user's own session
statement_env <- function() {
  env <- new.env(parent = globalenv())
  for (name in getNamespaceExports("dplyr")) {
    assign(name, getExportedValue("dplyr", name), envir = env)
  }
  env
}

# Extra arguments typed as text, such as "method = 'beta', level = 0.9"
parse_args <- function(text) {
  text <- paste(text %||% "", collapse = "\n")
  if (!has_code(text)) {
    return(list())
  }
  call <- tryCatch(parse(text = paste0("f(", text, "\n)"), keep.source = FALSE)[[1]], error = function(e) {
    stop("The other arguments are not valid R code, such as `method = \"beta\"`: ", conditionMessage(e), call. = FALSE)
  })
  args <- as.list(call)[-1]
  args[!vapply(args, identical, logical(1), quote(expr = ))]
}

# Where typed arguments and function names are found: survey, stats, dplyr, then the user's session
survey_env <- function() {
  env <- statement_env()
  for (name in getNamespaceExports("survey")) {
    assign(name, getExportedValue("survey", name), envir = env)
  }
  env
}

# Conditions without their comments, on one line, for headings and notes
filter_label <- function(text) {
  if (is.null(text) || !has_code(text)) return(NULL)
  pieces <- tryCatch(read_block(text, "filter", named = FALSE)$pieces, error = function(e) NULL)
  if (is.null(pieces)) return(gsub("\\s+", " ", trimws(paste(text, collapse = " "))))
  paste(vapply(pieces, function(p) deparse_code(p$expr), ""), collapse = " & ")
}

root_message <- function(e) {
  while (!is.null(e$parent)) e <- e$parent
  conditionMessage(e)
}

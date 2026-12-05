#' Create variables from mutate statements written as text
#'
#' Reads statements typed by a user and adds the variables to a data frame. Three styles are
#' accepted:
#'
#' * one statement per line: `Adult = AGEP >= 18`
#' * statements separated by commas, as they appear inside `mutate()`
#' * a complete `mutate()` call or pipeline, such as `acs |> mutate(Adult = AGEP >= 18)`
#'
#' Every 'dplyr' function can be used in a statement, as can [az_puma_group()] and anything
#' loaded in the R session. Later statements can use variables created by earlier ones.
#'
#' @param data A data frame.
#' @param text Character vector with the statements, or a list made by `parse_mutate()`.
#' @return `apply_mutate()` returns `data` with the new variables. `parse_mutate()` returns a
#'   named list of expressions.
#' @examples
#' acs <- acs_example
#' acs <- apply_mutate(acs, "
#'   Adult = AGEP >= 18,
#'   AgeGroup = case_when(AGEP < 25 ~ 'Under 25', AGEP < 65 ~ '25 to 64', TRUE ~ '65 and over')
#' ")
#' table(acs$AgeGroup)
#' @export
apply_mutate <- function(data, text) {
  statements <- if (is.list(text)) text else parse_mutate(text)
  recipe <- attr(data, "stm_recipe")
  env <- statement_env()
  for (name in names(statements)) {
    quo <- rlang::new_quosure(statements[[name]], env)
    data <- tryCatch(
      dplyr::mutate(data, !!name := !!quo),
      error = function(e) {
        stop("Could not create `", name, "`: ", root_message(e), call. = FALSE)
      }
    )
  }
  # Remember the statements for save_script()
  if (is.null(recipe)) recipe <- list(source = NULL, mutate = list())
  recipe$mutate <- c(recipe$mutate, statements)
  attr(data, "stm_recipe") <- recipe
  data
}

#' @rdname apply_mutate
#' @export
parse_mutate <- function(text) {
  text <- paste(text, collapse = "\n")
  parsed <- tryCatch(parse(text = text, keep.source = FALSE), error = identity)

  if (inherits(parsed, "error")) {
    # Statements separated by commas are not valid on their own, but are inside mutate( )
    inside <- tryCatch(
      parse(text = paste0("mutate(\n", text, "\n)"), keep.source = FALSE),
      error = identity
    )
    if (inherits(inside, "error")) {
      stop("These statements are not valid R code. Check for a missing comma, quote or parenthesis.\n",
           conditionMessage(parsed), call. = FALSE)
    }
    parsed <- inside
  }

  statements <- list()
  for (expr in as.list(parsed)) {
    statements <- c(statements, read_statement(expr))
  }
  statements
}

# One top-level expression: an assignment, a mutate() call, or a pipeline that contains mutate()
read_statement <- function(expr) {
  if (is_mutate(expr)) {
    return(read_mutate_call(expr))
  }
  if (is.call(expr) && as.character(expr[[1]])[1] %in% c("=", "<-")) {
    if (contains_mutate(expr[[3]])) {               # acs <- acs |> mutate(...)
      return(read_statement(expr[[3]]))
    }
    if (is.name(expr[[2]]) || is.character(expr[[2]])) {
      return(stats::setNames(list(expr[[3]]), as.character(expr[[2]])))
    }
  }
  if (is.call(expr) && identical(expr[[1]], as.name("%>%"))) {
    left <- if (contains_mutate(expr[[2]])) read_statement(expr[[2]]) else list()
    right <- if (is_mutate(expr[[3]])) read_mutate_call(expr[[3]]) else list()
    return(c(left, right))
  }
  stop("Every statement needs a name, such as `Adult = AGEP >= 18`. This one has none: ",
       paste(deparse(expr), collapse = " "), call. = FALSE)
}

is_mutate <- function(expr) {
  is.call(expr) && utils::tail(as.character(expr[[1]]), 1) == "mutate"
}

contains_mutate <- function(expr) {
  "mutate" %in% all.names(expr)
}

read_mutate_call <- function(expr) {
  args <- as.list(expr)[-1]
  arg_names <- names(args)
  if (is.null(arg_names)) arg_names <- rep("", length(args))

  statements <- list()
  for (i in seq_along(args)) {
    if (identical(args[[i]], quote(expr = ))) next        # a trailing comma leaves an empty argument
    if (nzchar(arg_names[i])) {
      statements <- c(statements, stats::setNames(list(args[[i]]), arg_names[i]))
    } else if (contains_mutate(args[[i]])) {              # mutate(mutate(acs, a = 1), b = 2)
      statements <- c(statements, read_statement(args[[i]]))
    } else if (!(i == 1 && is.name(args[[i]]))) {         # the first unnamed argument can be the data
      stop("Every statement needs a name, such as `Adult = AGEP >= 18`. This one has none: ",
           paste(deparse(args[[i]]), collapse = " "), call. = FALSE)
    }
  }
  statements
}

# The rows that meet a condition typed as text. Missing counts as not met.
filter_rows <- function(data, text) {
  text <- paste(text, collapse = "\n")
  if (!has_code(text)) {
    return(rep(TRUE, nrow(data)))
  }
  parsed <- tryCatch(parse(text = text, keep.source = FALSE), error = identity)
  if (inherits(parsed, "error")) {
    parsed <- tryCatch(parse(text = paste0("filter(\n", text, "\n)"), keep.source = FALSE),
                       error = function(e) stop("The filter is not valid R code: ", conditionMessage(e), call. = FALSE))
  }
  conditions <- list()
  for (expr in as.list(parsed)) {
    if (is.call(expr) && utils::tail(as.character(expr[[1]]), 1) == "filter") {
      conditions <- c(conditions, as.list(expr)[-1])
    } else {
      conditions <- c(conditions, list(expr))
    }
  }

  keep <- rep(TRUE, nrow(data))
  env <- statement_env()
  for (expr in conditions) {
    if (identical(expr, quote(expr = ))) next
    if (is.call(expr) && identical(expr[[1]], as.name("="))) {
      stop("Use == in the filter to test whether two values are equal.", call. = FALSE)
    }
    value <- tryCatch(
      rlang::eval_tidy(rlang::new_quosure(expr, env), data),
      error = function(e) stop("The filter failed: ", root_message(e), call. = FALSE)
    )
    if (!is.logical(value) || !(length(value) %in% c(1, nrow(data)))) {
      stop("The filter must be TRUE or FALSE for each record, such as `AGEP >= 25 & AGEP <= 64`.", call. = FALSE)
    }
    keep <- keep & value
  }
  keep & !is.na(keep)
}

# TRUE when text holds something other than spaces and comments
has_code <- function(text) {
  length(parse_or_null(text)) != 0
}

parse_or_null <- function(text) {
  text <- paste(text, collapse = "\n")
  tryCatch(parse(text = text, keep.source = FALSE), error = function(e) text)
}

# Statements are evaluated where every dplyr function can be found, then the user's own session
statement_env <- function() {
  env <- new.env(parent = globalenv())
  for (name in getNamespaceExports("dplyr")) {
    assign(name, getExportedValue("dplyr", name), envir = env)
  }
  env$az_puma_group <- az_puma_group
  env
}

root_message <- function(e) {
  while (!is.null(e$parent)) e <- e$parent
  conditionMessage(e)
}

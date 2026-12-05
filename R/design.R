#' Describe a survey's weights and standard errors
#'
#' These functions describe a design without touching the data, so that one description can be
#' used with several years of a survey. `as_survey_design()` turns a description and a data frame into a design object from
#' the 'survey' package. [estimate_table()] does this for you. You can also make a design with
#' [survey::svydesign()] or [survey::svrepdesign()] and give it to [estimate_table()] directly.
#'
#' * `design_acs()`: American Community Survey PUMS person files. Weight `PWGTP`, replicate
#'   weights `PWGTP1` to `PWGTP80`, `type = "successive-difference"` (scale 4/80) and `mse = TRUE`
#'   (ACS PUMS User Guide, "PUMS Weights and Notes on Calculating Variances"; Accuracy of the
#'   PUMS, "Calculating Standard Errors with Replicate Weights").
#' * `design_asec()`: Current Population Survey March supplement from IPUMS. Weight `ASECWT`,
#'   replicate weights `REPWTP1` to `REPWTP160`, scale 4/160.
#' * `design_cps_gvf()`: Current Population Survey basic monthly files, which have no replicate
#'   weights. The 'survey' package computes the estimates. The standard errors come from the Bureau of Labor Statistics
#'   generalized variance function described below.
#' * `design_replicate()`: any other file with replicate weights.
#' * `design_taylor()`: files with strata and primary sampling units, or with a weight only.
#'
#' @section Generalized variance function:
#' For a proportion \eqn{p} with base \eqn{y} (a monthly average weighted count), the standard error is
#' \deqn{f \sqrt{(\alpha + \beta N) / y \times p (1 - p)}}
#' and for an estimated level \eqn{x} it is
#' \deqn{f \sqrt{(\alpha + \beta N)(x - x^2 / N)}}
#' where \eqn{N} is the civilian noninstitutional population 16 and over. The parameters in
#' [cps_gvf] come from the "Employed" rows of the BLS tables. A cell uses the parameters of its
#' column group. A cell in the total column uses those of its row group if there are any, and
#' those of the national total otherwise. A group without parameters borrows the row that gives the highest standard
#' error, as BLS advises. The method covers means of 0/1 variables, percent distributions,
#' totals of 0/1 variables, and counts. It does not cover medians or means of other variables.
#'
#' The factor \eqn{f} depends on the months in the data: 1 for one or two months, the quarterly
#' factor for 3 to 10, and the yearly factor for 11 or 12. BLS uses the yearly factor for 2025,
#' which has 11 months. Using the quarterly factor for 4 to 10 months overstates the standard error.
#'
#' The parameters are national. Standard errors for one state are approximate and can be too small.
#'
#' @param weight Name of the weight variable.
#' @param repweights Names of the replicate weights, or one pattern such as `"REPWT[0-9]+"`.
#' @param type,scale,rscales,rho,mse Passed to [survey::svrepdesign()], which sets `scale` and `rscales` from
#'   `type` when they are `NULL`.
#' @param strata,psu Names of the stratum and primary sampling unit variables, or `NULL`.
#' @param month Name of the month variable.
#' @param npop Population totals by year: a data frame like [cps_npop].
#' @param params Parameters by group: a data frame like [cps_gvf].
#' @param label Short description shown with the results.
#' @param data A data frame of survey records.
#' @param design A description made by one of these functions.
#' @return The `design_` functions return a `survey_spec`. `as_survey_design()` returns a design
#'   object from the 'survey' package.
#' @examples
#' design_acs()
#' design_replicate("FINALWT", "REPWT[0-9]+", type = "JK1")
#'
#' # Use the design object with any function in the survey package
#' des <- as_survey_design(acs_example, design_acs())
#' survey::svymean(~AGEP, des)
#' @export
design_acs <- function() {
  x <- design_replicate("PWGTP", paste0("PWGTP", 1:80), "successive-difference",
                        label = "ACS PUMS: 80 successive difference replicate weights")
  x$code <- "design_acs()"
  x
}

#' @rdname design_acs
#' @export
design_asec <- function() {
  x <- design_replicate("ASECWT", paste0("REPWTP", 1:160), "successive-difference",
                        label = "CPS March supplement (ASEC): 160 successive difference replicate weights")
  x$code <- "design_asec()"
  x
}

#' @rdname design_acs
#' @export
design_cps_gvf <- function(weight = "WTFINL", month = "MONTH", npop = NULL, params = NULL) {
  code <- code_call("design_cps_gvf", list(
    weight = if (weight != "WTFINL") weight, month = if (month != "MONTH") month, npop = npop, params = params
  ))
  if (is.null(npop)) npop <- surveytablemaker::cps_npop
  if (is.null(params)) params <- surveytablemaker::cps_gvf
  new_design(method = "gvf", label = "CPS basic monthly: BLS generalized variance function",
             weight = weight, month = month, npop = npop, params = params, code = code)
}

#' @rdname design_acs
#' @export
design_replicate <- function(weight, repweights,
                             type = c("successive-difference", "JK1", "BRR", "Fay", "bootstrap", "other"),
                             scale = NULL, rscales = NULL, rho = NULL, mse = TRUE, label = NULL) {
  type <- match.arg(type)
  if (type == "other" && is.null(scale)) {
    stop("Give `scale` when type = \"other\".", call. = FALSE)
  }
  if (type == "Fay" && is.null(rho)) {
    stop("Give `rho`, the Fay coefficient, when type = \"Fay\".", call. = FALSE)
  }
  code <- code_call("design_replicate", list(
    weight, repweights, type = type, scale = scale, rscales = rscales, rho = rho,
    mse = if (!mse) FALSE, label = label
  ))
  if (is.null(label)) label <- paste0("Replicate weights (", type, ")")
  new_design(method = "replicate", label = label, weight = weight, repweights = repweights,
             type = type, scale = scale, rscales = rscales, rho = rho, mse = mse, code = code)
}

#' @rdname design_acs
#' @export
design_taylor <- function(weight, strata = NULL, psu = NULL) {
  label <- if (is.null(strata) && is.null(psu)) {
    "Weight only: standard errors ignore the sample design"
  } else {
    "Strata and clusters: Taylor linearization"
  }
  new_design(method = "taylor", label = label, weight = weight, strata = strata, psu = psu,
             code = code_call("design_taylor", list(weight, strata = strata, psu = psu)))
}

#' @rdname design_acs
#' @export
as_survey_design <- function(data, design = design_acs()) {
  if (!inherits(design, "survey_spec")) {
    stop("`design` must come from one of the design_ functions, such as design_acs().", call. = FALSE)
  }
  data <- as.data.frame(data)
  check_design(design, data)

  if (design$method == "replicate") {
    args <- list(data = data, weights = stats::reformulate(design$weight),
                 repweights = data[, find_repweights(design, data)],
                 type = design$type, mse = design$mse, combined.weights = TRUE)
    # survey sets these from `type` when they are not given
    for (name in c("scale", "rscales", "rho")) {
      if (!is.null(design[[name]])) args[[name]] <- design[[name]]
    }
    if (design$type == "JK1" && is.null(design$scale)) {
      args$scale <- (ncol(args$repweights) - 1) / ncol(args$repweights)
    }
    if (design$type == "other" && is.null(design$rscales)) args$rscales <- 1
    return(do.call(survey::svrepdesign, args))
  }

  survey::svydesign(
    ids     = if (is.null(design$psu)) ~1 else stats::reformulate(design$psu),
    strata  = if (is.null(design$strata)) NULL else stats::reformulate(design$strata),
    weights = stats::reformulate(design$weight),
    data    = data,
    nest    = TRUE
  )
}

new_design <- function(...) structure(list(...), class = "survey_spec")

#' @export
print.survey_spec <- function(x, ...) {
  cat("<survey_spec> ", x$label, "\n", sep = "")
  cat("  weight: ", x$weight, "\n", sep = "")
  if (x$method == "replicate") {
    shown <- if (length(x$repweights) > 1) {
      paste(x$repweights[1], "to", utils::tail(x$repweights, 1))
    } else {
      paste("pattern", x$repweights)
    }
    cat("  replicate weights: ", shown, "\n", sep = "")
    cat("  type: ", x$type, "; mse = ", x$mse, "\n", sep = "")
  }
  if (x$method == "taylor") {
    cat("  strata: ", x$strata %||% "none", "; PSU: ", x$psu %||% "none", "\n", sep = "")
  }
  invisible(x)
}

`%||%` <- function(a, b) if (is.null(a)) b else a

# Names of the replicate weight columns, in the order the design gives them
find_repweights <- function(design, data) {
  if (length(design$repweights) > 1) {
    return(design$repweights)
  }
  found <- grep(paste0("^(", design$repweights, ")$"), names(data), value = TRUE)
  if (length(found) < 2) {
    stop("Fewer than two columns match the replicate weight pattern `", design$repweights, "`.", call. = FALSE)
  }
  found
}

# Stop early, with a plain message, if a description does not fit the data
check_design <- function(design, data) {
  needed <- c(design$weight, design$strata, design$psu)
  if (design$method == "replicate") needed <- c(needed, find_repweights(design, data))
  if (design$method == "gvf") needed <- c(needed, design$month)
  missing_vars <- setdiff(needed, names(data))
  if (length(missing_vars) > 0) {
    shown <- paste(utils::head(missing_vars, 5), collapse = ", ")
    if (length(missing_vars) > 5) shown <- paste0(shown, " and ", length(missing_vars) - 5, " more")
    stop("The design needs variables that are not in the data: ", shown, ".", call. = FALSE)
  }
  w <- data[[design$weight]]
  if (!is.numeric(w)) stop("The weight `", design$weight, "` is not numeric.", call. = FALSE)
  if (anyNA(w)) {
    stop("The weight `", design$weight, "` is missing for ", sum(is.na(w)), " records. Remove them first ",
         "(in CPS data, records with no WTFINL are March supplement records).", call. = FALSE)
  }
  invisible(TRUE)
}

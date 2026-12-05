#' Describe a survey's weights and standard errors
#'
#' These functions describe a sample design without touching the data, so that one description can be used with
#' several files or years. `as_survey_design()` turns a description and a data frame into a design object of the
#' 'survey' package. [estimate_table()] and [estimate_survey()] do this for you. You can also make a design with
#' [survey::svydesign()] or [survey::svrepdesign()] yourself and give it to them directly.
#'
#' * `design_taylor()`: strata, clusters (primary sampling units, and later stages if any), finite population
#'   corrections and weights, for [survey::svydesign()]. Standard errors use Taylor series linearization. With a
#'   weight only, each record is treated as its own cluster.
#' * `design_replicate()`: replicate weights of any kind, for [survey::svrepdesign()].
#' * `design_acs()`: American Community Survey PUMS person files. Weight `PWGTP`, replicate
#'   weights `PWGTP1` to `PWGTP80`, `type = "successive-difference"` (scale 4/80) and `mse = TRUE`
#'   (ACS PUMS User Guide, "PUMS Weights and Notes on Calculating Variances").
#' * `design_asec()`: Current Population Survey March supplement (ASEC) from IPUMS. Weight `ASECWT`,
#'   replicate weights `REPWTP1` to `REPWTP160`, successive difference, scale 4/160.
#'
#' Check the documentation of your survey, for each year you use, for the right settings.
#'
#' @section Strata with one cluster:
#' When a stratum has a single cluster, alone or after a filter, the 'survey' package stops by default.
#' `lonely_psu` chooses what to do instead: `"adjust"` centers the stratum at the grand mean, `"average"` uses the
#' average variance of the other strata, `"remove"` ignores the stratum and `"certainty"` treats it as sampled with
#' certainty. See [survey::surveyoptions]. The setting applies while the package estimates.
#'
#' @param weight Name of the weight variable. In `design_taylor()` it can be `NULL` when `probs` is given, or for an
#'   unweighted sample.
#' @param strata Names of the stratum variables, one per stage, or `NULL`.
#' @param psu Names of the cluster variables, one per stage (primary sampling units first), or `NULL`.
#' @param fpc Names of the finite population correction variables, one per stage: the population size, or the
#'   sampling fraction, of each stratum. `NULL` for sampling with replacement.
#' @param probs Names of variables with the probabilities of selection, instead of `weight`.
#' @param nest `TRUE` when the same cluster codes are used again in different strata.
#' @param lonely_psu What to do with strata that have one cluster: `NULL` (stop), `"adjust"`, `"average"`,
#'   `"remove"` or `"certainty"`.
#' @param repweights Names of the replicate weights, or one pattern such as `"REPWT[0-9]+"`.
#' @param type,scale,rscales,rho,mse Passed to [survey::svrepdesign()], which sets `scale` and `rscales` from
#'   `type` when they are `NULL`.
#' @param combined_weights `TRUE` when the replicate weights already include the sampling weight, as in most public
#'   files.
#' @param label Short description shown with the results.
#' @param data A data frame of survey records.
#' @param design A description made by one of these functions.
#' @return The `design_` functions return a `survey_spec`. `as_survey_design()` returns a design
#'   object of the 'survey' package.
#' @examples
#' design_acs()
#' design_replicate("FINALWT", "REPWT[0-9]+", type = "JK1")
#'
#' # Stratified sample of schools with finite population corrections (data from the survey package)
#' data(api, package = "survey")
#' design_taylor("pw", strata = "stype", fpc = "fpc")
#'
#' # Two-stage cluster sample: school districts, then schools
#' design_taylor(psu = c("dnum", "snum"), fpc = c("fpc1", "fpc2"))
#'
#' # Use the design object with any function of the survey package
#' des <- as_survey_design(apistrat, design_taylor("pw", strata = "stype", fpc = "fpc"))
#' survey::svymean(~api00, des)
#' @export
design_taylor <- function(weight = NULL, strata = NULL, psu = NULL, fpc = NULL, probs = NULL, nest = TRUE,
                          lonely_psu = NULL, label = NULL) {
  blank <- function(x) {
    x <- x[!is.na(x) & nzchar(x)]
    if (length(x) == 0) NULL else as.character(x)
  }
  weight <- blank(weight)
  strata <- blank(strata)
  psu <- blank(psu)
  fpc <- blank(fpc)
  probs <- blank(probs)
  if (length(weight) > 1) stop("Give one weight variable.", call. = FALSE)
  if (!is.null(weight) && !is.null(probs)) stop("Give a weight or probabilities, not both.", call. = FALSE)
  if (!is.null(lonely_psu)) {
    lonely_psu <- match.arg(lonely_psu, c("fail", "adjust", "average", "remove", "certainty"))
  }
  if (is.null(label)) {
    parts <- c(if (!is.null(strata)) "strata", if (!is.null(psu)) "clusters", if (!is.null(fpc)) "finite population correction")
    label <- if (length(parts) == 0) {
      "Taylor series linearization, each record its own cluster (no strata or clusters given)"
    } else {
      paste0("Taylor series linearization with ", paste(parts, collapse = ", "))
    }
  }
  code <- code_call("design_taylor", list(
    weight, strata = strata, psu = psu, fpc = fpc, probs = probs, nest = if (!nest) FALSE,
    lonely_psu = lonely_psu
  ))
  new_design(method = "taylor", label = label, weight = weight, strata = strata, psu = psu, fpc = fpc,
             probs = probs, nest = nest, lonely_psu = lonely_psu, code = code)
}

#' @rdname design_taylor
#' @export
design_replicate <- function(weight, repweights,
                             type = c("successive-difference", "JK1", "JKn", "JK2", "BRR", "Fay", "bootstrap", "ACS",
                                      "other"),
                             scale = NULL, rscales = NULL, rho = NULL, mse = TRUE, combined_weights = TRUE,
                             label = NULL) {
  type <- match.arg(type)
  if (type %in% c("other", "JKn") && is.null(scale)) {
    stop("Give `scale` when type = \"", type, "\".", call. = FALSE)
  }
  if (type == "Fay" && is.null(rho)) {
    stop("Give `rho`, the Fay coefficient, when type = \"Fay\".", call. = FALSE)
  }
  code <- code_call("design_replicate", list(
    weight, repweights, type = type, scale = scale, rscales = rscales, rho = rho,
    mse = if (!mse) FALSE, combined_weights = if (!combined_weights) FALSE, label = label
  ))
  if (is.null(label)) label <- paste0("Replicate weights (", type, ")")
  new_design(method = "replicate", label = label, weight = weight, repweights = repweights,
             type = type, scale = scale, rscales = rscales, rho = rho, mse = mse,
             combined_weights = combined_weights, code = code)
}

#' @rdname design_taylor
#' @export
design_acs <- function() {
  x <- design_replicate("PWGTP", paste0("PWGTP", 1:80), "successive-difference",
                        label = "ACS PUMS: 80 successive difference replicate weights")
  x$code <- "design_acs()"
  x
}

#' @rdname design_taylor
#' @export
design_asec <- function() {
  x <- design_replicate("ASECWT", paste0("REPWTP", 1:160), "successive-difference",
                        label = "CPS March supplement (ASEC): 160 successive difference replicate weights")
  x$code <- "design_asec()"
  x
}

#' @rdname design_taylor
#' @export
as_survey_design <- function(data, design) {
  if (!inherits(design, "survey_spec")) {
    stop("`design` must come from one of the design_ functions, such as design_taylor().", call. = FALSE)
  }
  data <- as.data.frame(data)
  check_design(design, data)
  formula <- function(vars) if (is.null(vars)) NULL else stats::reformulate(vars)

  if (design$method == "replicate") {
    args <- list(data = data, weights = formula(design$weight),
                 repweights = data[, find_repweights(design, data)],
                 type = design$type, mse = design$mse, combined.weights = design$combined_weights)
    # survey sets these from `type` when they are not given
    for (name in c("scale", "rscales", "rho")) {
      if (!is.null(design[[name]])) args[[name]] <- design[[name]]
    }
    if (design$type == "JK1" && is.null(design$scale)) {
      args$scale <- (ncol(args$repweights) - 1) / ncol(args$repweights)
    }
    if (design$type %in% c("other", "JKn") && is.null(design$rscales)) args$rscales <- 1
    des <- do.call(survey::svrepdesign, args)
  } else {
    # svydesign() warns when there are no weights or probabilities; that is what the user asked for
    maybe_quiet <- if (is.null(design$weight) && is.null(design$probs)) suppressWarnings else identity
    des <- maybe_quiet(survey::svydesign(
      ids     = if (is.null(design$psu)) ~1 else formula(design$psu),
      strata  = formula(design$strata),
      weights = formula(design$weight),
      probs   = formula(design$probs),
      fpc     = formula(design$fpc),
      data    = data,
      nest    = design$nest
    ))
  }
  # The 'survey' package prints the call that made a design. Without this it would print all the data.
  des$call <- str2lang(paste0("as_survey_design(data, ", design$code, ")"))
  des
}

new_design <- function(...) structure(list(...), class = "survey_spec")

#' @export
print.survey_spec <- function(x, ...) {
  cat("<survey_spec> ", x$label, "\n", sep = "")
  for (line in design_details(x)) cat("  ", line, "\n", sep = "")
  invisible(x)
}

# The settings of a design, one line each, for printing and for comments in scripts
design_details <- function(x) {
  if (x$method == "ready") {
    return(character())
  }
  if (x$method == "replicate") {
    shown <- if (length(x$repweights) > 1) {
      paste0(x$repweights[1], " to ", utils::tail(x$repweights, 1), " (", length(x$repweights), ")")
    } else {
      paste("names that match", x$repweights)
    }
    return(c(
      paste0("weight: ", x$weight),
      paste0("replicate weights: ", shown),
      paste0("type: ", x$type, if (!is.null(x$scale)) paste0("; scale: ", signif(x$scale, 4)),
             if (!is.null(x$rho)) paste0("; rho: ", x$rho), "; mse: ", x$mse)
    ))
  }
  show <- function(v) if (is.null(v)) "none" else paste(v, collapse = ", ")
  c(
    if (!is.null(x$probs)) paste0("probabilities: ", show(x$probs)) else paste0("weight: ", show(x$weight)),
    paste0("strata: ", show(x$strata), "; clusters: ", show(x$psu), "; finite population correction: ", show(x$fpc)),
    if (!is.null(x$lonely_psu)) paste0("strata with one cluster: ", x$lonely_psu)
  )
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
  if (design$method == "ready") {
    return(invisible(TRUE))
  }
  needed <- c(design$weight, design$strata, design$psu, design$fpc, design$probs)
  if (design$method == "replicate") needed <- c(needed, find_repweights(design, data))
  missing_vars <- setdiff(needed, names(data))
  if (length(missing_vars) > 0) {
    shown <- paste(utils::head(missing_vars, 5), collapse = ", ")
    if (length(missing_vars) > 5) shown <- paste0(shown, " and ", length(missing_vars) - 5, " more")
    stop("The design needs variables that are not in the data: ", shown, ".", call. = FALSE)
  }
  for (v in c(design$weight, design$probs, design$fpc)) {
    if (!is.numeric(data[[v]])) stop("`", v, "` is not numeric.", call. = FALSE)
    if (anyNA(data[[v]])) {
      stop("`", v, "` is missing for ", sum(is.na(data[[v]])), " records. Remove them first, ",
           "for example with apply_subset(data, \"!is.na(", v, ")\").", call. = FALSE)
    }
  }
  for (v in c(design$strata, design$psu)) {
    if (anyNA(data[[v]])) stop("`", v, "` is missing for ", sum(is.na(data[[v]])), " records.", call. = FALSE)
  }
  invisible(TRUE)
}

# Run `code` with the survey package's options set: its defaults where they are missing (a program that resets R's
# options after loading the package removes them, and the package then fails), and the design's choice for strata
# with one cluster
with_lonely_psu <- function(design, code) {
  # Load survey first, so that its own defaults are set for good and not undone below
  loadNamespace("survey")
  defaults <- list(survey.lonely.psu = "fail", survey.ultimate.cluster = FALSE, survey.want.obsolete = FALSE,
                   survey.adjust.domain.lonely = FALSE, survey.drop.replicates = TRUE, survey.multicore = FALSE,
                   survey.replicates.mse = FALSE, survey.use_rcpp = TRUE)
  set <- defaults[vapply(names(defaults), function(n) is.null(getOption(n)), logical(1))]
  if (!is.null(design$lonely_psu)) set$survey.lonely.psu <- design$lonely_psu
  if (length(set) > 0) {
    old <- options(set)
    on.exit(options(old), add = TRUE)
  }
  code
}

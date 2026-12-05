#' surveytablemaker: survey estimates, tables and scripts with the survey package
#'
#' A wrapper for the 'survey' package. Read a file, create variables with 'dplyr' mutate statements, keep some
#' records, describe the sample design, and make tables of estimates with standard errors, or run any other function
#' of the 'survey' package. Every result comes with an R script, with comments, that makes it again. All of this can
#' be done in code or in an app.
#'
#' @section Start here:
#' * [report_survey_estimation()] opens the app.
#' * `vignette("surveytablemaker")` is the user guide. It is there if the package was installed with
#'   `build_vignettes = TRUE`.
#'
#' @section The steps in code:
#' \tabular{ll}{
#'   Read the data \tab [read_survey_file()], [read_acs_pums()], [read_cps_ipums()], [set_data_source()] \cr
#'   Create variables \tab [apply_mutate()], [check_variables()] \cr
#'   Keep some records or variables \tab [apply_subset()], [write_survey_file()] \cr
#'   Describe the weights and standard errors \tab [design_taylor()], [design_replicate()], [design_acs()],
#'     [design_asec()], [as_survey_design()] \cr
#'   Make a table \tab [estimate_table()], [as_grid()], [add_estimates()] \cr
#'   Run any function of the survey package \tab [estimate_survey()] \cr
#'   Save the results and the script \tab [write_estimates()], [save_script()] \cr
#' }
#'
#' @section Data in the package:
#' [acs_example] and [cps_example] are made-up survey records for the examples. The package has no real survey
#' records.
#'
#' @examples
#' # acs_example has the raw codes of an ACS PUMS person file; the mutate
#' # statements make the groups of the table from them
#' x <- estimate_table(
#'   acs_example,
#'   rows      = "AgeGroup",
#'   cols      = "RaceEth",
#'   statistic = "mean",
#'   variable  = "Degree",
#'   design    = design_acs(),
#'   year      = "YEAR",
#'   filter    = "AGEP >= 25 & AGEP <= 64",
#'   mutate    = "
#'     AgeGroup = if_else(AGEP < 45, '25 to 44', '45 to 64'),
#'     # HISP 2 to 24 is a Hispanic origin; RAC1P is race
#'     RaceEth = case_when(
#'       HISP > 1   ~ 'Hispanic',
#'       RAC1P == 1 ~ 'White',
#'       TRUE       ~ 'Another group'
#'     ),
#'     # SCHL 20 and up: associate degree or higher
#'     Degree = as.numeric(SCHL >= 20)
#'   "
#' )
#' as_grid(x)
#' as_grid(x, "se")
#' cat(table_script(x), sep = "\n")
#' @keywords internal
"_PACKAGE"

#' @importFrom rlang :=
NULL

#' surveytablemaker: tables of survey estimates and standard errors
#'
#' Makes tables from survey microdata by wrapping the 'survey' package. Row, column and analysis variables are
#' defined with 'dplyr' mutate statements, in an app or in code.
#'
#' @section Start here:
#' * [report_survey_estimation()] opens the app.
#' * `vignette("surveytablemaker")` is the user guide. It is there if the package was installed with
#'   `build_vignettes = TRUE`.
#'
#' @section The steps in code:
#' \tabular{ll}{
#'   Read the data \tab [read_acs_pums()], [read_cps_ipums()], [read_survey_file()] \cr
#'   Define variables \tab [apply_mutate()], [az_puma_group()] \cr
#'   Describe the weights and standard errors \tab [design_acs()], [design_cps_gvf()], [design_asec()],
#'     [design_replicate()], [design_taylor()], [as_survey_design()] \cr
#'   Estimate a table \tab [estimate_table()] \cr
#'   Add tables from two surveys \tab [add_estimates()] \cr
#'   View a table \tab [as_grid()] \cr
#'   Save the Excel file and the script \tab [write_estimates()], [save_script()] \cr
#' }
#'
#' @section Data in the package:
#' [acs_example] and [cps_example] are made-up survey records for the examples. [az_puma_crosswalk], [cps_gvf],
#' [cps_npop] and [cps_layouts] are public reference tables. The package has no real survey records.
#'
#' @examples
#' x <- estimate_table(
#'   acs_example,
#'   rows      = "County",
#'   statistic = "mean",
#'   variable  = "Degree",
#'   filter    = "AGEP >= 25 & AGEP <= 64",
#'   mutate    = "
#'     County = az_puma_group(PUMA, YEAR, 'County'),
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

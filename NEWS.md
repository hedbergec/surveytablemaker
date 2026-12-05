# surveytablemaker 0.2.0

A general wrapper for the survey package. Nothing in the package is tied to one survey, place or report.

## New

* `estimate_survey()` runs any function of the survey package whose arguments are a formula and a design, such as
  `svyglm()`, `svychisq()`, `svyttest()`, `svyolr()` or `svyby()`, and returns a tidy table of estimates, the printed
  output, the objects, and a script. `then` runs code on the result, such as `regTermTest(fit, ~x)`.
* `estimate_table()` takes any function that works with `svyby()` as the statistic, by name or as a function, with its
  own arguments (`...` or `args`), and has a new `"variance"` statistic.
* Every cell has a confidence interval (`ci_lower`, `ci_upper`) and a design effect (`deff`); designs with clusters
  also give the number of clusters (`N_clusters`). `ci_method` gives intervals for proportions from `svyciprop()`.
* `design_taylor()` takes several stages of clusters, strata for each stage, finite population corrections,
  probabilities instead of weights, `nest`, and what to do with strata that have one cluster (`lonely_psu`).
  `design_replicate()` adds the JKn, JK2 and ACS methods and `combined_weights`.
* `apply_subset()` keeps the records that meet a condition and the variables named. `write_survey_file()` saves a
  prepared data set as a CSV file with the script that makes it. `check_variables()` counts the records in each value
  of new variables. `set_data_source()` records how data read another way were made.
* Scripts keep the comments typed in mutate statements and conditions, describe the design, and explain each step.
* New statistics `"row_proportion"`, `"col_proportion"`, `"row_percent"` and `"col_percent"`: the share of each row
  group in each column group, or the reverse, with standard errors, in the app and in JASP too.
* `add_estimates()` can subtract (`operation = "difference"`), such as one year from another.
* The app has new steps: *Prepare* (create variables, keep records and variables, save the prepared data) and *Any
  survey function*, and every design setting.
* A JASP module, in `jaspSurveyTableMaker/`, with the analyses *Survey Table* and *Any Survey Function*.

## Changed

* `design` has no default: say how the sample was drawn. `year` has no default: give `year = "YEAR"` for stacked
  years (a warning says so when the data have several years). The default confidence level is 95 percent, as in the
  survey package; use `conf_level = 0.90` for 90 percent margins of error.
* `read_cps_ipums()` needs the extract's DDI file or a layout.
* The example data are made up for six states; `acs_example` has two years and `cps_example` has household IDs.

## Removed

* The Arizona geography (`az_puma_group()`, `az_puma_crosswalk`), the attainment table templates, the CPS extract
  layouts (`cps_layouts`), and the BLS generalized variance function (`design_cps_gvf()`, `cps_gvf`, `cps_npop`).

# surveytablemaker 0.1.0

* First version: the app (`report_survey_estimation()`), tables in code (`estimate_table()`), Excel files
  (`write_estimates()`), and scripts that reproduce a table (`save_script()`).

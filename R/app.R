#' Open the app
#'
#' Opens a 'shiny' app in the browser that does everything the package does, without writing code. The app runs on
#' your own computer and the data stay there. Every result can be saved with the R script, with comments, that
#' makes it again.
#'
#' @section Steps in the app:
#' 1. **Data.** Type the path of a file, or browse for it, and press *Load data*. Then say how the sample was drawn:
#'    replicate weights, or strata, clusters and weights. Settings for ACS PUMS and CPS March supplement files are
#'    ready-made. Made-up example data let you try the app without a file.
#' 2. **Prepare.** Create variables with 'dplyr' mutate statements, such as `Adult = AGEP >= 18`, keep the
#'    records that meet a condition, and keep some variables. Check the new variables, and save the prepared data as
#'    a CSV file with its R script.
#' 3. **Table.** Define rows, columns and what to estimate, and press *Make table*. Every cell has its standard
#'    error, confidence interval, relative standard error, margin of error, design effect, N and weighted N. Save
#'    the Excel file and the R script.
#' 4. **Any survey function.** Run any function of the 'survey' package, such as `svyglm()` or `svychisq()`, with
#'    a formula and other arguments.
#' 5. **Saved tables.** Keep several tables, and add or subtract two that come from independent samples.
#'
#' @section Suppression:
#' The app never hides a cell. It can mark cells that have a high relative standard error, an extreme
#' proportion, a standard error of zero, or few records.
#'
#' @section Security:
#' The app runs the R code typed into its boxes, which is safe on your own computer. Do not put
#' the app on a server that other people can reach.
#'
#' @param data Optional data frame to start with.
#' @param design Design for `data`, such as [design_taylor()]. If it is not given, it is chosen in the app.
#' @param launch.browser,port Passed to [shiny::runApp()].
#' @return Nothing. The function runs until the app is closed.
#' @examples
#' if (interactive()) {
#'   # Start with an empty app and load files in it
#'   report_survey_estimation()
#'
#'   # Start with data that are already in R, here the made-up example
#'   report_survey_estimation(acs_example, design_acs())
#' }
#' @export
report_survey_estimation <- function(data = NULL, design = NULL, launch.browser = interactive(), port = NULL) {
  if (!is.null(data)) {
    if (!is.data.frame(data)) stop("`data` must be a data frame.", call. = FALSE)
    if (is.null(attr(data, "stm_recipe")$source)) {
      name <- paste(deparse(substitute(data)), collapse = " ")
      data <- set_data_source(data, name, paste0("# `", name, "` was already in R when the app was opened. ",
                                                 "Add the steps that make it here."))
    }
  }
  if (!is.null(design) && !inherits(design, "survey_spec")) {
    stop("`design` must come from design_taylor(), design_replicate(), design_acs() or design_asec().", call. = FALSE)
  }
  shiny::runApp(make_app(data, design), launch.browser = launch.browser, port = port)
}

make_app <- function(data = NULL, design = NULL) {
  shiny::shinyApp(
    ui = app_ui(),
    server = function(input, output, session) app_server(input, output, session, data, design),
    onStart = function() {
      # Microdata files are large
      old <- options(shiny.maxRequestSize = 4 * 1024^3)
      shiny::onStop(function() options(old))
    }
  )
}

# ---- User interface -----------------------------------------------------------------------

code_box <- function(id, label, rows, placeholder) {
  shiny::tagAppendAttributes(
    shiny::textAreaInput(id, label, rows = rows, width = "100%", placeholder = placeholder, resize = "vertical"),
    .cssSelector = "textarea",
    class = "code-box", spellcheck = "false", autocapitalize = "off", autocorrect = "off", wrap = "off"
  )
}

statistic_choices <- c(
  "Proportion or mean" = "mean",
  "Percent in each category" = "percent",
  "Number of people" = "count",
  "Row proportions (each row adds to 1)" = "row_proportion",
  "Row percents (each row adds to 100)" = "row_percent",
  "Column proportions (each column adds to 1)" = "col_proportion",
  "Column percents (each column adds to 100)" = "col_percent",
  "Total of a variable" = "total",
  "Median" = "median",
  "Other quantile" = "quantile",
  "Ratio of two variables" = "ratio",
  "Variance" = "variance",
  "Another survey function" = "function"
)

survey_functions <- c(
  "svyglm: regression (linear, logistic, Poisson)" = "svyglm",
  "svychisq: test of independence in a table" = "svychisq",
  "svyttest: difference of two means" = "svyttest",
  "svymean: means and proportions" = "svymean",
  "svytotal: totals" = "svytotal",
  "svyquantile: quantiles" = "svyquantile",
  "svyratio: ratios" = "svyratio",
  "svyby: any statistic by groups" = "svyby",
  "svyciprop: proportion with an interval" = "svyciprop",
  "svyvar: variances" = "svyvar",
  "svytable: weighted counts" = "svytable",
  "svyolr: ordinal regression" = "svyolr",
  "svycoxph: proportional hazards" = "svycoxph",
  "svyranktest: rank tests" = "svyranktest",
  "svyloglin: log-linear models" = "svyloglin",
  "Another function (type its name)" = "other"
)

show_choices <- c(
  "Estimate (SE)" = "both", "Estimate" = "estimate", "Standard error" = "se",
  "Confidence interval" = "ci", "Relative standard error" = "rse", "Margin of error" = "moe",
  "Design effect" = "deff", "N (unweighted records)" = "N", "Weighted N" = "weighted_N",
  "Number of clusters" = "N_clusters"
)

lonely_choices <- c("Stop with a message (survey's default)" = "", "Adjust: center at the grand mean" = "adjust",
                    "Average of the other strata" = "average", "Remove the stratum" = "remove",
                    "Sampled with certainty" = "certainty")

app_ui <- function() {
  bslib::page_navbar(
    id = "page",
    title = "Survey table maker",
    theme = bslib::bs_theme(version = 5, preset = "shiny"),
    fillable = FALSE,
    header = shiny::tags$head(shiny::tags$style(shiny::HTML("
      .code-box { font-family: ui-monospace, SFMono-Regular, Menlo, Consolas, monospace; font-size: 0.8rem; overflow-x: auto; }
      .result-grid td, .result-grid th { white-space: nowrap; font-variant-numeric: tabular-nums; }
      pre.shiny-text-output { max-height: 70vh; }
    "))),

    bslib::nav_panel("1. Data", value = "data", bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 400, open = "always",
        shiny::radioButtons("source", "Kind of data", c(
          "A data file (.csv, .tsv, .txt, .rds, .sav, .dta, .sas7bdat, .xlsx)" = "other",
          "ACS PUMS person files from Census (.csv)" = "acs",
          "IPUMS CPS extract (fixed-width .dat with its .xml)" = "cps",
          "Example: made-up ACS data" = "example_acs",
          "Example: made-up CPS data" = "example_cps",
          "Example: survey package school sample (apistrat)" = "example_api"
        )),
        shiny::conditionalPanel(
          "input.source == 'acs' || input.source == 'cps' || input.source == 'other'",
          shiny::textAreaInput("paths", "Path of the file on this computer", rows = 3, width = "100%",
                               placeholder = "One path per line. Several ACS years can be loaded together."),
          shiny::fileInput("upload", "Or choose the file", multiple = TRUE, width = "100%")
        ),
        shiny::conditionalPanel(
          "input.source == 'cps'",
          shiny::textInput("ddi", "Path of the DDI file (.xml)", width = "100%"),
          shiny::textInput("state", "State FIPS codes to keep (empty for all)", width = "100%",
                           placeholder = "For example 4, or 4, 6")
        ),
        shiny::actionButton("load", "Load data", class = "btn-primary")
      ),
      shiny::uiOutput("data_summary"),
      bslib::card(
        bslib::card_header("Weights and standard errors"),
        shiny::uiOutput("design_fixed"),
        shiny::conditionalPanel("output.design_is_fixed != true", shiny::tagList(
          shiny::selectInput("design", "How the standard errors are computed", width = "100%", choices = c(
            "Strata, clusters and weights (Taylor series)" = "taylor",
            "Replicate weights" = "replicate",
            "ACS PUMS person files: 80 replicate weights" = "acs",
            "CPS March supplement (ASEC): 160 replicate weights" = "asec"
          )),
          shiny::conditionalPanel("input.design == 'taylor'", bslib::layout_columns(
            col_widths = c(4, 4, 4),
            shiny::selectizeInput("tay_weight", "Weight", NULL),
            shiny::selectizeInput("tay_strata", "Strata", NULL, multiple = TRUE),
            shiny::selectizeInput("tay_psu", "Clusters, first stage first", NULL, multiple = TRUE),
            shiny::selectizeInput("tay_fpc", "Finite population corrections, one per stage", NULL, multiple = TRUE),
            shiny::selectInput("tay_lonely", "Strata with one cluster", lonely_choices),
            shiny::checkboxInput("tay_nest", "Cluster codes repeat in different strata (nest)", TRUE)
          )),
          shiny::conditionalPanel("input.design == 'replicate'", bslib::layout_columns(
            col_widths = c(4, 4, 4),
            shiny::selectizeInput("rep_weight", "Weight", NULL),
            shiny::textInput("rep_pattern", "Replicate weight names (pattern)", "REPWT[0-9]+"),
            shiny::selectInput("rep_type", "Method", c("successive-difference", "JK1", "JKn", "JK2", "BRR", "Fay",
                                                       "bootstrap", "ACS", "other")),
            shiny::numericInput("rep_scale", "Scale (empty: from the method)", NA),
            shiny::numericInput("rep_rho", "Fay coefficient (rho)", NA),
            shiny::checkboxInput("rep_mse", "Deviations from the full-sample estimate (mse)", TRUE)
          ))
        )),
        shiny::selectizeInput("year_var", "Variable whose values are separate samples, such as the survey year", NULL,
                              width = "100%")
      ),
      bslib::card(bslib::card_header("Variables in the data"), DT::DTOutput("variables", fill = FALSE))
    )),

    bslib::nav_panel("2. Prepare", value = "prepare", bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 520, open = "always",
        code_box("prep_code", "Create variables (mutate statements)", 8,
                 "# One statement per line, or separated by commas\nAdult = AGEP >= 18"),
        code_box("prep_filter", "Keep only the records where", 3, "STATE == 4"),
        shiny::selectizeInput("prep_select", "Keep only these variables (empty for all)", NULL, multiple = TRUE,
                              width = "100%"),
        shiny::div(
          class = "d-flex gap-2",
          shiny::actionButton("prep_apply", "Apply", class = "btn-primary"),
          shiny::actionButton("prep_check", "Check variables"),
          shiny::actionButton("prep_reset", "Start again")
        ),
        shiny::p(class = "small text-muted mt-2",
                 "Dropping records here is right for whole parts of the sample, such as other states. To estimate for ",
                 "a subgroup, such as adults, use the condition in step 3 or 4, which keeps the whole design.")
      ),
      shiny::uiOutput("prep_summary"),
      bslib::navset_card_tab(
        id = "prep_tab",
        bslib::nav_panel("Check variables", bslib::card_body(fillable = FALSE, shiny::uiOutput("prep_check_view"))),
        bslib::nav_panel("R script", bslib::card_body(fillable = FALSE, shiny::verbatimTextOutput("prep_script"))),
        bslib::nav_panel("Save the data", bslib::card_body(
          fillable = FALSE,
          shiny::p("Saves the prepared data as a CSV file, and the R script that makes it from the original file."),
          folder_input("prep_folder", "prep_browse"),
          shiny::textInput("prep_file", "File name", "prepared_data", width = "100%"),
          shiny::div(
            class = "d-flex gap-2",
            shiny::actionButton("prep_write", "Save CSV file and R script", class = "btn-primary"),
            shiny::downloadButton("prep_csv", "Download CSV", class = "btn-sm"),
            shiny::downloadButton("prep_r", "Download R script", class = "btn-sm")
          )
        ))
      )
    )),

    bslib::nav_panel("3. Table", value = "table", bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 520, open = "always",
        shiny::textInput("title", "Title", width = "100%"),
        shiny::div(
          class = "d-flex gap-2",
          shiny::actionButton("run", "Make table", class = "btn-primary"),
          shiny::actionButton("check", "Check variables")
        ),
        bslib::accordion(
          multiple = TRUE, open = c("Rows", "Columns", "What to estimate"),
          bslib::accordion_panel(
            "Rows",
            code_box("row_code", "Mutate statements that define row variables", 4,
                     "AgeGroup = case_when(AGEP < 25 ~ \"Under 25\", AGEP < 65 ~ \"25 to 64\", TRUE ~ \"65 and over\")"),
            shiny::selectizeInput("rows", "Row variables to use", NULL, multiple = TRUE, width = "100%"),
            shiny::textInput("row_total", "Label of the total row (empty for none)", "Total", width = "100%")
          ),
          bslib::accordion_panel(
            "Columns",
            code_box("col_code", "Mutate statements that define column variables", 6,
                     paste0("# ACS: HISP 2 to 24 is a Hispanic origin; RAC1P is race\n",
                            "RaceEth = case_when(\n  HISP > 1 ~ \"Hispanic\",\n  RAC1P == 1 ~ \"White\",\n",
                            "  RAC1P == 2 ~ \"Black\",\n  RAC1P %in% 3:9 ~ \"Another race\"\n)")),
            shiny::selectizeInput("cols", "Column variables to use", NULL, multiple = TRUE, width = "100%"),
            shiny::textInput("col_total", "Label of the total column (empty for none)", "Total", width = "100%")
          ),
          bslib::accordion_panel(
            "What to estimate",
            shiny::selectInput("statistic", "Statistic", statistic_choices, width = "100%"),
            shiny::conditionalPanel(
              "input.statistic == 'function'",
              shiny::textInput("stat_fun", "Function of the survey package, used with svyby()", "svyciprop", width = "100%"),
              code_box("stat_args", "Its other arguments", 2, "method = \"beta\"")
            ),
            code_box("stat_code", "Mutate statements that define analysis variables", 3,
                     "# ACS: SCHL 20 and up is an associate degree or higher\nDegree = as.numeric(SCHL >= 20)"),
            shiny::conditionalPanel(
              "['count', 'row_proportion', 'row_percent', 'col_proportion', 'col_percent'].indexOf(input.statistic) < 0",
              shiny::selectizeInput("variable", "Estimate the statistic from", NULL, multiple = TRUE, width = "100%")
            ),
            shiny::conditionalPanel(
              "input.statistic == 'ratio'",
              shiny::selectizeInput("denominator", "Divided by", NULL, width = "100%")
            ),
            shiny::conditionalPanel(
              "input.statistic == 'quantile'",
              shiny::numericInput("prob", "Quantile (0 to 1)", 0.25, 0.01, 0.99, 0.05)
            ),
            bslib::layout_columns(
              shiny::numericInput("conf", "Confidence level (%)", 95, 50, 99.9, 1),
              shiny::selectInput("ci_method", "Intervals for proportions",
                                 c("Estimate plus and minus the margin of error" = "wald", "Logit" = "logit",
                                   "Likelihood" = "likelihood", "Beta (Korn and Graubard)" = "beta",
                                   "Arcsine" = "asin", "Mean" = "mean", "xlogit" = "xlogit"))
            )
          ),
          bslib::accordion_panel(
            "Who is estimated",
            code_box("filter", "Estimate for the records where (the whole design is kept)", 2, "AGEP >= 25 & AGEP <= 64"),
            shiny::selectizeInput("years", "Years (empty for all)", NULL, multiple = TRUE, width = "100%")
          )
        )
      ),
      bslib::navset_card_tab(
        id = "result_tab",
        bslib::nav_panel("Table", bslib::card_body(fillable = FALSE, shiny::uiOutput("table_view"))),
        bslib::nav_panel("Check variables", bslib::card_body(fillable = FALSE, shiny::uiOutput("check_view"))),
        bslib::nav_panel("All cells", bslib::card_body(fillable = FALSE, DT::DTOutput("cells", fill = FALSE))),
        bslib::nav_panel("R script", bslib::card_body(fillable = FALSE, shiny::verbatimTextOutput("script")))
      )
    )),

    bslib::nav_panel("4. Any survey function", value = "function", bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 520, open = "always",
        shiny::selectInput("fn", "Function of the survey package", survey_functions, width = "100%"),
        shiny::conditionalPanel("input.fn == 'other'", shiny::textInput("fn_other", "Its name", width = "100%")),
        shiny::textInput("fn_formula", "Formula", width = "100%", placeholder = "Degree ~ Female + AGEP"),
        code_box("fn_args", "Other arguments", 2, "family = quasibinomial()"),
        code_box("fn_code", "Mutate statements for this analysis", 3,
                 "Degree = as.numeric(SCHL >= 20)\nFemale = as.numeric(SEX == 2)"),
        code_box("fn_filter", "Estimate for the records where (the whole design is kept)", 2, "AGEP >= 25"),
        code_box("fn_then", "Then run, on the result called fit (optional)", 2, "regTermTest(fit, ~Female)"),
        bslib::layout_columns(
          shiny::selectizeInput("fn_years", "Years (empty for all)", NULL, multiple = TRUE),
          shiny::numericInput("fn_conf", "Confidence level (%)", 95, 50, 99.9, 1)
        ),
        shiny::actionButton("fn_run", "Run", class = "btn-primary")
      ),
      bslib::navset_card_tab(
        id = "fn_tab",
        bslib::nav_panel("Results", bslib::card_body(fillable = FALSE, shiny::uiOutput("fn_view"))),
        bslib::nav_panel("Output", bslib::card_body(fillable = FALSE, shiny::verbatimTextOutput("fn_output"))),
        bslib::nav_panel("R script", bslib::card_body(fillable = FALSE, shiny::verbatimTextOutput("fn_script")))
      )
    )),

    bslib::nav_panel("5. Saved tables", value = "saved", bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 400, open = "always",
        shiny::h6("Add or subtract two saved tables"),
        shiny::p(class = "small text-muted",
                 "Combines the cells that have the same row label and column label. The tables must come from ",
                 "independent samples, such as two surveys, or two years of one survey."),
        shiny::selectInput("sum_a", "First table", character()),
        shiny::selectInput("sum_b", "Second table", character()),
        shiny::radioButtons("sum_op", NULL, c("First plus second" = "sum", "First minus second" = "difference")),
        shiny::textInput("sum_label", "Name of the result", "Combined", width = "100%"),
        shiny::actionButton("add", "Combine the tables", class = "btn-primary")
      ),
      shiny::uiOutput("saved_view")
    )),

    bslib::nav_panel("Help", value = "help", bslib::card(shiny::markdown(
      readLines(system.file("app", "help.md", package = "surveytablemaker"), encoding = "UTF-8"),
      extensions = TRUE
    )))
  )
}

# ---- Server -------------------------------------------------------------------------------

app_server <- function(input, output, session, start_data = NULL, start_design = NULL) {
  state <- shiny::reactiveValues(data = NULL, prepared = NULL, prep_check = NULL, result = NULL, check = NULL,
                                 fn_result = NULL, saved = list(), shown = NULL)
  blank_to_null <- function(x) if (is.null(x) || length(x) == 0 || !any(nzchar(trimws(x)))) NULL else trimws(x)

  show_error <- function(e) {
    shiny::showNotification(conditionMessage(e), type = "error", duration = 15)
    NULL
  }
  # The data every step uses: prepared if step 2 was applied, as loaded otherwise
  current <- shiny::reactive(state$prepared %||% state$data)

  # ---- 1. Data ----
  output$design_is_fixed <- shiny::reactive(!is.null(start_design))
  shiny::outputOptions(output, "design_is_fixed", suspendWhenHidden = FALSE)
  output$design_fixed <- shiny::renderUI({
    if (is.null(start_design)) return(NULL)
    shiny::p("Set when the app was opened: ", shiny::strong(start_design$label))
  })

  guess_design <- function(vars, source) {
    if (source == "example_api") return(list(design = "taylor", weight = "pw", strata = "stype", fpc = "fpc"))
    if (source == "example_cps") return(list(design = "taylor", weight = "WTFINL", psu = "CPSID"))
    if ("PWGTP80" %in% vars) return(list(design = "acs"))
    if ("REPWTP160" %in% vars) return(list(design = "asec"))
    weight <- utils::head(vars[grepl("wt|weight", vars, ignore.case = TRUE)], 1)
    list(design = "taylor", weight = if (length(weight)) weight else "")
  }

  use_data <- function(data, source = "other") {
    state$data <- data
    state$prepared <- NULL
    state$prep_check <- NULL
    state$result <- NULL
    state$check <- NULL
    state$fn_result <- NULL
    vars <- names(data)
    main_vars <- vars[!grepl("^(PWGTP|REPWTP?)[0-9]+$", vars)]

    guess <- guess_design(vars, source)
    if (is.null(start_design)) shiny::updateSelectInput(session, "design", selected = guess$design)
    shiny::updateSelectizeInput(session, "tay_weight", choices = c("None (unweighted)" = "", main_vars),
                                selected = guess$weight %||% "", server = TRUE)
    shiny::updateSelectizeInput(session, "rep_weight", choices = main_vars, server = TRUE)
    shiny::updateSelectizeInput(session, "tay_strata", choices = main_vars, selected = guess$strata %||% character())
    shiny::updateSelectizeInput(session, "tay_psu", choices = main_vars, selected = guess$psu %||% character())
    shiny::updateSelectizeInput(session, "tay_fpc", choices = main_vars, selected = guess$fpc %||% character())
    shiny::updateSelectizeInput(session, "prep_select", choices = vars, selected = character(), server = TRUE)
    year <- utils::head(vars[tolower(vars) == "year"], 1)
    shiny::updateSelectizeInput(session, "year_var", choices = c("None (one sample)" = "", main_vars),
                                selected = if (length(year)) year else "")
    update_choices()
  }

  shiny::observeEvent(input$load, {
    data <- tryCatch(shiny::withProgress(message = "Reading the data", value = 0.5, {
      uploaded <- is.null(input$paths) || !nzchar(trimws(input$paths))
      files <- if (uploaded) input$upload$datapath else strsplit(input$paths, "\n")[[1]]
      if (input$source %in% c("acs", "cps", "other") && length(files) == 0) {
        stop("Type the path of a file, or choose it.", call. = FALSE)
      }
      states <- suppressWarnings(as.numeric(strsplit(input$state %||% "", "[,; ]+")[[1]]))
      states <- states[!is.na(states)]
      x <- switch(input$source,
        example_acs = surveytablemaker::acs_example,
        example_cps = surveytablemaker::cps_example,
        example_api = set_data_source(
          local({
            env <- new.env()
            utils::data("api", package = "survey", envir = env)
            env$apistrat
          }),
          "local({\n  data(api, package = \"survey\")\n  apistrat\n})",
          "# A stratified sample of California schools, from the survey package"
        ),
        acs   = read_acs_pums(files),
        cps   = read_cps_ipums(files, ddi = blank_to_null(input$ddi), state = if (length(states)) states),
        other = read_survey_file(files)
      )
      # An uploaded file is a temporary copy. The script gets the file's own name instead.
      if (uploaded && input$source %in% c("acs", "cps", "other")) {
        recipe <- attr(x, "stm_recipe")
        for (i in seq_along(files)) {
          recipe$source <- gsub(normalizePath(files[i], winslash = "/"), input$upload$name[i], recipe$source, fixed = TRUE)
        }
        recipe$note <- "# The file was chosen in the browser. Add its folder to the name below."
        attr(x, "stm_recipe") <- recipe
      }
      x
    }), error = show_error)
    if (!is.null(data)) use_data(data, input$source)
  })

  shiny::observeEvent(TRUE, if (!is.null(start_data)) use_data(start_data), once = TRUE)

  output$data_summary <- shiny::renderUI({
    if (is.null(state$data)) {
      return(bslib::card(shiny::p("Choose the kind of data and press ", shiny::strong("Load data"), ".")))
    }
    d <- state$data
    by_year <- if (is_var(input$year_var, d)) table(d[[input$year_var]]) else NULL
    bslib::card(
      shiny::p(shiny::strong(format(nrow(d), big.mark = ",")), " records and ",
               shiny::strong(ncol(d)), " variables are loaded.",
               if (!is.null(by_year) && length(by_year) <= 30) {
                 paste0(" Records by ", input$year_var, ": ",
                        paste0(names(by_year), " ", format(as.vector(by_year), big.mark = ",", trim = TRUE),
                               collapse = "; "), ".")
               }),
      shiny::p(shiny::actionButton("go_prepare", "Go to step 2: prepare the data", class = "btn-primary btn-sm"))
    )
  })
  shiny::observeEvent(input$go_prepare, bslib::nav_select("page", "prepare"))

  output$variables <- DT::renderDT({
    shiny::req(current())
    d <- current()
    d <- d[, !grepl("^(PWGTP|REPWTP?)[0-9]+$", names(d)), drop = FALSE]
    d <- d[unique(round(seq(1, nrow(d), length.out = min(nrow(d), 5000)))), , drop = FALSE]
    info <- data.frame(
      Variable = names(d),
      Type = vapply(d, function(v) class(v)[1], ""),
      Missing = sprintf("%.0f%%", 100 * vapply(d, function(v) mean(is.na(v)), 0)),
      Values = vapply(d, function(v) {
        u <- sort(unique(v))
        shown <- paste(format(utils::head(u, 8), trim = TRUE), collapse = ", ")
        if (length(u) > 8) paste0(shown, ", ...") else shown
      }, "")
    )
    DT::datatable(info, rownames = FALSE, options = list(pageLength = 25, dom = "ftp"), selection = "none")
  })

  design <- shiny::reactive({
    if (!is.null(start_design)) return(start_design)
    finite <- function(x) if (isTRUE(is.finite(x))) x
    switch(input$design,
      acs = design_acs(),
      asec = design_asec(),
      replicate = design_replicate(input$rep_weight, input$rep_pattern, input$rep_type,
                                   scale = finite(input$rep_scale), rho = finite(input$rep_rho),
                                   mse = isTRUE(input$rep_mse)),
      taylor = design_taylor(blank_to_null(input$tay_weight), strata = blank_to_null(input$tay_strata),
                             psu = blank_to_null(input$tay_psu), fpc = blank_to_null(input$tay_fpc),
                             nest = isTRUE(input$tay_nest), lonely_psu = blank_to_null(input$tay_lonely))
    )
  })

  # ---- 2. Prepare ----
  prepare <- function() {
    if (is.null(state$data)) stop("Load data in step 1 first.", call. = FALSE)
    x <- apply_mutate(state$data, input$prep_code %||% "")
    apply_subset(x, filter = input$prep_filter, select = input$prep_select)
  }
  shiny::observeEvent(input$prep_apply, {
    x <- tryCatch(shiny::withProgress(message = "Preparing the data", value = 0.5, prepare()), error = show_error)
    if (!is.null(x)) {
      state$prepared <- x
      state$result <- NULL
      update_choices()
      shiny::showNotification(paste0("The prepared data have ", format(nrow(x), big.mark = ","), " records and ",
                                     ncol(x), " variables."), type = "message")
    }
  })
  shiny::observeEvent(input$prep_reset, {
    state$prepared <- NULL
    state$prep_check <- NULL
    update_choices()
  })
  shiny::observeEvent(input$prep_check, {
    state$prep_check <- tryCatch({
      x <- prepare()
      made <- names(parse_mutate(input$prep_code %||% ""))
      if (length(made) == 0) stop("There are no new variables to check.", call. = FALSE)
      list(kept = nrow(x), total = nrow(state$data),
           tables = check_variables(x, made, by = if (is_var(input$year_var, x)) input$year_var))
    }, error = show_error)
    if (!is.null(state$prep_check)) bslib::nav_select("prep_tab", "Check variables")
  })
  output$prep_summary <- shiny::renderUI({
    if (is.null(state$data)) return(bslib::card(shiny::p("Load data in step 1 first.")))
    d <- current()
    bslib::card(shiny::p(
      if (is.null(state$prepared)) "Nothing is applied yet: the next steps use the data as loaded, " else "The prepared data have ",
      shiny::strong(format(nrow(d), big.mark = ",")), " records and ", shiny::strong(ncol(d)), " variables",
      if (!is.null(state$prepared)) paste0(" (", format(nrow(state$data), big.mark = ","), " records loaded)"), "."
    ))
  })
  output$prep_check_view <- shiny::renderUI({
    if (is.null(state$prep_check)) {
      return(shiny::p("Press ", shiny::strong("Check variables"), " to count the records in each value of each new variable."))
    }
    check_ui(state$prep_check)
  })
  output$prep_script <- shiny::renderText({
    shiny::req(current())
    paste(data_script(current(), paste0(file_name(input$prep_file, "prepared_data"), ".csv")), collapse = "\n")
  })
  browse_folder(input, session, "prep_browse", "prep_folder")
  shiny::observeEvent(input$prep_write, {
    tryCatch({
      folder <- path.expand(trimws(input$prep_folder))
      if (!dir.exists(folder)) stop("This folder does not exist: ", folder, call. = FALSE)
      files <- write_survey_file(current(), file.path(folder, paste0(file_name(input$prep_file, "prepared_data"), ".csv")))
      shiny::showNotification(paste("Saved", paste(basename(files), collapse = " and "), "in", folder),
                              type = "message", duration = 10)
    }, error = function(e) show_error(simpleError(sub("Use overwrite = TRUE to replace it.", "Choose another file name.",
                                                       conditionMessage(e), fixed = TRUE))))
  })
  output$prep_csv <- shiny::downloadHandler(
    filename = function() paste0(file_name(input$prep_file, "prepared_data"), ".csv"),
    content = function(file) data.table::fwrite(as.data.frame(current()), file, na = "")
  )
  output$prep_r <- shiny::downloadHandler(
    filename = function() paste0(file_name(input$prep_file, "prepared_data"), ".R"),
    content = function(file) writeLines(data_script(current(), paste0(file_name(input$prep_file, "prepared_data"), ".csv")), file)
  )

  # ---- 3. Table: the variables the statements define become choices as they are typed ----
  defined <- function(code) {
    tryCatch(names(parse_mutate(code %||% "")), error = function(e) character())
  }
  code <- shiny::debounce(shiny::reactive(list(row = input$row_code, col = input$col_code, stat = input$stat_code)), 600)
  last_defined <- list(row = character(), col = character(), stat = character())

  update_choices <- function() {
    in_data <- names(shiny::isolate(current()))
    in_data <- in_data[!grepl("^(PWGTP|REPWTP?)[0-9]+$", in_data)]
    now <- lapply(list(row = input$row_code, col = input$col_code, stat = input$stat_code), defined)
    ids <- c(row = "rows", col = "cols", stat = "variable")
    for (box in names(ids)) {
      others <- unlist(now[setdiff(names(now), box)], use.names = FALSE)
      choices <- unique(c(now[[box]], others, in_data))
      # Keep what is selected and add what was just defined. The last analysis variable is the one to estimate.
      new <- setdiff(now[[box]], last_defined[[box]])
      if (box == "stat" && length(new) > 0) new <- utils::tail(new, 1)
      selected <- unique(c(intersect(input[[ids[[box]]]], choices), new))
      shiny::updateSelectizeInput(session, ids[[box]], choices = choices, selected = selected)
    }
    shiny::updateSelectizeInput(session, "denominator", choices = unique(c(now$stat, in_data)),
                                selected = input$denominator)
    last_defined <<- now
  }
  shiny::observeEvent(code(), if (!is.null(state$data)) update_choices())

  shiny::observe({
    d <- current()
    years <- if (is_var(input$year_var, d)) sort(unique(d[[input$year_var]])) else character()
    shiny::updateSelectizeInput(session, "years", choices = as.character(years), selected = character())
    shiny::updateSelectizeInput(session, "fn_years", choices = as.character(years), selected = character())
  })

  # All statements, in the order rows, columns, analysis variables
  statements <- function() {
    paste(c(input$row_code, input$col_code, input$stat_code), collapse = "\n")
  }
  # The condition, with the years chosen
  chosen_filter <- function(text, years) {
    parts <- c(
      if (has_code(text %||% "")) text,
      if (length(years) > 0) paste0(input$year_var, " %in% ", code_value(utils::type.convert(years, as.is = TRUE)))
    )
    if (length(parts) == 0) return(NULL)
    if (length(parts) == 1) parts else paste0("(", trimws(parts[1]), ") & ", parts[2])
  }
  need_data <- function() {
    if (is.null(state$data)) {
      shiny::showNotification("Load data in step 1 first.", type = "warning")
      return(FALSE)
    }
    TRUE
  }

  shiny::observeEvent(input$run, {
    if (!need_data()) return()
    result <- tryCatch(shiny::withProgress(message = "Estimating", value = 0, {
      if (!(input$statistic %in% no_variable_statistics) && length(input$variable) == 0) {
        stop("Choose what to estimate the statistic from.", call. = FALSE)
      }
      data <- apply_mutate(current(), statements())
      estimate_table(
        data, rows = input$rows, cols = input$cols,
        statistic = if (input$statistic == "function") trimws(input$stat_fun) else input$statistic,
        variable = input$variable, args = if (input$statistic == "function") input$stat_args,
        denominator = if (input$statistic == "ratio") input$denominator,
        design = design(), filter = chosen_filter(input$filter, input$years), year = blank_to_null(input$year_var),
        row_total = blank_to_null(input$row_total), col_total = blank_to_null(input$col_total),
        prob = if (input$statistic == "quantile") input$prob else 0.5,
        conf_level = (input$conf %||% 95) / 100, ci_method = input$ci_method,
        progress = function(fraction, message) shiny::setProgress(fraction, detail = message)
      )
    }), error = show_error)
    if (!is.null(result)) {
      attr(result, "title") <- blank_to_null(input$title)
      state$result <- result
      bslib::nav_select("result_tab", "Table")
    }
  })

  shiny::observeEvent(input$check, {
    if (!need_data()) return()
    state$check <- tryCatch(shiny::withProgress(message = "Creating the variables", value = 0.5, {
      made <- names(parse_mutate(statements()))
      if (length(made) == 0) stop("There are no new variables to check.", call. = FALSE)
      data <- apply_mutate(current(), statements())
      filter <- chosen_filter(input$filter, input$years)
      list(kept = sum(filter_rows(data, filter %||% "")), total = nrow(data),
           tables = check_variables(data, made, filter = filter, by = if (is_var(input$year_var, data)) input$year_var))
    }), error = show_error)
    if (!is.null(state$check)) bslib::nav_select("result_tab", "Check variables")
  })

  output$check_view <- shiny::renderUI({
    if (is.null(state$check)) {
      return(shiny::p("Press ", shiny::strong("Check variables"), " to see how many records fall in each group you defined."))
    }
    check_ui(state$check)
  })

  # The same view is used for a new table and for a saved one
  result_view("main", shiny::reactive(state$result), input, output, session,
              on_save = function(name, x) {
                state$saved[[name]] <- x
                shiny::showNotification(paste0("Saved as \"", name, "\". See step 5."), type = "message")
              })
  output$table_view <- shiny::renderUI({
    if (is.null(state$result)) {
      return(shiny::p("Define the rows, the columns and what to estimate, then press ", shiny::strong("Make table"), "."))
    }
    result_ui("main", state$result, save = TRUE)
  })
  output$cells <- DT::renderDT({
    shiny::req(state$result)
    cells_table(as.data.frame(state$result))
  })
  output$script <- shiny::renderText({
    if (is.null(state$result)) return("# Make a table to see the script that makes it again.")
    paste(table_script(state$result), collapse = "\n")
  })

  # ---- 4. Any survey function ----
  shiny::observeEvent(input$fn_run, {
    if (!need_data()) return()
    x <- tryCatch(shiny::withProgress(message = "Running", value = 0.5, {
      fun <- if (input$fn == "other") trimws(input$fn_other) else input$fn
      if (!nzchar(fun)) stop("Type the name of the function.", call. = FALSE)
      data <- apply_mutate(current(), input$fn_code %||% "")
      estimate_survey(data, fun = fun, formula = blank_to_null(input$fn_formula), args = input$fn_args,
                      then = input$fn_then, design = design(), filter = chosen_filter(input$fn_filter, input$fn_years),
                      year = blank_to_null(input$year_var), conf_level = (input$fn_conf %||% 95) / 100)
    }), error = show_error)
    if (!is.null(x)) {
      attr(x, "title") <- paste0("Results of ", attr(x, "fun"), "()")
      state$fn_result <- x
      bslib::nav_select("fn_tab", "Results")
    }
  })
  result_view("fn", shiny::reactive(state$fn_result), input, output, session)
  output$fn_view <- shiny::renderUI({
    if (is.null(state$fn_result)) {
      return(shiny::p("Choose a function, type its formula and other arguments, and press ", shiny::strong("Run"), "."))
    }
    result_ui("fn", state$fn_result, save = FALSE)
  })
  output$fn_output <- shiny::renderText({
    x <- state$fn_result
    if (is.null(x)) return("")
    paste(unlist(lapply(names(x$output), function(n) c(if (n != "All") paste("====", n, "===="), x$output[[n]], ""))),
          collapse = "\n")
  })
  output$fn_script <- shiny::renderText({
    if (is.null(state$fn_result)) return("# Run a function to see the script that makes the results again.")
    paste(table_script(state$fn_result), collapse = "\n")
  })

  # ---- 5. Saved tables ----
  shiny::observe({
    tables <- names(state$saved)
    kept <- intersect(shiny::isolate(input$sum_a), tables)
    shiny::updateSelectInput(session, "sum_a", choices = tables, selected = if (length(kept)) kept else tables[1])
    shiny::updateSelectInput(session, "sum_b", choices = tables, selected = utils::tail(tables, 1))
  })
  output$saved_view <- shiny::renderUI({
    if (length(state$saved) == 0) {
      return(shiny::p("No tables are saved yet. Make a table in step 3, give it a name and press ",
                      shiny::strong("Keep this table"), "."))
    }
    bslib::card(
      shiny::selectInput("shown", "Saved table", names(state$saved), selected = state$shown %||% utils::tail(names(state$saved), 1)),
      shiny::uiOutput("saved_table")
    )
  })
  saved_result <- shiny::reactive({
    shiny::req(input$shown)
    state$saved[[input$shown]]
  })
  result_view("saved", saved_result, input, output, session)
  output$saved_table <- shiny::renderUI(result_ui("saved", saved_result(), save = FALSE))

  shiny::observeEvent(input$add, {
    x <- tryCatch({
      if (length(state$saved) < 2) stop("Save two tables in step 3 first.", call. = FALSE)
      if (input$sum_a == input$sum_b) stop("Choose two different tables.", call. = FALSE)
      name <- blank_to_null(input$sum_label) %||% "Combined"
      sum <- add_estimates(state$saved[[input$sum_a]], state$saved[[input$sum_b]], label = name,
                           operation = input$sum_op %||% "sum")
      attr(sum, "title") <- name
      sum
    }, error = show_error)
    if (!is.null(x)) {
      state$saved[[attr(x, "title")]] <- x
      state$shown <- attr(x, "title")
    }
  })

  # For tests
  shiny::exportTestValues(result = as.data.frame(state$result), saved = names(state$saved),
                          prepared = dim(state$prepared), fn = state$fn_result$results)
}

is_var <- function(name, data) !is.null(data) && !is.null(name) && nzchar(name) && name %in% names(data)

file_name <- function(name, default) {
  if (is.null(name) || !nzchar(trimws(name))) default else sub("\\.(xlsx|R|csv)$", "", trimws(name))
}

check_ui <- function(check) {
  shiny::tagList(
    shiny::p(format(check$kept, big.mark = ","), " of ", format(check$total, big.mark = ","),
             " records are counted. The tables show N (unweighted records)."),
    lapply(names(check$tables), function(v) shiny::tagList(shiny::h6(v), html_grid(check$tables[[v]])))
  )
}

cells_table <- function(x) {
  numbers <- intersect(c("estimate", "se", "ci_lower", "ci_upper", "rse", "moe", "deff", "statistic", "p_value"),
                       names(x))
  DT::formatSignif(
    DT::datatable(x, rownames = FALSE, filter = "top", selection = "none",
                  options = list(pageLength = 25, scrollX = TRUE, dom = "tip")),
    numbers, 4
  )
}

# ---- A view of one result: controls, table, and buttons ------------------------------------

result_ui <- function(id, x, save) {
  key <- function(name) paste0(id, "_", name)
  base <- gsub("[^A-Za-z0-9]+", "_", attr(x, "title") %||% "survey_results")
  base <- sub("_+$", "", substr(base, 1, 40))
  buttons <- bslib::layout_columns(
    col_widths = c(6, 6),
    shiny::div(
      shiny::h6("Save to this computer"),
      folder_input(key("folder"), key("browse")),
      shiny::textInput(key("file"), "File name", base, width = "100%"),
      shiny::actionButton(key("write"), "Save Excel file and R script", class = "btn-primary")
    ),
    shiny::div(
      shiny::h6("Or download"),
      shiny::downloadButton(key("xlsx"), "Excel file", class = "btn-sm"),
      shiny::downloadButton(key("r"), "R script", class = "btn-sm"),
      if (save) shiny::tagList(
        shiny::h6("Keep this table for step 5", class = "mt-4"),
        shiny::textInput(key("name"), "Name", attr(x, "title") %||% "Table", width = "100%"),
        shiny::actionButton(key("keep"), "Keep this table")
      )
    )
  )

  if (inherits(x, "survey_result")) {
    return(shiny::tagList(
      shiny::h5(attr(x, "call_text")),
      shiny::p(class = "small text-muted",
               paste0("Standard errors: ", attr(x, "design"), ". ",
                      if (!is.null(filter_label(attr(x, "filter")))) paste0("Records included: ", filter_label(attr(x, "filter")), ". "),
                      "N: ", paste0(ifelse(is.na(x$n$year), "", paste0(x$n$year, " ")), format(x$n$N, big.mark = ","),
                                    collapse = "; "), ".")),
      if (nrow(x$results) > 0) cells_table(x$results) else shiny::p("This function gives no table of estimates. See the Output tab."),
      shiny::hr(),
      buttons
    ))
  }

  years <- unique(x$year)
  variables <- unique(x$variable)
  choices <- show_choices
  have <- vapply(choices, function(v) v %in% c("both", "ci") || (!is.null(x[[v]]) && !all(is.na(x[[v]]))), logical(1))
  choices <- choices[have]
  shiny::tagList(
    shiny::h5(attr(x, "title") %||% "Survey estimates"),
    bslib::layout_columns(
      col_widths = c(4, 3, 5),
      shiny::selectInput(key("show"), "Show", choices),
      if (!all(is.na(years))) shiny::selectInput(key("year"), "Year", years, selected = max(years)),
      if (length(variables) > 1) shiny::selectInput(key("variable"), "Analysis variable", variables)
    ),
    shiny::checkboxInput(key("mark"), "Mark cells that meet a flag with *", TRUE, width = "100%"),
    shiny::uiOutput(key("grid")),
    shiny::p(class = "small text-muted mt-2",
             paste0("Standard errors: ", attr(x, "design"), ". ",
                    if (!is.null(filter_label(attr(x, "filter")))) paste0("Records included: ", filter_label(attr(x, "filter")), ". "),
                    "Confidence level: ", 100 * attr(x, "conf_level"), "%. ",
                    "No cells are hidden. * = relative standard error of 0.25 or more, proportion of 2% or less or 98% or more, ",
                    "standard error of zero, or fewer than 30 records.")),
    shiny::hr(),
    buttons
  )
}

result_view <- function(id, result, input, output, session, on_save = NULL) {
  key <- function(name) paste0(id, "_", name)
  file_base <- function() file_name(input[[key("file")]], "survey_results")

  output[[key("grid")]] <- shiny::renderUI({
    x <- result()
    shiny::req(x, input[[key("show")]], inherits(x, "survey_estimates"))
    year <- if (all(is.na(x$year))) NA else utils::type.convert(input[[key("year")]] %||% max(x$year), as.is = TRUE)
    variable <- input[[key("variable")]] %||% x$variable[1]
    # The controls can still hold a choice from the table shown before
    if (!(year %in% x$year)) year <- max(x$year)
    if (!(variable %in% x$variable)) variable <- x$variable[1]
    text <- format_cells(x, input[[key("show")]], isTRUE(input[[key("mark")]]))
    html_grid(layout_grid(x, text, year, variable))
  })

  output[[key("xlsx")]] <- shiny::downloadHandler(
    filename = function() paste0(file_base(), ".xlsx"),
    content = function(file) write_estimates(result(), file, title = attr(result(), "title"), script = FALSE, overwrite = TRUE)
  )
  output[[key("r")]] <- shiny::downloadHandler(
    filename = function() paste0(file_base(), ".R"),
    content = function(file) save_script(result(), file, excel_file = paste0(file_base(), ".xlsx"), overwrite = TRUE)
  )

  browse_folder(input, session, key("browse"), key("folder"))

  shiny::observeEvent(input[[key("write")]], {
    tryCatch({
      folder <- path.expand(trimws(input[[key("folder")]]))
      if (!dir.exists(folder)) stop("This folder does not exist: ", folder, call. = FALSE)
      files <- write_estimates(result(), file.path(folder, paste0(file_base(), ".xlsx")), title = attr(result(), "title"))
      shiny::showNotification(paste("Saved", paste(basename(files), collapse = " and "), "in", folder),
                              type = "message", duration = 10)
    }, error = function(e) {
      message <- sub("Use overwrite = TRUE to replace it.", "Choose another file name.", conditionMessage(e), fixed = TRUE)
      shiny::showNotification(message, type = "error", duration = 15)
    })
  })

  if (!is.null(on_save)) {
    shiny::observeEvent(input[[key("keep")]], {
      name <- trimws(input[[key("name")]])
      if (nzchar(name)) on_save(name, result()) else shiny::showNotification("Type a name first.", type = "warning")
    })
  }
}

# Cells as text: percentages for proportions, numbers with commas otherwise
format_cells <- function(x, show, mark) {
  percent <- isTRUE(attr(x, "proportion"))
  scaled <- isTRUE(attr(x, "percent"))
  number <- function(v, digits) {
    text <- if (percent || scaled) paste0(formatC(if (scaled) v else 100 * v, digits = 1, format = "f"), "%") else {
      formatC(v, digits = digits, format = "f", big.mark = ",")
    }
    ifelse(is.na(v), "NA", text)
  }
  digits <- if (max(abs(x$estimate), na.rm = TRUE) >= 100) 0 else 2
  text <- switch(show,
    both       = paste0(number(x$estimate, digits), " (", sub("%", "", number(x$se, digits)), ")"),
    estimate   = number(x$estimate, digits),
    se         = number(x$se, digits),
    ci         = paste0(number(x$ci_lower, digits), " to ", number(x$ci_upper, digits)),
    moe        = number(x$moe, digits),
    rse        = ifelse(is.na(x$rse), "NA", formatC(x$rse, digits = 3, format = "f")),
    deff       = ifelse(is.na(x$deff), "NA", formatC(x$deff, digits = 2, format = "f")),
    N          = formatC(x$N, format = "d", big.mark = ","),
    weighted_N = formatC(x$weighted_N, format = "f", digits = 0, big.mark = ","),
    N_clusters = formatC(x$N_clusters, format = "d", big.mark = ",")
  )
  flagged <- x$flag_rse | x$flag_extreme | x$flag_se_zero | x$flag_small_n
  if (mark) paste0(text, ifelse(flagged, " *", "")) else text
}

# A plain HTML table. Cells with no records are empty.
html_grid <- function(grid) {
  label_cols <- intersect(c("row_var", "group", "value"), names(grid))
  header <- ifelse(names(grid) == "row_var", "Row variable", ifelse(names(grid) %in% c("group", "value"), "", names(grid)))
  cell <- function(name, value) {
    value <- if (is.na(value)) "" else if (is.numeric(value)) format(value, big.mark = ",") else as.character(value)
    if (name %in% label_cols) shiny::tags$th(scope = "row", value) else shiny::tags$td(class = "text-end", value)
  }
  shiny::div(class = "table-responsive result-grid", shiny::tags$table(
    class = "table table-sm table-hover",
    shiny::tags$thead(shiny::tags$tr(Map(function(h, n) {
      shiny::tags$th(scope = "col", class = if (!(n %in% label_cols)) "text-end", h)
    }, unname(header), names(grid)))),
    shiny::tags$tbody(lapply(seq_len(nrow(grid)), function(i) {
      shiny::tags$tr(lapply(names(grid), function(n) cell(n, grid[[n]][i])))
    }))
  ))
}

# ---- Choosing a folder -------------------------------------------------------------------

# A folder box with a Browse button. It starts at the user's Documents folder.
folder_input <- function(id, browse_id) {
  shiny::div(
    class = "d-flex gap-2 align-items-end",
    shiny::div(class = "flex-grow-1", shiny::textInput(id, "Folder", documents_folder(), width = "100%")),
    shiny::div(class = "mb-3", shiny::actionButton(browse_id, "Browse...", icon = shiny::icon("folder-open")))
  )
}

# The Browse button opens the computer's own folder dialog and puts the folder chosen in the box
browse_folder <- function(input, session, browse_id, folder_id) {
  shiny::observeEvent(input[[browse_id]], {
    chosen <- tryCatch(choose_folder(path.expand(trimws(input[[folder_id]] %||% ""))), error = function(e) NULL)
    if (is.null(chosen)) {
      shiny::showNotification("No folder was chosen. You can also type the folder.", type = "message")
    } else {
      shiny::updateTextInput(session, folder_id, value = chosen)
    }
  })
}

# The user's Documents folder, or the home folder if there is none
documents_folder <- function() {
  home <- if (.Platform$OS.type == "windows") Sys.getenv("USERPROFILE", path.expand("~")) else path.expand("~")
  docs <- file.path(home, "Documents")
  normalizePath(if (dir.exists(docs)) docs else home, winslash = "/", mustWork = FALSE)
}

# Ask for a folder with the computer's own dialog. NULL when the dialog is cancelled or cannot be shown.
choose_folder <- function(start = documents_folder()) {
  if (!nzchar(start) || !dir.exists(start)) start <- documents_folder()
  clean <- function(x) {
    if (length(x) == 0 || is.na(x[1]) || !nzchar(x[1])) return(NULL)
    normalizePath(sub("[/\\\\]+$", "", x[1]), winslash = "/", mustWork = FALSE)
  }
  run <- function(command, args) {
    out <- suppressWarnings(system2(command, args, stdout = TRUE, stderr = FALSE))
    if (!is.null(attr(out, "status")) && attr(out, "status") != 0) character() else out
  }

  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable() &&
      rstudioapi::hasFun("selectDirectory")) {
    return(clean(rstudioapi::selectDirectory(caption = "Choose a folder", path = start)))
  }
  if (.Platform$OS.type == "windows") {
    return(clean(utils::choose.dir(default = normalizePath(start, winslash = "\\"), caption = "Choose a folder")))
  }
  if (Sys.info()[["sysname"]] == "Darwin") {
    script <- sprintf('POSIX path of (choose folder with prompt "Choose a folder" default location (POSIX file "%s"))',
                      start)
    return(clean(run("osascript", c("-e", shQuote(script)))))
  }
  if (nzchar(Sys.which("zenity"))) {
    return(clean(run("zenity", c("--file-selection", "--directory", shQuote(paste0("--filename=", start, "/"))))))
  }
  if (nzchar(Sys.which("kdialog"))) {
    return(clean(run("kdialog", c("--getexistingdirectory", shQuote(start)))))
  }
  if (capabilities("tcltk") && requireNamespace("tcltk", quietly = TRUE)) {
    return(clean(tcltk::tk_choose.dir(default = start, caption = "Choose a folder")))
  }
  NULL
}

#' Open the table-making app
#'
#' Opens a 'shiny' app in the browser for making tables from survey microdata. The app runs on your own
#' computer and the data stay there.
#'
#' @section Steps in the app:
#' 1. **Data.** Choose the kind of file and type its path, or browse for it. Press *Load data*. The weights
#'    and standard error method are set for ACS PUMS and CPS basic monthly files. For other files, choose them here.
#'    The made-up example data let you try the app without a file.
#' 2. **Table.** Type 'dplyr' mutate statements in three boxes:
#'    * *Row variables*: each one is a set of rows, such as `Region = if_else(PUMA < 200, "Maricopa", "Elsewhere")`;
#'    * *Column variables*: each one is a set of columns;
#'    * *Analysis variables*: what to estimate, such as `Degree = as.numeric(SCHL >= 20)`.
#'
#'    Variables that are already in the data can be chosen without a statement. Then choose the
#'    statistic, type a condition for who is included, and press *Make table*.
#' 3. **Results.** See the estimates, standard errors, relative standard errors, margins of error, N
#'    and weighted N. *Check variables* shows how many records fall in each new group. Save the Excel file and
#'    the R script that makes the same table again.
#' 4. **Saved tables.** Keep several tables, and add two that come from independent samples.
#'
#' The templates fill the boxes with the definitions of the Arizona attainment tables.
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
#' @param design Design for `data`, such as [design_acs()]. If it is not given, the app looks for the ACS or CPS weights.
#' @param launch.browser,port Passed to [shiny::runApp()].
#' @return Nothing. The function runs until the app is closed.
#' @examples
#' if (interactive()) {
#'   # Start with an empty app and load files in it
#'   report_survey_estimation()
#'
#'   # Start with data that are already in R, here the made-up example
#'   report_survey_estimation(acs_example)
#' }
#' @export
report_survey_estimation <- function(data = NULL, design = NULL, launch.browser = interactive(), port = NULL) {
  if (!is.null(data)) {
    if (!is.data.frame(data)) stop("`data` must be a data frame.", call. = FALSE)
    if (is.null(attr(data, "stm_recipe")$source)) {
      name <- paste(deparse(substitute(data)), collapse = " ")
      attr(data, "stm_recipe") <- list(
        source = name, mutate = attr(data, "stm_recipe")$mutate,
        note = paste0("# `", name, "` was already in R when the app was opened. Add the steps that make it here.")
      )
    }
  }
  shiny::runApp(make_app(data, design), launch.browser = launch.browser, port = port)
}

make_app <- function(data = NULL, design = NULL) {
  shiny::shinyApp(
    ui = app_ui(),
    server = function(input, output, session) app_server(input, output, session, data, design),
    # Microdata files are large
    options = list(), onStart = function() {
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
  "Total of a variable" = "total",
  "Median" = "median",
  "Other quantile" = "quantile",
  "Ratio of two variables" = "ratio"
)

show_choices <- c(
  "Estimate (SE)" = "both", "Estimate" = "estimate", "Standard error" = "se",
  "Relative standard error" = "rse", "90% margin of error" = "moe",
  "N (unweighted records)" = "N", "Weighted N" = "weighted_N"
)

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
          "ACS PUMS person files from Census (.csv)" = "acs",
          "CPS basic monthly files from IPUMS (fixed-width)" = "cps",
          "Another survey (.csv, .rds, .sav, .dta, .xlsx)" = "other",
          "Example: made-up ACS data" = "example_acs",
          "Example: made-up CPS data" = "example_cps"
        )),
        shiny::conditionalPanel(
          "input.source == 'acs' || input.source == 'cps' || input.source == 'other'",
          shiny::textAreaInput("paths", "Path of the file on this computer", rows = 3, width = "100%",
                               placeholder = "One path per line. Several ACS years can be loaded together."),
          shiny::fileInput("upload", "Or choose the file", multiple = TRUE, width = "100%")
        ),
        shiny::conditionalPanel(
          "input.source == 'cps'",
          shiny::numericInput("state", "State FIPS code to keep (empty for all)", 4, 1, 99, 1),
          shiny::textInput("ddi", "Path of the DDI file (.xml)", width = "100%",
                           placeholder = "Not needed for the two Arizona attainment extracts")
        ),
        shiny::actionButton("load", "Load data", class = "btn-primary")
      ),
      shiny::uiOutput("data_summary"),
      bslib::card(
        bslib::card_header("Weights and standard errors"),
        shiny::selectInput("design", NULL, width = "100%", choices = c(
          "ACS PUMS: 80 replicate weights" = "acs",
          "CPS basic monthly: BLS generalized variance function" = "gvf",
          "CPS March supplement (ASEC): 160 replicate weights" = "asec",
          "Other replicate weights" = "replicate",
          "Strata and clusters, or a weight only" = "taylor"
        )),
        shiny::conditionalPanel("input.design == 'replicate'", bslib::layout_columns(
          shiny::selectizeInput("rep_weight", "Weight", NULL),
          shiny::textInput("rep_pattern", "Replicate weight names (pattern)", "REPWT[0-9]+"),
          shiny::selectInput("rep_type", "Method", c("successive-difference", "JK1", "BRR", "Fay", "bootstrap", "other")),
          shiny::numericInput("rep_extra", "Fay coefficient, or scale for other", NA)
        )),
        shiny::conditionalPanel("input.design == 'taylor'", bslib::layout_columns(
          shiny::selectizeInput("tay_weight", "Weight", NULL),
          shiny::selectizeInput("tay_strata", "Strata", NULL),
          shiny::selectizeInput("tay_psu", "Primary sampling unit", NULL)
        )),
        shiny::selectizeInput("year_var", "Survey year variable", NULL)
      ),
      bslib::card(bslib::card_header("Variables in the data"), DT::DTOutput("variables", fill = FALSE))
    )),

    bslib::nav_panel("2. Table", value = "table", bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 520, open = "always",
        shiny::selectInput("template", "Start from a template", width = "100%", choices = c(
          "Choose a template, or fill in the boxes" = "",
          stats::setNames(names(table_templates()), vapply(table_templates(), `[[`, "", "label"))
        )),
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
            code_box("row_code", "Mutate statements that define row variables", 5,
                     "Region = case_when(\n  PUMA < 200 ~ \"Maricopa\",\n  TRUE ~ \"Elsewhere\"\n)"),
            shiny::selectizeInput("rows", "Row variables to use", NULL, multiple = TRUE, width = "100%"),
            shiny::textInput("row_total", "Label of the total row (empty for none)", "Total", width = "100%")
          ),
          bslib::accordion_panel(
            "Columns",
            code_box("col_code", "Mutate statements that define column variables", 7,
                     "AgeGroup = if_else(AGEP < 45, \"25 to 44\", \"45 to 64\")"),
            shiny::selectizeInput("cols", "Column variables to use", NULL, multiple = TRUE, width = "100%"),
            shiny::textInput("col_total", "Label of the total column (empty for none)", "Total", width = "100%")
          ),
          bslib::accordion_panel(
            "What to estimate",
            shiny::selectInput("statistic", "Statistic", statistic_choices, width = "100%"),
            code_box("stat_code", "Mutate statements that define analysis variables", 3,
                     "Degree = as.numeric(SCHL >= 20)"),
            shiny::conditionalPanel(
              "input.statistic != 'count'",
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
            code_box("filter", "Include only records where", 2, "AGEP >= 25 & AGEP <= 64"),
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

    bslib::nav_panel("3. Saved tables", value = "saved", bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 400, open = "always",
        shiny::h6("Add two saved tables"),
        shiny::p(class = "small text-muted",
                 "Adds the cells that have the same year, row label and column label. The tables must come from ",
                 "independent samples. Arizona postsecondary attainment is Academic Attainment (ACS) plus ",
                 "certificate and no degree (CPS)."),
        shiny::selectInput("sum_a", "First table", character()),
        shiny::selectInput("sum_b", "Second table", character()),
        shiny::textInput("sum_label", "Name of the sum", "Degree or certificate", width = "100%"),
        shiny::actionButton("add", "Add the tables", class = "btn-primary")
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
  state <- shiny::reactiveValues(data = NULL, design = start_design, result = NULL, check = NULL,
                                 saved = list(), shown = NULL)

  show_error <- function(e) {
    shiny::showNotification(conditionMessage(e), type = "error", duration = 15)
    NULL
  }

  # ---- Data ----
  use_data <- function(data) {
    state$data <- data
    state$result <- NULL
    state$check <- NULL
    vars <- names(data)
    main_vars <- vars[!grepl("^(PWGTP|REPWTP?)[0-9]+$", vars)]
    none <- c("None" = "")

    found <- if ("PWGTP80" %in% vars) "acs" else if ("REPWTP160" %in% vars) "asec" else if (all(c("WTFINL", "MONTH") %in% vars)) "gvf" else "taylor"
    if (is.null(start_design)) shiny::updateSelectInput(session, "design", selected = found)
    for (id in c("rep_weight", "tay_weight")) shiny::updateSelectizeInput(session, id, choices = vars, server = TRUE)
    for (id in c("tay_strata", "tay_psu")) shiny::updateSelectizeInput(session, id, choices = c(none, main_vars))
    year <- utils::head(vars[tolower(vars) == "year"], 1)
    shiny::updateSelectizeInput(session, "year_var", choices = c("None (one sample)" = "", main_vars),
                                selected = if (length(year)) year else "")
    update_choices()
  }

  shiny::observeEvent(input$load, {
    data <- tryCatch(shiny::withProgress(message = "Reading the data", value = 0.5, {
      uploaded <- is.null(input$paths) || !nzchar(trimws(input$paths))
      files <- if (uploaded) input$upload$datapath else strsplit(input$paths, "\n")[[1]]
      text_or_null <- function(x) if (is.null(x) || !nzchar(trimws(x))) NULL else x
      x <- switch(input$source,
        example_acs = surveytablemaker::acs_example,
        example_cps = surveytablemaker::cps_example,
        acs   = read_acs_pums(files),
        cps   = read_cps_ipums(files, ddi = text_or_null(input$ddi),
                               state = if (isTRUE(is.finite(input$state))) input$state),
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
    if (!is.null(data)) use_data(data)
  })

  shiny::observeEvent(TRUE, if (!is.null(start_data)) use_data(start_data), once = TRUE)

  output$data_summary <- shiny::renderUI({
    if (is.null(state$data)) {
      return(bslib::card(shiny::p("Choose the kind of data and press ", shiny::strong("Load data"), ".")))
    }
    d <- state$data
    by_year <- if (isTruthy_var(input$year_var, d)) table(d[[input$year_var]]) else NULL
    bslib::card(
      shiny::p(shiny::strong(format(nrow(d), big.mark = ",")), " records and ",
               shiny::strong(ncol(d)), " variables are loaded.",
               if (!is.null(by_year) && length(by_year) <= 30) {
                 paste0(" Records by year: ", paste0(names(by_year), " ", format(as.vector(by_year), big.mark = ",", trim = TRUE),
                                                     collapse = "; "), ".")
               }),
      shiny::p(shiny::actionButton("go_table", "Go to step 2: make a table", class = "btn-primary btn-sm"))
    )
  })
  shiny::observeEvent(input$go_table, bslib::nav_select("page", "table"))

  output$variables <- DT::renderDT({
    shiny::req(state$data)
    d <- state$data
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
    blank <- function(x) if (is.null(x) || !nzchar(x)) NULL else x
    extra <- if (isTRUE(is.finite(input$rep_extra))) input$rep_extra
    switch(input$design,
      acs = design_acs(),
      asec = design_asec(),
      gvf = design_cps_gvf(),
      replicate = design_replicate(input$rep_weight, input$rep_pattern, input$rep_type,
                                   scale = if (input$rep_type == "other") extra,
                                   rho = if (input$rep_type == "Fay") extra),
      taylor = design_taylor(input$tay_weight, blank(input$tay_strata), blank(input$tay_psu))
    )
  })

  # ---- Table: the variables the statements define become choices as they are typed ----
  defined <- function(code) {
    tryCatch(names(parse_mutate(code %||% "")), error = function(e) character())
  }
  code <- shiny::debounce(shiny::reactive(list(row = input$row_code, col = input$col_code, stat = input$stat_code)), 600)
  last_defined <- list(row = character(), col = character(), stat = character())
  pending <- NULL           # selections a template asks for

  update_choices <- function() {
    in_data <- names(state$data)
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
      if (!is.null(pending[[box]])) selected <- intersect(pending[[box]], choices)
      shiny::updateSelectizeInput(session, ids[[box]], choices = choices, selected = selected)
    }
    shiny::updateSelectizeInput(session, "denominator", choices = unique(c(now$stat, in_data)),
                                selected = input$denominator)
    last_defined <<- now
    pending <<- NULL
  }
  shiny::observeEvent(code(), if (!is.null(state$data)) update_choices())

  shiny::observeEvent(input$template, {
    t <- table_templates()[[input$template]]
    if (is.null(t)) return()
    pending <<- list(row = t$rows_use, col = setdiff(defined(t$cols), character()), stat = t$stat_use)
    shiny::updateTextAreaInput(session, "row_code", value = t$rows)
    shiny::updateTextAreaInput(session, "col_code", value = t$cols)
    shiny::updateTextAreaInput(session, "stat_code", value = t$stat)
    shiny::updateTextAreaInput(session, "filter", value = t$filter)
    shiny::updateTextInput(session, "row_total", value = t$row_total)
    shiny::updateTextInput(session, "col_total", value = "Total")
    shiny::updateTextInput(session, "title", value = t$title)
    shiny::updateSelectInput(session, "statistic", selected = "mean")
  }, ignoreInit = TRUE)

  shiny::observe({
    d <- state$data
    years <- if (isTruthy_var(input$year_var, d)) sort(unique(d[[input$year_var]])) else character()
    shiny::updateSelectizeInput(session, "years", choices = as.character(years), selected = character())
  })

  # All statements, in the order rows, columns, analysis variables
  statements <- function() {
    c(parse_mutate(input$row_code %||% ""), parse_mutate(input$col_code %||% ""), parse_mutate(input$stat_code %||% ""))
  }
  chosen_filter <- function() {
    parts <- c(
      if (has_code(input$filter %||% "")) input$filter,
      if (length(input$years) > 0) paste0(input$year_var, " %in% ", code_value(as.numeric(input$years)))
    )
    if (length(parts) == 0) return(NULL)
    if (length(parts) == 1) parts else paste0("(", trimws(parts[1]), ") & ", parts[2])
  }
  blank_to_null <- function(x) if (is.null(x) || !nzchar(trimws(x))) NULL else trimws(x)

  shiny::observeEvent(input$run, {
    if (is.null(state$data)) {
      shiny::showNotification("Load data in step 1 first.", type = "warning")
      return()
    }
    result <- tryCatch(shiny::withProgress(message = "Estimating", value = 0, {
      if (input$statistic != "count" && length(input$variable) == 0) {
        stop("Choose what to estimate the statistic from.", call. = FALSE)
      }
      data <- apply_mutate(state$data, statements())
      estimate_table(
        data, rows = input$rows, cols = input$cols, statistic = input$statistic,
        variable = input$variable, denominator = if (input$statistic == "ratio") input$denominator,
        design = design(), filter = chosen_filter(), year = blank_to_null(input$year_var),
        row_total = blank_to_null(input$row_total), col_total = blank_to_null(input$col_total),
        prob = if (input$statistic == "quantile") input$prob else 0.5,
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
    if (is.null(state$data)) {
      shiny::showNotification("Load data in step 1 first.", type = "warning")
      return()
    }
    state$check <- tryCatch(shiny::withProgress(message = "Creating the variables", value = 0.5, {
      made <- statements()
      data <- apply_mutate(state$data, made)
      keep <- filter_rows(data, chosen_filter() %||% "")
      year <- if (isTruthy_var(input$year_var, data)) data[[input$year_var]] else rep("All", nrow(data))
      list(
        kept = sum(keep), total = nrow(data),
        tables = lapply(stats::setNames(names(made), names(made)), function(v) variable_counts(data[[v]][keep], year[keep]))
      )
    }), error = show_error)
    if (!is.null(state$check)) bslib::nav_select("result_tab", "Check variables")
  })

  output$check_view <- shiny::renderUI({
    if (is.null(state$check)) {
      return(shiny::p("Press ", shiny::strong("Check variables"), " to see how many records fall in each group you defined."))
    }
    shiny::tagList(
      shiny::p(format(state$check$kept, big.mark = ","), " of ", format(state$check$total, big.mark = ","),
               " records meet the condition. The tables show N (unweighted records)."),
      lapply(names(state$check$tables), function(v) shiny::tagList(shiny::h6(v), html_grid(state$check$tables[[v]])))
    )
  })

  # ---- Results. The same view is used for a new table and for a saved one. ----
  result_view("main", shiny::reactive(state$result), input, output, session,
              on_save = function(name, x) {
                state$saved[[name]] <- x
                shiny::showNotification(paste0("Saved as \"", name, "\". See step 3."), type = "message")
              })
  output$table_view <- shiny::renderUI({
    if (is.null(state$result)) {
      return(shiny::p("Define the rows, the columns and what to estimate, then press ", shiny::strong("Make table"), "."))
    }
    result_ui("main", state$result, save = TRUE)
  })
  output$cells <- DT::renderDT({
    shiny::req(state$result)
    x <- as.data.frame(state$result)
    numbers <- intersect(c("estimate", "se", "rse", "moe"), names(x))
    DT::formatRound(
      DT::datatable(x, rownames = FALSE, filter = "top", selection = "none",
                    options = list(pageLength = 25, scrollX = TRUE, dom = "tip")),
      numbers, 4
    )
  })
  output$script <- shiny::renderText({
    if (is.null(state$result)) return("# Make a table to see the script that reproduces it.")
    paste(table_script(state$result), collapse = "\n")
  })

  # ---- Saved tables ----
  shiny::observe({
    tables <- names(state$saved)
    kept <- intersect(shiny::isolate(input$sum_a), tables)
    shiny::updateSelectInput(session, "sum_a", choices = tables, selected = if (length(kept)) kept else tables[1])
    shiny::updateSelectInput(session, "sum_b", choices = tables, selected = utils::tail(tables, 1))
  })
  output$saved_view <- shiny::renderUI({
    if (length(state$saved) == 0) {
      return(shiny::p("No tables are saved yet. Make a table in step 2, give it a name and press ",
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
      if (length(state$saved) < 2) stop("Save two tables in step 2 first.", call. = FALSE)
      if (input$sum_a == input$sum_b) stop("Choose two different tables.", call. = FALSE)
      name <- blank_to_null(input$sum_label) %||% "Sum"
      sum <- add_estimates(state$saved[[input$sum_a]], state$saved[[input$sum_b]], label = name)
      attr(sum, "title") <- name
      sum
    }, error = show_error)
    if (!is.null(x)) {
      state$saved[[attr(x, "title")]] <- x
      state$shown <- attr(x, "title")
    }
  })

  # For tests
  shiny::exportTestValues(result = as.data.frame(state$result), saved = names(state$saved))
}

isTruthy_var <- function(name, data) !is.null(data) && !is.null(name) && nzchar(name) && name %in% names(data)

# N by value and year for one variable
variable_counts <- function(v, year) {
  if (is.numeric(v) && length(unique(v)) > 15) {
    s <- tapply(v, year, function(x) c(sum(!is.na(x)), sum(is.na(x)), range(x, na.rm = TRUE), mean(x, na.rm = TRUE)))
    m <- do.call(cbind, s)
    return(data.frame(value = c("records with a value", "missing", "smallest", "largest", "mean (unweighted)"),
                      signif(m, 5), check.names = FALSE))
  }
  m <- table(addNA(factor(v), ifany = TRUE), year)
  rows <- rownames(m)
  rows[is.na(rows)] <- "(missing)"
  data.frame(value = rows, unclass(m), check.names = FALSE, row.names = NULL)
}

# ---- A view of one result: controls, table, and buttons ------------------------------------

result_ui <- function(id, x, save) {
  key <- function(name) paste0(id, "_", name)
  years <- unique(x$year)
  variables <- unique(x$variable)
  choices <- show_choices
  if (all(is.na(x$weighted_N))) choices <- choices[choices != "weighted_N"]
  base <- gsub("[^A-Za-z0-9]+", "_", attr(x, "title") %||% "survey_table")
  base <- sub("_+$", "", substr(base, 1, 40))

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
                    if (!is.null(attr(x, "filter"))) paste0("Records included: ", attr(x, "filter"), ". "),
                    "No cells are hidden. * = relative standard error of 0.25 or more, proportion of 2% or less or 98% or more, ",
                    "standard error of zero, or fewer than 30 records.")),
    shiny::hr(),
    bslib::layout_columns(
      col_widths = c(6, 6),
      shiny::div(
        shiny::h6("Save to this computer"),
        shiny::textInput(key("folder"), "Folder", getwd(), width = "100%"),
        shiny::textInput(key("file"), "File name", base, width = "100%"),
        shiny::actionButton(key("write"), "Save Excel file and R script", class = "btn-primary")
      ),
      shiny::div(
        shiny::h6("Or download"),
        shiny::downloadButton(key("xlsx"), "Excel file", class = "btn-sm"),
        shiny::downloadButton(key("r"), "R script", class = "btn-sm"),
        if (save) shiny::tagList(
          shiny::h6("Keep this table for step 3", class = "mt-4"),
          shiny::textInput(key("name"), "Name", attr(x, "title") %||% "Table", width = "100%"),
          shiny::actionButton(key("keep"), "Keep this table")
        )
      )
    )
  )
}

result_view <- function(id, result, input, output, session, on_save = NULL) {
  key <- function(name) paste0(id, "_", name)
  file_base <- function() {
    name <- input[[key("file")]]
    if (is.null(name) || !nzchar(trimws(name))) "survey_table" else sub("\\.(xlsx|R)$", "", trimws(name))
  }

  output[[key("grid")]] <- shiny::renderUI({
    x <- result()
    shiny::req(x, input[[key("show")]])
    year <- if (all(is.na(x$year))) NA else as.numeric(input[[key("year")]] %||% max(x$year))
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
  number <- function(v, digits) {
    text <- if (percent) paste0(formatC(100 * v, digits = 1, format = "f"), "%") else {
      formatC(v, digits = digits, format = "f", big.mark = ",")
    }
    ifelse(is.na(v), "NA", text)
  }
  digits <- if (max(abs(x$estimate), na.rm = TRUE) >= 100) 0 else 2
  text <- switch(show,
    both       = paste0(number(x$estimate, digits), " (", sub("%", "", number(x$se, digits)), ")"),
    estimate   = number(x$estimate, digits),
    se         = number(x$se, digits),
    moe        = number(x$moe, digits),
    rse        = ifelse(is.na(x$rse), "NA", formatC(x$rse, digits = 3, format = "f")),
    N          = formatC(x$N, format = "d", big.mark = ","),
    weighted_N = formatC(x$weighted_N, format = "f", digits = 0, big.mark = ",")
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

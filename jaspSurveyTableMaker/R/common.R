# Helpers shared by the analyses of the module. The work is done by the surveytablemaker package; these
# functions turn JASP's options into its arguments and its results into JASP tables.

# Options that change the data, the design, or both. Results depend on them.
.stmDataOptions <- c("dataSource", "filePath", "fileKind", "ddiPath", "cpsStates", "createVariables", "keepRecords",
                     "keepVariables", "savePrepared", "preparedPath")
.stmDesignOptions <- c("design", "weight", "strata", "clusters", "fpc", "nest", "lonelyPsu", "repWeights", "repType",
                       "repScale", "repRho", "repMse", "yearVariable")

`%||%` <- function(a, b) if (is.null(a)) b else a

# Names typed in a text field, separated by commas or semicolons; NULL when there are none
.stmNames <- function(x) {
  x <- trimws(unlist(strsplit(paste(x %||% "", collapse = ","), "[,;]")))
  x <- x[nzchar(x)]
  if (length(x) == 0) NULL else x
}

# Text typed in a field, or NULL when it is empty
.stmBlank <- function(x) {
  x <- trimws(paste(x %||% "", collapse = "\n"))
  if (nzchar(x)) x else NULL
}

.stmNumber <- function(x) {
  x <- suppressWarnings(as.numeric(.stmBlank(x)))
  if (length(x) == 1 && !is.na(x)) x else NULL
}

# JASP gives confidence levels as a fraction; accept a percentage too
.stmConfLevel <- function(x) {
  x <- as.numeric(x %||% 0.95)
  if (x > 1) x / 100 else x
}

# ---- Data ---------------------------------------------------------------------------------

.stmReady <- function(options) {
  !identical(options$dataSource, "file") || !is.null(.stmBlank(options$filePath))
}

.stmReadData <- function(options) {
  path <- .stmBlank(options$filePath)
  if (identical(options$dataSource, "file")) {
    if (is.null(path)) .quitAnalysis(gettext("Type the path of the data file."))
    files <- .stmNames(path)
    data <- switch(options$fileKind %||% "other",
      acs = surveytablemaker::read_acs_pums(files),
      cps = surveytablemaker::read_cps_ipums(files[1], ddi = .stmBlank(options$ddiPath),
                                             state = as.numeric(.stmNames(options$cpsStates))),
      surveytablemaker::read_survey_file(files[1])
    )
    return(data)
  }

  data <- readDataSetToEnd(all.columns = TRUE)
  if (is.null(data) || ncol(data) == 0 || nrow(data) == 0) {
    .quitAnalysis(gettext("There are no data. Open a data file in JASP, or choose 'A file on this computer' under Data."))
  }
  data <- .stmFromJasp(data)
  if (is.null(path)) {
    code <- "read_survey_file(\"path/to/the/data/file.csv\")"
    note <- "# The data were open in JASP. Type the path of their file here."
  } else {
    code <- paste0("read_survey_file(", deparse(path), ")")
    note <- "# The data that were open in JASP. If JASP filtered them, add that filter under \"Keep records\"."
  }
  surveytablemaker::set_data_source(data, code, note)
}

# Columns as a data file would give them: original names, numbers as numbers, text as text
.stmFromJasp <- function(data) {
  names(data) <- decodeColNames(names(data))
  for (v in names(data)) {
    x <- data[[v]]
    if (is.factor(x)) {
      labels <- levels(x)
      numbers <- suppressWarnings(as.numeric(labels))
      data[[v]] <- if (!anyNA(numbers)) numbers[as.integer(x)] else as.character(x)
    }
  }
  data
}

# Read the data, create the variables and keep the records asked for
.stmPrepare <- function(options) {
  data <- .stmReadData(options)
  data <- surveytablemaker::apply_mutate(data, options$createVariables %||% "")
  data <- surveytablemaker::apply_subset(data, filter = options$keepRecords %||% "",
                                         select = .stmNames(options$keepVariables))
  if (isTRUE(options$savePrepared)) {
    path <- .stmBlank(options$preparedPath)
    if (is.null(path)) .quitAnalysis(gettext("Type the path of the CSV file for the prepared data."))
    surveytablemaker::write_survey_file(data, path, overwrite = TRUE)
  }
  data
}

.stmDesign <- function(options) {
  switch(options$design %||% "taylor",
    acs = surveytablemaker::design_acs(),
    asec = surveytablemaker::design_asec(),
    replicate = surveytablemaker::design_replicate(
      .stmBlank(options$weight) %||% .quitAnalysis(gettext("Type the name of the weight variable.")),
      .stmBlank(options$repWeights) %||% .quitAnalysis(gettext("Type the names of the replicate weights.")),
      type = options$repType %||% "successive-difference", scale = .stmNumber(options$repScale),
      rho = .stmNumber(options$repRho), mse = !isFALSE(options$repMse)
    ),
    surveytablemaker::design_taylor(
      .stmBlank(options$weight), strata = .stmNames(options$strata), psu = .stmNames(options$clusters),
      fpc = .stmNames(options$fpc), nest = !isFALSE(options$nest),
      lonely_psu = if (!identical(options$lonelyPsu, "fail")) .stmBlank(options$lonelyPsu)
    )
  )
}

# Run code and turn its errors into a message for the user
.stmTry <- function(code) {
  tryCatch(code, error = function(e) {
    if (inherits(e, "validationError")) stop(e)
    .quitAnalysis(conditionMessage(e))
  })
}

# ---- The Apply and Run buttons ----------------------------------------------------------------
# JASP runs an analysis again whenever an option changes. Each button flips a hidden check box (applyNow, runNow);
# the work is done only when its box has changed since the last time, so typing in a box does nothing until the
# button is pressed. What the button made is kept, with the settings it used, until it is pressed again.

# The work of a button, done when it was pressed; otherwise what it made the last time (NULL before the first time).
# Gives a list: result, error (the message when the work failed), settings (the options used), and fresh (TRUE when
# the work was just done).
.stmOnPress <- function(jaspResults, key, options, button, settings, work) {
  last <- if (!is.null(jaspResults[[key]])) jaspResults[[key]]$object
  pressed <- isTRUE(options[[button]])
  if (is.null(last) && !pressed) return(NULL)                            # never pressed
  if (!is.null(last) && identical(last$pressed, pressed)) return(c(last, fresh = FALSE))
  now <- list(pressed = pressed, settings = options[settings], result = NULL, error = NULL)
  out <- tryCatch(work(), error = function(e) e)
  if (inherits(out, "error")) now$error <- conditionMessage(out) else now$result <- out
  jaspResults[[key]] <- createJaspState(now)                             # no dependencies: kept until the next press
  c(now, fresh = TRUE)
}

# TRUE when the options have changed since the button was pressed
.stmChanged <- function(done, options, settings) {
  !is.null(done) && !identical(done$settings, options[settings])
}

# A note at the top: what to do first, the error of the last press, or that the settings have changed
.stmStatus <- function(jaspResults, done, options, settings, title, intro) {
  if (is.null(done)) {
    html <- createJaspHtml(text = intro, title = title)
    html$dependOn("runNow")
  } else if (!is.null(done$error)) {
    html <- createJaspTable(title = title)
    html$setError(done$error)
    html$dependOn("runNow")
  } else if (.stmChanged(done, options, settings)) {
    html <- createJaspHtml(text = gettext("The settings have changed since the results below were made. Press <b>Run</b> to make them again."),
                           elementType = "p")
    html$dependOn(c("runNow", settings))
  } else {
    return()
  }
  html$position <- 0
  jaspResults[["status"]] <- html
}

# Apply: prepare the data and show what came out, without estimating anything
.stmApply <- function(jaspResults, options) {
  done <- .stmOnPress(jaspResults, "stateApply", options, "applyNow", c(.stmDataOptions, "yearVariable"), function() {
    data <- .stmTry(.stmPrepare(options))
    made <- intersect(names(.stmTry(surveytablemaker::parse_mutate(options$createVariables %||% ""))), names(data))
    year <- .stmBlank(options$yearVariable)
    counts <- if (length(made) > 0) {
      .stmTry(surveytablemaker::check_variables(data, made, by = if (!is.null(year) && year %in% names(data)) year))
    }
    shown <- utils::head(c(made, setdiff(names(data), made)), 15)
    list(records = nrow(data), variables = names(data), made = made, counts = counts,
         first = as.data.frame(utils::head(data[, shown, drop = FALSE], 10)))
  })
  if (is.null(done)) return()

  container <- createJaspContainer(title = gettext("Prepared data"))
  container$dependOn(c("applyNow", .stmDataOptions, "yearVariable"))
  container$position <- 3
  jaspResults[["prepared"]] <- container
  if (!is.null(done$error)) {
    table <- createJaspTable(title = gettext("The data could not be prepared"))
    table$setError(done$error)
    container[["error"]] <- table
    return()
  }
  p <- done$result
  container[["summary"]] <- createJaspHtml(text = paste0(
    gettextf("%1$s records and %2$s variables.", format(p$records, big.mark = ","), length(p$variables)), " ",
    if (length(p$made) > 0) gettextf("New variables: %s.", paste(p$made, collapse = ", ")) else
      gettext("No new variables were made.")
  ), elementType = "p")
  first <- .stmDataTable(p$first, gettext("The first 10 records"))
  if (length(p$variables) > ncol(p$first)) {
    first$addFootnote(gettextf("Shows the first %1$s of %2$s variables, new variables first.", ncol(p$first),
                               length(p$variables)))
  }
  container[["first"]] <- first
  for (v in names(p$counts)) {
    container[[paste0("count_", v)]] <- .stmDataTable(p$counts[[v]], gettextf("Counts of %s (unweighted records)", v))
  }
}

# ---- Output --------------------------------------------------------------------------------

.stmEscape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}

# Code or printed output as preformatted text
.stmPre <- function(lines, title, dependencies) {
  html <- createJaspHtml(text = paste0("<pre>", .stmEscape(paste(lines, collapse = "\n")), "</pre>"),
                         elementType = "div", maxWidth = "40cm", title = title)
  html$dependOn(dependencies)
  html
}

.stmScriptHtml <- function(jaspResults, result, position) {
  if (is.null(result)) return()
  html <- .stmPre(surveytablemaker::table_script(result), gettext("R script that makes these results again"),
                  c("runNow", "showScript"))
  html$position <- position
  jaspResults[["script"]] <- html
}

# Saves the files when Run was just pressed; the note stays until the next press
.stmSave <- function(jaspResults, options, done, position) {
  result <- done$result
  if (!isTRUE(done$fresh) || !isTRUE(options$saveResults) || is.null(result)) return()
  note <- tryCatch({
    folder <- .stmBlank(options$saveFolder) %||% .stmDocuments()
    if (!dir.exists(folder)) stop(gettextf("This folder does not exist: %s", folder))
    name <- sub("\\.(xlsx|R)$", "", .stmBlank(options$saveName) %||% "survey_results")
    files <- surveytablemaker::write_estimates(result, file.path(folder, paste0(name, ".xlsx")), overwrite = TRUE,
                                               title = attr(result, "title"))
    gettextf("Saved %s.", paste(files, collapse = gettext(" and ")))
  }, error = function(e) gettextf("The files were not saved: %s", conditionMessage(e)))
  html <- createJaspHtml(text = .stmEscape(note), title = gettext("Files"))
  html$dependOn("runNow")
  html$position <- position
  jaspResults[["saved"]] <- html
}

# A data frame as a JASP table: text columns as text, whole numbers as integers
.stmDataTable <- function(df, title, formats = list()) {
  table <- createJaspTable(title = title)
  for (v in names(df)) {
    x <- df[[v]]
    if (is.numeric(x) && !is.null(formats[[v]])) {
      table$addColumnInfo(name = v, title = v, type = "number", format = formats[[v]])
    } else if (is.numeric(x) && all(x == round(x), na.rm = TRUE) && !grepl("estimate|se$|ci_|weighted", v)) {
      table$addColumnInfo(name = v, title = v, type = "integer")
    } else if (is.numeric(x)) {
      table$addColumnInfo(name = v, title = v, type = "number")
    } else {
      table$addColumnInfo(name = v, title = v, type = "string")
      df[[v]] <- ifelse(is.na(x), "", as.character(x))
    }
  }
  table$setData(df)
  table
}

# The user's Documents folder, or the home folder if there is none
.stmDocuments <- function() {
  home <- if (.Platform$OS.type == "windows") Sys.getenv("USERPROFILE", path.expand("~")) else path.expand("~")
  docs <- file.path(home, "Documents")
  normalizePath(if (dir.exists(docs)) docs else home, winslash = "/", mustWork = FALSE)
}

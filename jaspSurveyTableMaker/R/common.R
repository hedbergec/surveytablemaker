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

.stmScriptHtml <- function(jaspResults, result, dependencies, position) {
  if (is.null(result)) return()
  html <- .stmPre(surveytablemaker::table_script(result), gettext("R script that makes these results again"),
                  dependencies)
  html$position <- position
  jaspResults[["script"]] <- html
}

.stmSave <- function(jaspResults, options, result, dependencies, position) {
  if (!isTRUE(options$saveResults) || is.null(result)) return()
  note <- tryCatch({
    folder <- .stmBlank(options$saveFolder) %||% .stmDocuments()
    if (!dir.exists(folder)) stop(gettextf("This folder does not exist: %s", folder))
    name <- sub("\\.(xlsx|R)$", "", .stmBlank(options$saveName) %||% "survey_results")
    files <- surveytablemaker::write_estimates(result, file.path(folder, paste0(name, ".xlsx")), overwrite = TRUE,
                                               title = attr(result, "title"))
    gettextf("Saved %s.", paste(files, collapse = gettext(" and ")))
  }, error = function(e) gettextf("The files were not saved: %s", conditionMessage(e)))
  html <- createJaspHtml(text = .stmEscape(note), title = gettext("Files"))
  html$dependOn(c(dependencies, "saveResults", "saveFolder", "saveName"))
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

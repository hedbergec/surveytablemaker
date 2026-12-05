#' Read survey microdata files
#'
#' * `read_acs_pums()` reads American Community Survey PUMS person files as downloaded from the Census Bureau, for
#'   any state, and stacks them if there are several. It adds `YEAR` from the first four digits of `SERIALNO`,
#'   names the state variable `STATE` in every year (it was `ST` before 2023), and drops the
#'   allocation flags to save memory.
#' * `read_cps_ipums()` reads a fixed-width IPUMS-CPS extract, applies implied decimals, keeps one
#'   state if asked, and drops March supplement records, which have no basic weight (`WTFINL`).
#' * `read_survey_file()` reads a `.csv`, `.rds`, `.sav`, `.dta` or `.xlsx` file.
#'
#' Each function records how the data were read, so that [save_script()] can write it into a script.
#'
#' @section Column positions in IPUMS extracts:
#' The positions are different in every extract. Give the DDI file (`.xml`) that comes with the
#' extract, which needs the 'ipumsr' package, or a layout table with `name`, `start`, `end` and
#' `decimals`. If you give neither, the length of the first record is compared with the two layouts in
#' [cps_layouts], which were used for the Arizona attainment tables. The values are checked after reading, and
#' the function stops if they cannot be years, months and states.
#'
#' @param files,file Paths of the files to read.
#' @param keep_flags `TRUE` to keep the ACS allocation flags (`FAGEP`, `FSCHLP` and so on).
#' @param layout A data frame, or the path of a `.csv` file, with columns `name`, `start`, `end` and `decimals`.
#' @param ddi Path of the IPUMS DDI file (`.xml`).
#' @param state State FIPS code to keep, such as 4 for Arizona. `NULL` keeps every state.
#' @param keep_asec `TRUE` to keep March supplement records.
#' @return A data frame.
#' @examples
#' # Write the made-up example data to a file, then read it as if it came from Census
#' file <- tempfile(fileext = ".csv")
#' write.csv(acs_example[, setdiff(names(acs_example), "YEAR")], file, row.names = FALSE)
#' acs <- read_acs_pums(file)
#' table(acs$YEAR)
#'
#' # A tiny fixed-width file with its own layout
#' file <- tempfile(fileext = ".dat")
#' writeLines(c("202401040000012345000", "202402040000054321000"), file)
#' layout <- data.frame(
#'   name     = c("YEAR", "MONTH", "STATEFIP", "WTFINL"),
#'   start    = c(1, 5, 7, 9),
#'   end      = c(4, 6, 8, 21),
#'   decimals = c(0, 0, 0, 4)
#' )
#' read_cps_ipums(file, layout = layout)
#' @export
read_acs_pums <- function(files, keep_flags = FALSE) {
  files <- check_files(files)
  parts <- lapply(files, function(f) {
    # fread() warns when a file has no SERIALNO, which is checked next
    x <- suppressWarnings(data.table::fread(
      f, colClasses = list(character = "SERIALNO"), na.strings = "", data.table = FALSE, showProgress = FALSE
    ))
    if (!all(c("SERIALNO", "PWGTP") %in% names(x))) {
      stop(basename(f), " is not an ACS PUMS person file: it has no SERIALNO or PWGTP. ",
           "Person files are named psam_p with the state code.", call. = FALSE)
    }
    if ("ST" %in% names(x) && !("STATE" %in% names(x))) names(x)[names(x) == "ST"] <- "STATE"
    if (!keep_flags) {
      # Flags are F + a variable name + P or C. FOD1P and FOD2P (field of degree) are not flags.
      flags <- setdiff(grep("^F[A-Z0-9]+[PC]$", names(x), value = TRUE), c("FOD1P", "FOD2P"))
      x <- x[, setdiff(names(x), flags)]
    }
    year <- suppressWarnings(as.integer(substr(x$SERIALNO, 1, 4)))
    if (anyNA(year) || any(year < 2000)) {
      stop("The survey year could not be read from SERIALNO in ", basename(f), ".", call. = FALSE)
    }
    data.frame(YEAR = year, x, check.names = FALSE)
  })
  out <- as.data.frame(dplyr::bind_rows(same_types(parts)))
  set_source(out, code_call("read_acs_pums", list(files, keep_flags = if (keep_flags) TRUE)))
}

#' @rdname read_acs_pums
#' @export
read_cps_ipums <- function(file, layout = NULL, ddi = NULL, state = NULL, keep_asec = FALSE) {
  file <- check_files(file)
  if (length(file) != 1) stop("Give one CPS file. An IPUMS extract can hold several years.", call. = FALSE)
  layout_arg <- layout

  if (!is.null(ddi)) {
    if (!requireNamespace("ipumsr", quietly = TRUE)) {
      stop("Reading a DDI file needs the ipumsr package: install.packages(\"ipumsr\").", call. = FALSE)
    }
    ddi <- check_files(ddi)
    x <- ipumsr::read_ipums_micro(ipumsr::read_ipums_ddi(ddi), data_file = file, verbose = FALSE)
    x <- as.data.frame(lapply(x, function(v) if (is.character(v)) v else as.numeric(v)))
  } else {
    if (is.character(layout)) layout <- utils::read.csv(check_files(layout))
    if (is.null(layout)) layout <- detect_layout(file)
    if (!all(c("name", "start", "end") %in% names(layout))) {
      stop("The layout needs the columns name, start and end.", call. = FALSE)
    }
    if (is.null(layout$decimals)) layout$decimals <- 0
    x <- as.data.frame(readr::read_fwf(
      file,
      col_positions = readr::fwf_positions(layout$start, layout$end, layout$name),
      col_types = readr::cols(.default = readr::col_double()),
      na = c("", "."), progress = FALSE
    ))
    for (i in which(layout$decimals > 0)) {
      x[[layout$name[i]]] <- x[[layout$name[i]]] / 10^layout$decimals[i]
    }
  }

  check_cps_values(x)
  if (!is.null(state)) {
    if (!("STATEFIP" %in% names(x))) stop("The file has no STATEFIP, so a state cannot be selected.", call. = FALSE)
    x <- x[x$STATEFIP %in% state, , drop = FALSE]
    if (nrow(x) == 0) stop("No records have STATEFIP ", state, ".", call. = FALSE)
  }
  if (!keep_asec && "WTFINL" %in% names(x)) x <- x[!is.na(x$WTFINL), , drop = FALSE]
  rownames(x) <- NULL
  set_source(x, code_call("read_cps_ipums", list(
    file, layout = layout_arg, ddi = ddi, state = state, keep_asec = if (keep_asec) TRUE
  )))
}

#' @rdname read_acs_pums
#' @export
read_survey_file <- function(file) {
  file <- check_files(file)
  if (length(file) != 1) stop("Give one file.", call. = FALSE)
  ext <- tolower(tools::file_ext(sub("\\.gz$", "", file)))
  needs <- c(sav = "haven", dta = "haven", xlsx = "readxl", xls = "readxl")
  if (ext %in% names(needs) && !requireNamespace(needs[[ext]], quietly = TRUE)) {
    stop("Reading .", ext, " files needs the ", needs[[ext]], " package: install.packages(\"", needs[[ext]], "\").",
         call. = FALSE)
  }
  x <- switch(ext,
    csv  = data.table::fread(file, na.strings = c("", "NA"), data.table = FALSE, showProgress = FALSE),
    rds  = readRDS(file),
    sav  = haven::zap_labels(haven::read_sav(file)),
    dta  = haven::zap_labels(haven::read_dta(file)),
    xlsx = ,
    xls  = readxl::read_excel(file, guess_max = 1e5),
    stop("Files ending in .", ext, " are not supported. Use .csv, .rds, .sav, .dta or .xlsx.", call. = FALSE)
  )
  if (!is.data.frame(x)) stop(basename(file), " does not hold a data frame.", call. = FALSE)
  set_source(as.data.frame(x), code_call("read_survey_file", list(file)))
}

# Some codes are all digits in one year and have letters in another (RAC2P from 2023). Those
# variables become text in every year.
same_types <- function(parts) {
  is_text <- lapply(parts, function(x) names(x)[vapply(x, is.character, logical(1))])
  text_vars <- unique(unlist(is_text))
  lapply(parts, function(x) {
    for (v in intersect(text_vars, names(x))) {
      if (!is.character(x[[v]])) x[[v]] <- as.character(x[[v]])
    }
    x
  })
}

check_files <- function(files) {
  files <- gsub("^[\"']|[\"']$", "", trimws(files))       # paths copied from a file manager can have quotes
  files <- path.expand(files[nzchar(files)])
  if (length(files) == 0) stop("Give at least one file.", call. = FALSE)
  missing_files <- files[!file.exists(files)]
  if (length(missing_files) > 0) {
    stop("File not found: ", paste(missing_files, collapse = ", "), call. = FALSE)
  }
  normalizePath(files, winslash = "/")
}

detect_layout <- function(file) {
  width <- nchar(readr::read_lines(file, n_max = 1))
  known <- surveytablemaker::cps_layouts
  layout <- known[known$width == width, ]
  if (nrow(layout) == 0) {
    stop("The column positions of this extract are not known (records have ", width, " characters). ",
         "Give the DDI file (.xml) that IPUMS provides with the extract, or a layout. See ?read_cps_ipums.",
         call. = FALSE)
  }
  layout
}

# Wrong column positions give impossible years, months or states
check_cps_values <- function(x) {
  inside <- function(v, values) is.null(x[[v]]) || all(x[[v]] %in% values)
  if (!inside("YEAR", 1962:2100) || !inside("MONTH", 1:12) || !inside("STATEFIP", 1:99)) {
    stop("The values read cannot be CPS years, months and states. ",
         "The column positions do not fit this extract. Give its DDI file (.xml) or its layout.", call. = FALSE)
  }
}

# How the data were read is kept with the data, for save_script()
set_source <- function(data, code) {
  attr(data, "stm_recipe") <- list(source = code, mutate = list())
  data
}

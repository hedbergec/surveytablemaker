# Installs surveytablemaker (the R package and its app) and, if you like, the Survey Tables module for JASP,
# on a Mac. Run it in R with this one line:
#   source("https://raw.githubusercontent.com/hedbergec/surveytablemaker/main/install/install_mac.R")
#
# JASP runs modules with its own copy of R, which can be a different version from yours. So the JASP module is made
# with JASP's own R, by install_in_jasp.R, as one file to install with + > Install Module in JASP. You can also paste
# that one line into JASP's R console yourself (see the README).
#
# This software is provided "as is", without warranty of any kind (MIT license).

local({
  if (getRversion() < "4.1.0") stop("Please install R 4.1 or later from https://cran.r-project.org, then run this again.")
  repos <- getOption("repos")
  if (is.null(repos) || identical(unname(repos["CRAN"]), "@CRAN@")) options(repos = c(CRAN = "https://cloud.r-project.org"))
  installer <- Sys.getenv("JASP_INSTALLER",
                          "https://raw.githubusercontent.com/hedbergec/surveytablemaker/main/install/install_in_jasp.R")

  # ---- JASP's own R ----
  find_jasp_r <- function() {
    apps <- c(Sys.getenv("JASP_APP"), "/Applications/JASP.app", path.expand("~/Applications/JASP.app"))
    for (app in apps[nzchar(apps) & dir.exists(apps)]) {
      homes <- Sys.glob(file.path(app, "Contents", "Frameworks", "R.framework", "Versions", "*", "Resources"))
      homes <- homes[!grepl("/Current/", homes)]
      if (Sys.info()[["machine"]] == "arm64" && any(grepl("arm64", homes))) homes <- homes[grepl("arm64", homes)]
      for (rhome in rev(sort(homes))) {
        r <- file.path(rhome, "bin", "R")
        if (file.exists(r)) {
          return(list(command = r, args = character(), env = c(paste0("JASP_R_HOME=", rhome), paste0("R_HOME=", rhome))))
        }
      }
    }
    NULL
  }

  # ---- What to install ----
  jasp_too <- TRUE
  if (interactive()) {
    pick <- utils::menu(c("The R package and its app",
                          "The R package, its app, and the Survey Tables module for JASP"),
                        title = "What would you like to install?")
    if (pick == 0) stop("Nothing was installed.", call. = FALSE)
    jasp_too <- pick == 2
  }
  jasp <- if (jasp_too) find_jasp_r() else NULL
  if (jasp_too && is.null(jasp)) {
    stop("JASP was not found. Install it from https://jasp-stats.org/download/ and run this again, or open JASP's ",
         "R console and paste the line in the README there.", call. = FALSE)
  }

  # ---- The R package, for your own R ----
  message("Installing the R package. This can take several minutes.")
  if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
  remotes::install_github("hedbergec/surveytablemaker", upgrade = "never", force = TRUE)
  if (!jasp_too) {
    cat("\nDone. To open the app, run:\n\n  library(surveytablemaker)\n  report_survey_estimation()\n\n")
    return(invisible(NULL))
  }

  # ---- The JASP module, with JASP's own R ----
  script <- tempfile(fileext = ".R")
  lines <- sprintf("source(%s)", deparse(installer))
  if (nzchar(Sys.getenv("JASP_MODULE_LIBRARY"))) {
    lines <- c(sprintf("Sys.setenv(JASP_MODULE_LIBRARY = %s)", deparse(Sys.getenv("JASP_MODULE_LIBRARY"))), lines)
  }
  writeLines(lines, script)
  message("Installing the JASP module with JASP's own R.")
  status <- system2(jasp$command, c(jasp$args, "--vanilla", "-s", "-f", shQuote(script)), env = jasp$env)
  if (!identical(as.integer(status), 0L)) {
    stop("The JASP module could not be installed. The messages above say why. You can also open JASP's R console ",
         "and paste the line in the README there.", call. = FALSE)
  }
  cat("\nThe R package is installed too: library(surveytablemaker); report_survey_estimation() opens the app.\n")
  invisible(TRUE)
})

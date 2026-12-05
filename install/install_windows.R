# Installs surveytablemaker (the R package and its app) and, if you like, the Survey Tables module for JASP,
# on Windows. Run it in R with this one line:
#   source("https://raw.githubusercontent.com/hedbergec/surveytablemaker/main/install/install_windows.R")
#
# This software is provided "as is", without warranty of any kind (MIT license).

local({
  if (getRversion() < "4.1.0") stop("Please install R 4.1 or later from https://cran.r-project.org, then run this again.")
  repos <- getOption("repos")
  if (is.null(repos) || identical(unname(repos["CRAN"]), "@CRAN@")) options(repos = c(CRAN = "https://cloud.r-project.org"))

  # ---- Build tools (needed only for the JASP module, which compiles jaspBase) ----
  # Rtools must match the version of R: Rtools45 for R 4.5, and so on.
  check_build_tools <- function() {
    rtools <- paste0("Rtools", R.version$major, substr(R.version$minor, 1, 1))
    if (!requireNamespace("pkgbuild", quietly = TRUE)) install.packages("pkgbuild")
    if (!pkgbuild::has_build_tools(debug = FALSE)) {
      url <- "https://cran.r-project.org/bin/windows/Rtools/"
      message("The JASP module needs ", rtools, ", which is not installed.\n",
              "Your browser will open its download page. Install ", rtools, " with its default settings, ",
              "restart R, and run this script again.")
      utils::browseURL(url)
      stop("Install ", rtools, " from ", url, " first.", call. = FALSE)
    }
  }

  # ---- What to install ----
  jasp <- TRUE
  if (interactive()) {
    pick <- utils::menu(c("The R package and its app",
                          "The R package, its app, and the Survey Tables module for JASP"),
                        title = "What would you like to install?")
    if (pick == 0) stop("Nothing was installed.", call. = FALSE)
    jasp <- pick == 2
  }
  if (jasp) check_build_tools()

  # ---- Install ----
  message("Installing. This can take several minutes.")
  if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
  remotes::install_github("hedbergec/surveytablemaker", upgrade = "never", force = TRUE)
  if (!jasp) {
    cat("\nDone. To open the app, run:\n\n  library(surveytablemaker)\n  report_survey_estimation()\n\n")
    return(invisible(NULL))
  }
  remotes::install_github("jasp-stats/jaspBase", upgrade = "never")
  remotes::install_github("hedbergec/surveytablemaker", subdir = "jaspSurveyTableMaker", upgrade = "never",
                          force = TRUE)

  folder <- normalizePath(dirname(find.package("jaspSurveyTableMaker")), winslash = "/")
  cat("\n",
      "Done. The R package is installed: library(surveytablemaker); report_survey_estimation() opens the app.\n\n",
      "To add Survey Tables to JASP:\n",
      "  1. In JASP, open the menu (three lines, top left) > Preferences > Advanced.\n",
      "  2. Tick 'Developer mode'.\n",
      "  3. Set 'Development module' to this folder:\n\n",
      "       ", folder, "\n\n",
      "     and the module name to:  jaspSurveyTableMaker\n",
      "  4. Click + (top right) > Install Developer Module.\n",
      "\nTo update later, run this script again and click the refresh button next to the module in JASP's + menu.\n",
      sep = "")
  invisible(folder)
})

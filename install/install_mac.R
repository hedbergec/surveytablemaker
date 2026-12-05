# Installs surveytablemaker (the R package and its app) and, if you like, the Survey Tables module for JASP,
# on a Mac. Run it in R with this one line:
#   source("https://raw.githubusercontent.com/hedbergec/surveytablemaker/main/install/install_mac.R")
#
# This software is provided "as is", without warranty of any kind (MIT license).

local({
  if (getRversion() < "4.1.0") stop("Please install R 4.1 or later from https://cran.r-project.org, then run this again.")
  repos <- getOption("repos")
  if (is.null(repos) || identical(unname(repos["CRAN"]), "@CRAN@")) options(repos = c(CRAN = "https://cloud.r-project.org"))

  # ---- Build tools (needed only for the JASP module, which compiles jaspBase) ----
  check_build_tools <- function() {
    found <- suppressWarnings(system("xcode-select -p", ignore.stdout = TRUE, ignore.stderr = TRUE)) == 0
    if (!found) {
      message("The JASP module needs Apple's command line tools, which are not installed.\n",
              "A window will ask to install them. Click Install, wait until it finishes, ",
              "then run this script again.")
      system("xcode-select --install")
      stop("Install the command line tools first (see the window that opened).", call. = FALSE)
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

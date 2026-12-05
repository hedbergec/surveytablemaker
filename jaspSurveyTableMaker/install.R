# Installs the Survey Tables module for JASP, and everything it needs, in one step.
# Run it in R with:
#   source("https://raw.githubusercontent.com/hedbergec/surveytablemaker/main/jaspSurveyTableMaker/install.R")

local({
  if (getRversion() < "4.1.0") stop("Please install R 4.1 or later from https://cran.r-project.org first.")
  repos <- getOption("repos")
  if (is.null(repos) || identical(unname(repos["CRAN"]), "@CRAN@")) options(repos = c(CRAN = "https://cloud.r-project.org"))

  message("Installing the Survey Tables module for JASP. This can take several minutes.")
  if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")

  # jaspBase is built from source. If this step fails with a message about a compiler or build tools,
  # install Rtools (Windows: https://cran.r-project.org/bin/windows/Rtools/) or run
  # xcode-select --install in the Terminal (Mac), then run this script again.
  remotes::install_github("jasp-stats/jaspBase", upgrade = "never")
  remotes::install_github("hedbergec/surveytablemaker", upgrade = "never", force = TRUE)
  remotes::install_github("hedbergec/surveytablemaker", subdir = "jaspSurveyTableMaker", upgrade = "never",
                          force = TRUE)

  folder <- normalizePath(dirname(find.package("jaspSurveyTableMaker")), winslash = "/")
  cat("\n",
      "Done. Now, in JASP:\n",
      "  1. Open the menu (three lines, top left) > Preferences > Advanced.\n",
      "  2. Tick 'Developer mode'.\n",
      "  3. Set 'Development module' to this folder:\n\n",
      "       ", folder, "\n\n",
      "     and the module name to:  jaspSurveyTableMaker\n",
      "  4. Click + (top right) > Install Developer Module.\n\n",
      "To update later, run this script again and click the refresh button next to the module in JASP's + menu.\n",
      sep = "")
  invisible(folder)
})

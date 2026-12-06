# Installs surveytablemaker, the R package and its app, on Windows, Mac or Linux. Run it in R with this one line:
#   source("https://raw.githubusercontent.com/hedbergec/surveytablemaker/main/install/install.R")
# Run the same line again to update.
#
# This software is provided "as is", without warranty of any kind (MIT license).

local({
  if (getRversion() < "4.1.0") stop("Please install R 4.1 or later from https://cran.r-project.org, then run this again.")

  # Use the main CRAN server if R has not been told which one to use
  repos <- getOption("repos")
  if (is.null(repos) || identical(unname(repos["CRAN"]), "@CRAN@")) options(repos = c(CRAN = "https://cloud.r-project.org"))

  # remotes installs packages from GitHub
  message("Installing surveytablemaker. This can take several minutes the first time.")
  if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
  remotes::install_github("hedbergec/surveytablemaker", upgrade = "never", force = TRUE)

  cat("\nDone. To open the app, run:\n\n  library(surveytablemaker)\n  report_survey_estimation()\n\n")
  invisible(TRUE)
})

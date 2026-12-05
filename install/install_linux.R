# Installs surveytablemaker (the R package and its app) and, if you like, the Survey Tables module for JASP,
# on Linux. Run it in R with this one line:
#   source("https://raw.githubusercontent.com/hedbergec/surveytablemaker/main/install/install_linux.R")
#
# This software is provided "as is", without warranty of any kind (MIT license).

local({
  if (getRversion() < "4.1.0") stop("Please install R 4.1 or later from https://cran.r-project.org, then run this again.")
  repos <- getOption("repos")
  if (is.null(repos) || identical(unname(repos["CRAN"]), "@CRAN@")) options(repos = c(CRAN = "https://cloud.r-project.org"))

  # ---- Faster installs: prebuilt packages from Posit Package Manager on Ubuntu and Debian ----
  release <- if (file.exists("/etc/os-release")) readLines("/etc/os-release") else character()
  field <- function(name) {
    line <- grep(paste0("^", name, "="), release, value = TRUE)
    if (length(line) == 0) "" else gsub("\"", "", sub(paste0("^", name, "="), "", line[1]))
  }
  distro <- tolower(paste(field("ID"), field("ID_LIKE")))
  codename <- field("VERSION_CODENAME")
  if (grepl("ubuntu|debian", distro) && nzchar(codename)) {
    options(repos = c(CRAN = paste0("https://packagemanager.posit.co/cran/__linux__/", codename, "/latest")),
            HTTPUserAgent = sprintf("R/%s R (%s)", getRversion(),
                                    paste(getRversion(), R.version["platform"], R.version["arch"], R.version["os"])))
  }

  # ---- Compiler and system libraries (needed only for the JASP module, which compiles jaspBase) ----
  check_build_tools <- function() {
    libs <- c("fontconfig", "freetype2", "harfbuzz", "fribidi", "libpng", "libtiff-4", "libjpeg", "libxml-2.0",
              "openssl", "libcurl")
    have_pkg_config <- nzchar(Sys.which("pkg-config"))
    missing <- if (!have_pkg_config) libs else
      libs[vapply(libs, function(l) system2("pkg-config", c("--exists", l)) != 0, logical(1))]
    if (length(missing) > 0 || !nzchar(Sys.which("g++"))) {
      command <- if (grepl("ubuntu|debian", distro)) {
        paste("sudo apt install build-essential pkg-config libfontconfig1-dev libfreetype6-dev libharfbuzz-dev",
              "libfribidi-dev libpng-dev libtiff5-dev libjpeg-dev libxml2-dev libssl-dev libcurl4-openssl-dev")
      } else if (grepl("fedora|rhel|centos|rocky|alma", distro)) {
        paste("sudo dnf install gcc-c++ make pkgconf fontconfig-devel freetype-devel harfbuzz-devel fribidi-devel",
              "libpng-devel libtiff-devel libjpeg-turbo-devel libxml2-devel openssl-devel libcurl-devel")
      } else {
        "install a C++ compiler, pkg-config, and the development files of the libraries listed above"
      }
      message("The JASP module needs a C++ compiler and some system libraries",
              if (length(missing) > 0) paste0(" (missing: ", paste(missing, collapse = ", "), ")"), ".\n",
              "In a terminal, run:\n\n  ", command, "\n\nthen run this script again.")
      stop("Install the system libraries first.", call. = FALSE)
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
      "\n  JASP from Flathub runs in a sandbox. If it cannot open the folder, allow it with:\n",
      "    flatpak override --user --filesystem=home org.jaspstats.JASP\n",
      "\nTo update later, run this script again and click the refresh button next to the module in JASP's + menu.\n",
      sep = "")
  invisible(folder)
})

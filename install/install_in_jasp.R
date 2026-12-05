# Installs the Survey Tables module for JASP, from inside JASP.
#
# In JASP: click + (top right), turn on "R console", click the R button in the ribbon, paste this line, and press
# Run code:
#   source("https://raw.githubusercontent.com/hedbergec/surveytablemaker/main/install/install_in_jasp.R")
#
# The module and the R packages it needs are installed with JASP's own R, into a folder of their own. Nothing else is
# changed. No build tools are needed on Windows or a Mac: JASP already has jaspBase, and the other packages come
# ready-built from CRAN.
#
# This software is provided "as is", without warranty of any kind (MIT license).

local({
  home <- if (.Platform$OS.type == "windows") Sys.getenv("USERPROFILE", path.expand("~")) else path.expand("~")
  lib <- Sys.getenv("JASP_MODULE_LIBRARY", file.path(home, "jasp-survey-tables"))
  dir.create(lib, recursive = TRUE, showWarnings = FALSE)
  lib <- normalizePath(lib, winslash = "/")
  repos <- getOption("repos")
  if (is.null(repos) || !nzchar(repos["CRAN"]) || identical(unname(repos["CRAN"]), "@CRAN@")) {
    options(repos = c(CRAN = "https://cloud.r-project.org"))
  }
  message("Installing the Survey Tables module with R ", getRversion(), " into ", lib, ".\n",
          "This takes a few minutes. Please wait until it says Done.")

  # The packages the module needs, built for this version of R, in the module's own folder
  old_paths <- .libPaths()
  on.exit(.libPaths(old_paths), add = TRUE)
  .libPaths(c(lib, .Library))
  if (!requireNamespace("remotes", lib.loc = lib, quietly = TRUE)) {
    utils::install.packages("remotes", lib = lib, quiet = TRUE)
  }
  remotes <- asNamespace("remotes")
  remotes$install_github("hedbergec/surveytablemaker", lib = lib, upgrade = "never", force = TRUE, quiet = TRUE)

  # The module itself needs jaspBase only to be installed. JASP has its own, so it is not installed again.
  jasp_base <- tryCatch(dirname(find.package("jaspBase", lib.loc = old_paths)), error = function(e) NULL)
  if (is.null(jasp_base)) {
    found <- Sys.glob(c(
      file.path(R.home(), "..", "..", "..", "..", "..", "Modules", "module_libs", "*", "jaspBase"),  # Mac
      file.path(R.home(), "..", "Modules", "module_libs", "*", "jaspBase"),                         # Windows
      file.path(R.home(), "..", "Modules", "binary_pkgs", "*", "jaspBase"),
      "/app/Modules/module_libs/*/jaspBase"                                                          # Linux (Flatpak)
    ))
    # Keep the library folder itself: in JASP, jaspBase there is a link that must not be followed
    if (length(found) > 0) jasp_base <- normalizePath(dirname(found[1]))
  }
  if (is.null(jasp_base)) {
    stop("jaspBase, which comes with JASP, was not found. Please run this line in JASP's R console.", call. = FALSE)
  }
  .libPaths(c(lib, jasp_base, .Library))
  remotes$install_github("hedbergec/surveytablemaker", subdir = "jaspSurveyTableMaker", lib = lib,
                         upgrade = "never", force = TRUE, dependencies = FALSE, quiet = TRUE)
  if (!file.exists(file.path(lib, "jaspSurveyTableMaker", "DESCRIPTION"))) {
    stop("The module could not be installed. The messages above say why.", call. = FALSE)
  }

  # The folder for JASP holds only what the module needs
  unlink(file.path(lib, "remotes"), recursive = TRUE)

  message(
    "\nDone. Now add the module to JASP:\n",
    "  1. Open the menu (three lines, top left) > Preferences > Advanced.\n",
    "  2. Tick 'Developer mode'.\n",
    "  3. Set 'Development module' to this folder:\n\n",
    "       ", lib, "\n\n",
    "     and the module name to:  jaspSurveyTableMaker\n",
    "  4. Click + (top right) > Install Developer Module.\n\n",
    "If you update JASP, run this line again: a new JASP can come with a new version of R."
  )
  invisible(lib)
})

# Installs the Survey Tables module for JASP, from inside JASP.
#
# In JASP: click + (top right), turn on "R console", click the R button in the ribbon, paste this line, and press
# Run code:
#   source("https://raw.githubusercontent.com/hedbergec/surveytablemaker/main/install/install_in_jasp.R")
#
# The module and the R packages it needs are installed by a separate copy of JASP's own R, into a folder of their own.
# JASP's running session and everything else are not changed. No build tools are needed on Windows or a Mac: JASP already has jaspBase, and the other packages come
# ready-built from CRAN.
#
# This software is provided "as is", without warranty of any kind (MIT license).

local({
  # ---- In JASP: run the installation in a separate copy of JASP's R, so that JASP's own session is not changed ----
  if (!nzchar(Sys.getenv("STM_JASP_INSTALL_CHILD"))) {
    installer <- Sys.getenv("JASP_INSTALLER",
                            "https://raw.githubusercontent.com/hedbergec/surveytablemaker/main/install/install_in_jasp.R")
    r <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "R.exe" else "R")
    script <- tempfile(fileext = ".R")
    writeLines(sprintf("source(%s)", deparse(installer)), script)
    old <- Sys.getenv(c("STM_JASP_INSTALL_CHILD", "JASP_R_HOME", "R_HOME"), unset = NA)
    on.exit({
      for (name in names(old)) if (is.na(old[[name]])) Sys.unsetenv(name) else do.call(Sys.setenv, as.list(old[name]))
    }, add = TRUE)
    Sys.setenv(STM_JASP_INSTALL_CHILD = "1", JASP_R_HOME = R.home(), R_HOME = R.home())
    message("Installing the Survey Tables module. This takes a few minutes; JASP waits until it is done.")
    output <- suppressWarnings(system2(r, c("--vanilla", "-s", "-f", shQuote(script)), stdout = TRUE, stderr = TRUE))
    status <- attr(output, "status")
    cat(output, sep = "\n")
    if (!is.null(status) && status != 0) {
      stop("The installation did not finish. The messages above say why.", call. = FALSE)
    }
    return(invisible(TRUE))
  }

  # ---- In the separate R: install ----
  home <- if (.Platform$OS.type == "windows") Sys.getenv("USERPROFILE", path.expand("~")) else path.expand("~")
  lib <- trimws(Sys.getenv("JASP_MODULE_LIBRARY", file.path(home, "jasp-survey-tables")))
  dir.create(lib, recursive = TRUE, showWarnings = FALSE)
  lib <- trimws(normalizePath(trimws(lib), winslash = "/"))      # no stray spaces: JASP would not find the folder
  repos <- getOption("repos")
  if (is.null(repos) || !nzchar(repos["CRAN"]) || identical(unname(repos["CRAN"]), "@CRAN@")) {
    options(repos = c(CRAN = "https://cloud.r-project.org"))
  }
  message("Installing with R ", getRversion(), " into ", lib, ".")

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

  # Copy the folder to the clipboard, exactly, so that it can be pasted into JASP without typing
  copied <- tryCatch({
    if (.Platform$OS.type == "windows") {
      utils::writeClipboard(lib)
    } else if (Sys.info()[["sysname"]] == "Darwin") {
      con <- pipe("pbcopy", "w"); cat(lib, file = con); close(con)
    } else if (nzchar(Sys.which("wl-copy"))) {
      system2("wl-copy", shQuote(lib))
    } else if (nzchar(Sys.which("xclip"))) {
      con <- pipe("xclip -selection clipboard", "w"); cat(lib, file = con); close(con)
    } else {
      stop("no clipboard")
    }
    TRUE
  }, error = function(e) FALSE)

  cat(
    "\nDone. Now add the module to JASP:\n",
    "  1. Open the menu (three lines, top left) > Preferences > Advanced.\n",
    "  2. Tick 'Developer mode', and under Development module tick 'Enable renv mode'\n",
    "     (it loads the module from a folder of installed packages, which is what this made).\n",
    "  3. Set the library folder to this folder",
    if (copied) " (it is already copied: just paste it)", ":\n\n",
    lib, "\n\n",                                 # at the start of its own line, so a whole-line copy is exact
    "     Paste it with nothing before or after it, not even a space.\n",
    "     Set the module name to:  jaspSurveyTableMaker\n",
    "  4. Click + (top right) > Install Developer Module.\n\n",
    "If you update JASP, run this line again: a new JASP can come with a new version of R.\n",
    sep = ""                                     # nothing printed next to the folder, not even a space
  )
  invisible(lib)
})

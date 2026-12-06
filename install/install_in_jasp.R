# Makes the Survey Tables module for JASP, from inside JASP, as one file to install with + > Install Module.
#
# In JASP: click + (top right), turn on "R console", click the R button in the ribbon, paste this line, and press
# Run code:
#   source("https://raw.githubusercontent.com/hedbergec/surveytablemaker/main/install/install_in_jasp.R")
#
# A separate copy of JASP's own R downloads the module and the R packages it needs, ready-built for that R, and packs
# them, with JASP's own jaspBase and the versions of packages JASP itself uses, into the file
# jaspSurveyTableMaker.JASPModule in your Documents folder. JASP's
# running session is not changed, and no build tools are needed on Windows or a Mac. Installed with + > Install
# Module, the module stays installed like any other JASP module.
#
# This software is provided "as is", without warranty of any kind (MIT license).

local({
  # ---- In JASP: do the work in a separate copy of JASP's R, so that JASP's own session is not changed ----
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
    message("Making the Survey Tables module. This takes a minute or two; JASP waits until it is done.")
    output <- suppressWarnings(system2(r, c("--vanilla", "-s", "-f", shQuote(script)), stdout = TRUE, stderr = TRUE))
    status <- attr(output, "status")
    cat(output, sep = "\n")
    if (!is.null(status) && status != 0) {
      stop("The module was not made. The messages above say why.", call. = FALSE)
    }
    return(invisible(TRUE))
  }

  # ---- In the separate R ----
  home <- if (.Platform$OS.type == "windows") Sys.getenv("USERPROFILE", path.expand("~")) else path.expand("~")
  documents <- if (dir.exists(file.path(home, "Documents"))) file.path(home, "Documents") else home
  out_dir <- trimws(Sys.getenv("JASP_MODULE_OUTPUT", documents))
  lib <- trimws(Sys.getenv("JASP_MODULE_LIBRARY", file.path(tempdir(), "packages")))
  dir.create(lib, recursive = TRUE, showWarnings = FALSE)
  lib <- normalizePath(lib, winslash = "/")
  repos <- getOption("repos")
  if (is.null(repos) || !nzchar(repos["CRAN"]) || identical(unname(repos["CRAN"]), "@CRAN@")) {
    options(repos = c(CRAN = "https://cloud.r-project.org"))
  }

  # JASP's own module folders: next to its R on Windows, a few levels up in the Mac app, /app on Linux (Flatpak)
  modules <- c(file.path(R.home(), "..", "..", "..", "..", "..", "Modules"), file.path(R.home(), "..", "Modules"),
               "/app/Modules")
  modules <- normalizePath(modules[dir.exists(modules)], winslash = "/")
  if (length(modules) == 0) stop("JASP's modules were not found. Please run this line in JASP's R console.", call. = FALSE)
  modules <- modules[1]

  # ---- 1. The packages JASP already has ----
  # jaspBase and many common packages come with JASP. Its modules keep them in module libraries (links to its packages;
  # the links must not be followed). The fullest of these is used, so that the module gets exactly the versions JASP's
  # own analyses use: jaspBase is compiled against them.
  libs <- dirname(Sys.glob(file.path(modules, "module_libs", "*", "jaspBase")))
  if (length(libs) == 0) stop("jaspBase, which comes with JASP, was not found.", call. = FALSE)
  jasp_lib <- normalizePath(libs[which.max(vapply(libs, function(l) length(list.files(l)), 0))], winslash = "/")
  jasp_libs <- unique(c(jasp_lib, Sys.glob(file.path(modules, "binary_pkgs", "*"))))   # Windows: small libraries

  # ---- 2. The module and the packages JASP does not have, built for this R ----
  message("Downloading the module and the packages JASP does not have, for R ", getRversion(), ".")
  .libPaths(c(lib, jasp_libs, .Library))           # packages JASP has are used, not downloaded again
  if (!requireNamespace("remotes", lib.loc = c(lib, jasp_libs), quietly = TRUE)) {
    utils::install.packages("remotes", lib = lib, quiet = TRUE)
  }
  remotes <- asNamespace("remotes")
  remotes$install_github("hedbergec/surveytablemaker", lib = lib, upgrade = "never", force = TRUE, quiet = TRUE)
  remotes$install_github("hedbergec/surveytablemaker", subdir = "jaspSurveyTableMaker", lib = lib,
                         upgrade = "never", force = TRUE, dependencies = FALSE, quiet = TRUE)
  if (!file.exists(file.path(lib, "jaspSurveyTableMaker", "DESCRIPTION"))) {
    stop("The module could not be installed. The messages above say why.", call. = FALSE)
  }

  # ---- 3. Everything the module needs, in one folder ----
  message("Packing the module.")
  staging <- file.path(tempdir(), "bundle_staging", "jaspSurveyTableMaker")
  unlink(staging, recursive = TRUE)
  dir.create(staging, recursive = TRUE)
  ours <- setdiff(list.files(lib), "remotes")
  for (p in ours) file.copy(file.path(lib, p), staging, recursive = TRUE)
  db <- utils::installed.packages(lib.loc = c(lib, jasp_libs))
  db <- db[!duplicated(db[, "Package"]), , drop = FALSE]
  rownames(db) <- db[, "Package"]
  need <- unique(c("jaspBase", ours, unlist(tools::package_dependencies(c("jaspBase", ours), db = db,
                                                                       which = c("Depends", "Imports", "LinkingTo"),
                                                                       recursive = TRUE))))
  base_pkgs <- rownames(utils::installed.packages(lib.loc = .Library))
  from_jasp <- setdiff(intersect(need, rownames(db)), c(ours, base_pkgs))
  for (p in from_jasp) {
    source_dir <- normalizePath(file.path(db[p, "LibPath"], p), winslash = "/")
    dest <- file.path(staging, p)
    dir.create(dest)
    file.copy(list.files(source_dir, full.names = TRUE, all.files = TRUE, no.. = TRUE), dest, recursive = TRUE)
  }

  # ---- 3b. On a Mac: point the downloaded packages at JASP's R ----
  # CRAN's Mac packages look for R in /Library/Frameworks, where the usual R is installed, which JASP users need not
  # have. JASP's own packages look for it inside the JASP app. The location is written inside each package's compiled
  # file (.so); it is replaced with the location in the JASP app, which is shorter, so the file keeps its layout.
  # macOS then needs the file signed again; codesign comes with every Mac.
  if (Sys.info()[["sysname"]] == "Darwin") {
    old_prefix <- charToRaw("/Library/Frameworks/R.framework/")
    new_prefix <- "@executable_path/../Frameworks/R.framework/Resources/lib/"
    unlink(Sys.glob(file.path(staging, ours, "libs", "*.dSYM")), recursive = TRUE)   # debugging files, not needed
    for (so in Sys.glob(file.path(staging, ours, "libs", "*.so"))) {
      bytes <- readBin(so, "raw", file.info(so)$size)
      starts <- grepRaw(old_prefix, bytes, fixed = TRUE, all = TRUE)
      if (length(starts) == 0) next
      for (at in starts) {
        end <- at
        while (bytes[end] != as.raw(0)) end <- end + 1               # the name ends at the first zero byte
        old_name <- rawToChar(bytes[at:(end - 1)])
        new_name <- paste0(new_prefix, basename(old_name))           # e.g. libR.dylib, libRblas.dylib
        if (nchar(new_name) > nchar(old_name)) stop("Cannot relink ", so, call. = FALSE)
        bytes[at:(end - 1)] <- c(charToRaw(new_name), rep(as.raw(0), nchar(old_name) - nchar(new_name)))
      }
      writeBin(bytes, so)
      status <- system2("codesign", c("--force", "--sign", "-", shQuote(so)), stdout = FALSE, stderr = FALSE)
      if (status != 0) stop("macOS could not sign ", so, " again.", call. = FALSE)
    }
  }

  # ---- 4. The module file, made with JASP's own tool ----
  manager <- file.path(modules, "Tools", "jaspModuleBundleManager_library")
  if (!dir.exists(file.path(manager, "jaspModuleBundleManager"))) {
    stop("JASP's tool for module files was not found in ", manager, ".", call. = FALSE)
  }
  .libPaths(c(manager, .libPaths()))
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  out_dir <- normalizePath(out_dir, winslash = "/")
  bundle <- file.path(out_dir, "jaspSurveyTableMaker.JASPModule")
  unlink(bundle)
  # The manifest needs the version as text, such as "0.2.0", and the version of JASP it was made for
  info <- c(version = as.character(utils::packageVersion("jaspSurveyTableMaker", lib.loc = lib)))
  plist <- file.path(modules, "..", "Info.plist")                    # the Mac app's description of itself
  if (file.exists(plist)) {
    text <- readLines(plist, warn = FALSE)
    at <- grep("CFBundleShortVersionString", text)
    if (length(at) == 1) info["jaspVersion"] <- sub(".*<string>(.*)</string>.*", "\\1", text[at + 1])
  }
  suppressMessages(jaspModuleBundleManager::createJaspModuleBundle(staging, "jaspSurveyTableMaker", resultdir = out_dir,
                                                                   packageAll = TRUE, includeInManifest = as.list(info)))
  unlink(file.path(out_dir, "jaspSurveyTableMaker_manifest.json"))      # a copy the tool leaves next to the file
  if (!file.exists(bundle)) stop("The module file was not made.", call. = FALSE)
  # The file's name as the system writes it: C:\Users\... on Windows, /Users/... or /home/... elsewhere
  windows <- .Platform$OS.type == "windows"
  os <- if (windows) "windows" else if (Sys.info()[["sysname"]] == "Darwin") "mac" else "linux"
  bundle <- trimws(normalizePath(bundle, winslash = if (windows) "\\" else "/"))

  # Copy the file's name to the clipboard, so that it can be pasted in the dialog
  copied <- tryCatch({
    if (os == "windows") {
      utils::writeClipboard(bundle)
    } else if (os == "mac") {
      con <- pipe("pbcopy", "w"); cat(bundle, file = con); close(con)
    } else if (nzchar(Sys.which("wl-copy"))) {
      system2("wl-copy", shQuote(bundle))
    } else if (nzchar(Sys.which("xclip"))) {
      con <- pipe("xclip -selection clipboard", "w"); cat(bundle, file = con); close(con)
    } else {
      stop("no clipboard")
    }
    TRUE
  }, error = function(e) FALSE)

  # How to give a file's name in the dialog that Install Module opens
  choose_file <- switch(os,
    windows = c("     In the window that opens, click in the 'File name' box at the bottom, paste the file's name",
                "     (Ctrl+V), and click Open."),
    mac     = c("     In the window that opens, press Cmd+Shift+G, paste the file's name (Cmd+V), press Return,",
                "     and click Open."),
    linux   = c("     In the window that opens, press Ctrl+L, paste the file's name (Ctrl+V), and click Open.")
  )
  paste_hint <- if (copied) "Its name is already copied, so you can paste it." else "Copy its name from the line above."
  old_folder <- file.path(home, "jasp-survey-tables")

  lines <- c(
    "",
    "Done. The Survey Tables module for JASP is in this file:",
    "",
    bundle,                                      # alone on its line, at the start, so a whole-line copy is exact
    "",
    paste(" ", paste_hint),
    "",
    "To install it in JASP:",
    "  1. 'Install Module' is in the + menu only in developer mode. Open the menu (three lines, top left) >",
    "     Preferences > Advanced, and tick 'Developer mode'. Leave the boxes under 'Development module' empty",
    "     (clear them if you used Survey Tables as a developer module before).",
    "  2. Click the + at the top right of JASP, and choose 'Install Module'.",
    choose_file,
    "  3. A 'Survey Tables' button appears in the ribbon. It stays installed when you close JASP.",
    "",
    "To update the module, or after you update JASP (a new JASP can come with a new version of R), run this line",
    "again and install the new file.",
    if (os == "linux") {
      c("",
        "JASP from Flathub runs in a sandbox. If it cannot see the file, run this in a terminal and restart JASP:",
        "  flatpak override --user --filesystem=home org.jaspstats.JASP")
    },
    if (dir.exists(old_folder)) {
      c("",
        "The folder below was only for the developer module. You can delete it once the module is installed:",
        normalizePath(old_folder, winslash = if (windows) "\\" else "/"))
    },
    ""
  )
  cat(lines, sep = "\n")
  invisible(bundle)
})

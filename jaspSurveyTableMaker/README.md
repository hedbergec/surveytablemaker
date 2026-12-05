# jaspSurveyTableMaker: survey tables in JASP

A [JASP](https://jasp-stats.org) module for the [surveytablemaker](..) R package. It adds a **Survey Tables** button
with two analyses:

* **Survey Table**: row groups against column groups, for one or more variables and years, with the estimate,
  standard error, confidence interval, relative standard error, margin of error, design effect, N and weighted N of
  every cell. Flagged cells are marked; none are hidden.
* **Any Survey Function**: any function of the R survey package, such as `svyglm()` for regression or
  `svychisq()` for a test of independence, with a table of its estimates and the output it prints.

> **Please note:** this package was vibe coded: written with an AI coding assistant and checked with tests, but not
> reviewed line by line. It comes with **no warranty** of any kind, under the [MIT license](LICENSE.md). Check your
> results before you rely on them.

Both analyses have the same first three sections:

1. **Data**: the data open in JASP, or a file the analysis reads itself (CSV and other data files, ACS PUMS person
   files, IPUMS CPS extracts). Large survey files, with many replicate weights, are best read from the file.
2. **Create Variables and Keep Records**: dplyr mutate statements, a condition for the records to keep, the
   variables to keep, and an option to save the prepared data as a CSV file with its R script.
3. **Weights and Standard Errors**: strata, clusters, finite population corrections and weights (Taylor series), or
   replicate weights of any kind, and a variable whose values are separate samples, such as the survey year.

Every result shows the **R script, with comments, that makes it again** outside JASP, and can be saved as an Excel
file with that script, in a folder chosen with *Browse* (your Documents folder if none is chosen).

## Install

1. Install JASP and R.

   **Get JASP** (free) from <https://jasp-stats.org/download/>:

   * Windows: the Windows installer on that page.
   * Mac: the macOS download on that page (choose Apple silicon or Intel to match your Mac).
   * Linux: JASP from Flathub, <https://flathub.org/apps/org.jaspstats.JASP>.

   Get R (version 4.1 or later) from <https://cran.r-project.org>.
2. Open R and run the line for your computer, and choose the JASP module when asked:

| Your computer | Run this one line in R |
|---|---|
| Windows | `source("https://raw.githubusercontent.com/hedbergec/surveytablemaker/main/install/install_windows.R")` |
| Mac | `source("https://raw.githubusercontent.com/hedbergec/surveytablemaker/main/install/install_mac.R")` |
| Linux | `source("https://raw.githubusercontent.com/hedbergec/surveytablemaker/main/install/install_linux.R")` |

   The JASP module needs tools that build R packages. The script checks for them and says what to do if they are
   missing: [Rtools](https://cran.r-project.org/bin/windows/Rtools/) on Windows, Apple's command line tools on a Mac
   (it opens the installer), or a C++ compiler and some system libraries on Linux (it prints the command). At the end
   it prints a folder. Copy it.
3. In JASP, open the menu (the three lines at the top left) and go to *Preferences > Advanced*. Tick
   *Developer mode*, paste the folder into *Development module*, and type `jaspSurveyTableMaker` as the module name.
4. Click the **+** at the top right of JASP and choose *Install Developer Module*. A **Survey Tables** button
   appears.

**To update:** run the same line again, then click the refresh button next to the module in JASP's **+** menu.
Update both packages together: the module uses surveytablemaker to do the work.

## Use

* With the data open in JASP, type the path of their file under *Data*, so that the R script can read it. The
  module uses every column, with its original name. Columns that JASP shows as nominal but hold numbers, such as survey
  codes, are used as numbers. A filter set in JASP's data view is applied, but it is not in the R script: add it under
  *Keep only the records where*.
* Names of variables (rows, columns, weights, strata, clusters) are typed, separated by commas, because the variables
  made by mutate statements are not columns of JASP's data.
* Conditions and statements use R: `==` to compare, `&` for and, `%in%` for one of several values.

## Testing

The tests in `tests/testthat` run both analyses with [jaspTools](https://github.com/jasp-stats/jaspTools), which reads
the forms with jaspSyntax (the library JASP uses for its R syntax) and runs the analyses with jaspBase, and compare the
results with surveytablemaker. They were run with jaspBase 0.20.7 and the JASP development sources of December 2026.
To run them:

```r
library(jaspTools)
setupJaspTools()                                   # once
setPkgOption("module.dirs", "path/to/jaspSurveyTableMaker")
testAll()
```

## License

MIT. See [LICENSE.md](LICENSE.md). This software is provided "as is", without warranty of any kind. It was vibe coded with an
AI coding assistant; check your results.

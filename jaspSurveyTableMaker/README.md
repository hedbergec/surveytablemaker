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

1. Install JASP (free) from <https://jasp-stats.org/download/>. On a Mac, choose Apple silicon or Intel to match
   your Mac. On Linux, install JASP from Flathub: <https://flathub.org/apps/org.jaspstats.JASP>. You do not need to
   install R: the module uses the R inside JASP.
2. In JASP, click the **+** at the top right and turn on **R console**. Click the new **R** button in the ribbon.
3. Paste this line into the R console and click **Run code**:

   ```r
   source("https://raw.githubusercontent.com/hedbergec/surveytablemaker/main/install/install_in_jasp.R")
   ```

   Wait until it says **Done**. It installs the module, with JASP's own version of R, into the folder
   `jasp-survey-tables` in your home folder (for example `C:/Users/you/jasp-survey-tables` on Windows or
   `/Users/you/jasp-survey-tables` on a Mac), and shows the folder's full name.
4. Open the menu (the three lines at the top left), go to *Preferences > Advanced*, and tick *Developer mode*. Under
   *Development module*, tick **Enable renv mode** (it loads the module from a folder of installed packages; without
   it, JASP asks for a source folder instead). Paste the folder into the folder box, with nothing before or after
   it, and type `jaspSurveyTableMaker` as the module name. (The installer copies the folder for you, so you can just
   paste it.)
5. Click the **+** at the top right and choose *Install Developer Module*. A **Survey Tables** button appears.

**To update**, or after you update JASP (a new JASP can come with a new version of R), run the line in step 3 again,
then click the refresh button next to the module in the **+** menu.

If you have R and want the R package too, the lines in the main README's [Install](../README.md#install) can install both: choose the JASP
module when asked, and the script runs step 3 for you with JASP's R.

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
The installer (`install/install_in_jasp.R`) was run with the R inside JASP 0.99.0 for Mac (R 4.5.2): it installed the
module and its packages, without building anything, and the module loaded with JASP's own jaspBase.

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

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

   Wait until it says **Done** (a minute or two). It makes the file `jaspSurveyTableMaker.JASPModule` in your
   Documents folder, built for JASP's own version of R, and copies the file's name for you.
4. *Install Module* is in the **+** menu only in developer mode: open the menu (the three lines at the top left),
   go to *Preferences > Advanced*, and tick *Developer mode*. Leave the boxes under *Development module* empty (clear
   them if you tried Survey Tables as a developer module before).
5. Click the **+** at the top right, choose **Install Module**, and choose the file. In the file window, paste the
   file's name: on Windows in the *File name* box; on a Mac press Cmd+Shift+G first; on Linux press Ctrl+L first. A
   **Survey Tables** button appears in the ribbon, and it stays installed when you close JASP.

**To update**, or after you update JASP (a new JASP can come with a new version of R), run the line in step 3 again
and install the new file.

If you have R and want the R package too, the lines in the main README's [Install](../README.md#install) can install both: choose the JASP
module when asked, and the script runs step 3 for you with JASP's R. Then do steps 4 and 5.

## Use

* **Nothing is estimated until you press Run.** Fill in the boxes, then press **Run** (at the end of the *Table* or
  *Survey Function* section). The results stay until you press Run again; if you change a setting, a note says that
  they are out of date. **Apply**, under *Create Variables and Keep Records*, prepares the data and shows the number of
  records, the first records and counts of the new variables, without estimating anything. The Excel file and R script
  are saved when Run is pressed.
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
The installer (`install/install_in_jasp.R`) was run with the R inside JASP 0.99.0 for Mac (R 4.5.2): it made the
module file with JASP's own tool (jaspModuleBundleManager), without building anything; the file was installed with the
same function JASP's *Install Module* uses, and the module loaded from it.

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

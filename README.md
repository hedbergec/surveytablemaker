# surveytablemaker

A wrapper for the R [survey](https://cran.r-project.org/package=survey) package, from reading a file to a finished
result, in code, in a point-and-click app, or in [JASP](https://jasp-stats.org).

* **Create variables** with [dplyr](https://dplyr.tidyverse.org) `mutate()` statements.
* **Keep records and variables**, and save the prepared data as a CSV file.
* **Describe the sample design** once: strata, clusters, finite population corrections, or replicate weights of
  any kind.
* **Make tables** of row groups against column groups, for several years, with the estimate, standard error,
  confidence interval, relative standard error, margin of error, design effect, N and weighted N of every cell.
* **Run any other function** of the survey package, such as regression models and tests.
* **Get an R script, with comments, that makes every result again.**

> **Please note:** this package was vibe coded: written with an AI coding assistant and checked with tests, but not
> reviewed line by line. It comes with **no warranty** of any kind, under the [MIT license](LICENSE.md). Check your
> results before you rely on them.

![The app, with a table made from the example data](man/figures/app.png)

*The numbers in the picture come from made-up example data.*

## Install

1. Install [R](https://cran.r-project.org) (version 4.1 or later).
2. Open R and run the line for your computer:

| Your computer | Run this one line in R |
|---|---|
| Windows | `source("https://raw.githubusercontent.com/hedbergec/surveytablemaker/main/install/install_windows.R")` |
| Mac | `source("https://raw.githubusercontent.com/hedbergec/surveytablemaker/main/install/install_mac.R")` |
| Linux | `source("https://raw.githubusercontent.com/hedbergec/surveytablemaker/main/install/install_linux.R")` |

   The script asks what to install: the R package and its app, or those and the module for JASP. Choose the first if
   you will not use JASP. (The JASP module can also be installed from inside JASP, without R: see
   [Use it in JASP](#use-it-in-jasp).)
3. To update later, run the same line again.

If you would rather type the commands yourself, the R package alone needs only:

```r
install.packages("remotes")
remotes::install_github("hedbergec/surveytablemaker")
```

## Use the app

```r
library(surveytablemaker)
report_survey_estimation()
```

1. **Data.** Type the path of a file, or choose one of the made-up examples, and press *Load data*. Say how the sample
   was drawn.
2. **Prepare.** Create variables and keep the records you need. Save the prepared data as a CSV file if you like.
3. **Table.** Define rows, columns and what to estimate. Press *Make table*.
4. **Any survey function.** Run `svyglm()`, `svychisq()` or any other function of the survey package.
5. **Saved tables.** Add or subtract two tables from independent samples.

To try the app or JASP with a file, use the made-up data in [`examples/`](examples/README.md). New to the app? The [step-by-step example](tutorial/README.md), with pictures, makes a first table from the
example data.

Every result can be saved as an Excel file with the R script that makes it again. The app runs on your own
computer, and your data stay there.

## Use it in code

`acs_example` is made-up data in the layout of the American Community Survey (ACS) PUMS person file, for two years
and six states. It has the raw codes of the real file, so the mutate statements turn codes into groups just as they
would with real data.

```r
library(surveytablemaker)

# Read the data, create variables, and keep two states
acs <- acs_example                       # with a real file: read_acs_pums("path/to/psam_p04.csv")
acs <- apply_mutate(acs, "
  # HISP 2 to 24 is a Hispanic origin; RAC1P is race
  RaceEth = case_when(
    HISP > 1   ~ 'Hispanic',
    RAC1P == 1 ~ 'White',
    TRUE       ~ 'Another group'
  )
  # SCHL 20 and up: associate degree or higher
  Degree = as.numeric(SCHL >= 20)
")
acs <- apply_subset(acs, filter = "STATE %in% c(4, 6)")

# A table: share with a degree, by state and by race and ethnicity, for each year
x <- estimate_table(
  acs,
  rows      = "STATE",
  cols      = "RaceEth",
  statistic = "mean",
  variable  = "Degree",
  design    = design_acs(),             # 80 replicate weights
  year      = "YEAR",                   # each year is its own sample
  filter    = "AGEP >= 25 & AGEP <= 64" # estimate for this subgroup
)

as_grid(x)                              # estimates
as_grid(x, "se")                        # standard errors
write_estimates(x, "degrees.xlsx")      # saves degrees.xlsx and degrees.R

# Any other function of the survey package: a logistic regression and a test
fit <- estimate_survey(
  acs, fun = "svyglm", formula = Degree ~ RaceEth + AGEP, family = quasibinomial(),
  design = design_acs(), year = "YEAR", filter = "AGEP >= 25 & AGEP <= 64",
  then = "regTermTest(fit, ~RaceEth)"
)
fit
save_script(fit, "degree_model.R")
```

## Sample designs

| Your data have | Use | Standard errors |
|---|---|---|
| Strata, clusters, finite population corrections, weights (any of them) | `design_taylor()` | Taylor series linearization |
| Replicate weights | `design_replicate()` | successive difference, JK1, JKn, JK2, BRR, Fay, bootstrap and others |
| ACS PUMS person files | `design_acs()` | 80 successive difference replicate weights |
| CPS March supplement (ASEC) from IPUMS | `design_asec()` | 160 successive difference replicate weights |
| A design made with the survey package | pass the design object | as the survey package computes them |

Check your survey's documentation, for each year you use, for the right settings.

## Statistics

In tables: proportions and means, percent distributions, totals, counts, medians and other quantiles, ratios,
variances, and any function that works with `survey::svyby()`, such as `svyciprop()` with its interval methods.

With `estimate_survey()`: any function of the survey package whose arguments are a formula and a design, such as
`svyglm()`, `svychisq()`, `svyttest()`, `svyolr()`, `svycoxph()`, `svyquantile()` or `svyby()`, followed by any code
that uses the result, such as `regTermTest()` or `svycontrast()`.

## Use it in JASP

The same features are available in [JASP](https://jasp-stats.org) as a module called **Survey Tables**.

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

In the module, nothing is estimated until you press **Run**; **Apply** prepares the data and shows them first.

If you have R and want the R package too, the lines in [Install](#install) above can install both: choose the JASP
module when asked, and the script runs step 3 for you with JASP's R. Then do steps 4 and 5.

More about the module is in its [README](jaspSurveyTableMaker/README.md).

## Good to know

* **No cells are hidden.** Every cell has its standard error, N and weighted N. Flags mark cells that may be
  unreliable, and you decide what to publish.
* **Keep records, or estimate for a subgroup?** `apply_subset()` drops records before the design is made, which is
  right for whole parts of the sample, such as other states. For a subgroup, such as adults, use the `filter` of
  `estimate_table()` or `estimate_survey()`: it keeps the whole design.
* **Run the app only on your own computer.** It runs the R code typed into its boxes, so do not put it on a public
  server.
* **Do not commit survey files to this repository.** IPUMS does not allow redistribution. `.gitignore` blocks the usual
  file types.

## Help

```r
help(package = "surveytablemaker")       # every help page
?estimate_table                          # tables, with examples
?estimate_survey                         # any survey function
?design_taylor                           # sample designs
vignette("surveytablemaker")             # user guide
```

Report problems at <https://github.com/hedbergec/surveytablemaker/issues>.

## License

MIT. See [LICENSE.md](LICENSE.md). This software is provided "as is", without warranty of any kind. It was vibe coded with an
AI coding assistant; check your results.

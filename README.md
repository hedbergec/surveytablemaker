# surveytablemaker

Make tables of survey estimates and their standard errors in R, either in a point-and-click app or in code.

You say what the rows are, what the columns are, and what to estimate, using
[dplyr](https://dplyr.tidyverse.org) `mutate()` statements. The package runs the
[survey](https://cran.r-project.org/package=survey) package for every cell. It gives you a table, an Excel file,
and an **R script that makes the same table again**.

![The app, with a table made from the example data](man/figures/app.png)

*The numbers in the picture come from made-up example data.*

## Install

You need R 4.1 or later. In the R console:

```r
install.packages(c("devtools", "remotes"))
devtools::install_github("hedbergec/surveytablemaker")
```

To also install the user guide, which `vignette("surveytablemaker")` opens:

```r
devtools::install_github("hedbergec/surveytablemaker", build_vignettes = TRUE, dependencies = TRUE)
```

To update later, run the same line again. If R asks whether to update other packages, you can choose "None".

Versions of devtools from 2.5.0 on warn that `install_github()` is deprecated. The installation still works, and
you can ignore the warning. The replacement that devtools recommends is:

```r
install.packages("pak")
pak::pak("hedbergec/surveytablemaker")
```

If the installation stops with an error about build tools, install
[Rtools](https://cran.r-project.org/bin/windows/Rtools/) on Windows, or run `xcode-select --install` in the
Terminal on a Mac, and try again.

## Use the app

```r
library(surveytablemaker)
report_survey_estimation()
```

1. **Data.** Choose a file, or one of the made-up examples, and press *Load data*.
2. **Table.** Define row, column and analysis variables, or start from a template. Press *Make table*.
3. **Save.** Press *Save Excel file and R script*.

The app runs on your own computer, and your data stay there.

## Use it in code

`acs_example` is made-up data in the layout of the 2024 American Community Survey (ACS) person file.

```r
library(surveytablemaker)

x <- estimate_table(
  acs_example,
  rows      = "County",
  cols      = "AgeGroup",
  statistic = "mean",
  variable  = "Degree",
  design    = design_acs(),
  filter    = "AGEP >= 25 & AGEP <= 64",
  mutate    = "
    County   = az_puma_group(PUMA, YEAR, 'County'),
    AgeGroup = if_else(AGEP < 45, '25 to 44', '45 to 64'),
    Degree   = as.numeric(SCHL >= 20)
  "
)

as_grid(x)                           # estimates
as_grid(x, "se")                     # standard errors
write_estimates(x, "degrees.xlsx")   # saves degrees.xlsx and degrees.R
```

For your own data, replace `acs_example` with `read_acs_pums("path/to/psam_p04.csv")`.

## Which surveys

| Data | Design | Standard errors |
|---|---|---|
| ACS PUMS person files, any state | `design_acs()` | 80 successive difference replicate weights |
| CPS basic monthly files from IPUMS | `design_cps_gvf()` | Bureau of Labor Statistics generalized variance function |
| CPS March supplement (ASEC) from IPUMS | `design_asec()` | 160 successive difference replicate weights |
| Other files with replicate weights | `design_replicate()` | JK1, BRR, Fay, bootstrap and others |
| Files with strata and clusters | `design_taylor()` | Taylor linearization |
| Any design made with the survey package | pass the design object | as the survey package computes them |

Statistics: proportions, means, percent distributions, totals, counts, medians and other quantiles, ratios, and any
function that works with `survey::svyby()`.

## Good to know

* **No cells are hidden.** Every cell has its standard error, relative standard error, margin of error, N and
  weighted N. Flags mark cells that may be unreliable, and you decide what to publish.
* **Arizona geography.** `az_puma_group()` groups Arizona PUMAs into counties with the right boundaries for each survey year. The
  same PUMA code can mean a different place before and after 2022.
* **Standard errors for CPS basic monthly files are approximate.** The parameters are national, and can give standard errors that are
  too small for one state.
* **Run the app only on your own computer.** It runs the R code typed into its boxes, so do not put it on a public server.
* **Do not commit survey files to this repository.** IPUMS does not allow redistribution. `.gitignore` blocks the usual file types.

## Help

```r
help(package = "surveytablemaker")       # every help page
?report_survey_estimation                # the app
?estimate_table                          # tables in code, with examples
vignette("surveytablemaker")             # user guide
```

Report problems at <https://github.com/hedbergec/surveytablemaker/issues>.

# Example data files for testing

**Every value in these files is made up.** They are the package's example data sets, `acs_example` and
`cps_example`, saved as CSV files so that you can try the app or the JASP module with a file. They have the variable
names and codes of real survey files, but no survey record was used, and the numbers mean nothing.

| File | Layout | Records | Weights and standard errors |
|---|---|---|---|
| `acs_example.csv` | ACS PUMS person file, six states, 2023 and 2024 | 6,000 | *ACS PUMS person files: 80 replicate weights*; separate samples: `YEAR` |
| `cps_example.csv` | IPUMS CPS basic monthly extract, six states, 12 months of 2024 | 3,260 | *Strata, clusters and weights*: weight `WTFINL`, clusters `CPSID` |

The codes of every variable are in the package's help: `?acs_example` and `?cps_example`. Blank cells are missing
values.

## Try it

* **App:** on the *1. Data* tab choose *A data file*, type the path of `acs_example.csv` (or choose it), and press
  *Load data*. Then choose *ACS PUMS person files: 80 replicate weights* and set the separate-samples variable to
  `YEAR`.
* **JASP:** in *Survey Tables > Survey Table*, under *Data* choose *A file on this computer* and browse to the file.
  Set *Standard errors from* to *ACS PUMS person files* and the separate-samples variable to `YEAR`. For a first table,
  type `SEX` as the row variable and `AGEP` under *Estimate the statistic from*, and press **Run**.
* **R:** `read_survey_file("examples/acs_example.csv")`.

The files are made again from the package data with:

```r
data.table::fwrite(surveytablemaker::acs_example, "examples/acs_example.csv", na = "")
data.table::fwrite(surveytablemaker::cps_example, "examples/cps_example.csv", na = "")
```

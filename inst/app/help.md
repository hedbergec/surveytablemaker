## The steps

1. **Data.** Load a file and say how the sample was drawn. Every step after this uses the weights and standard
   errors set here.
2. **Prepare** (optional). Create variables, keep the records that meet a condition, keep some variables. Save the
   prepared data as a CSV file, with the R script that makes it from the original file.
3. **Table.** Rows, columns, and what to estimate in each cell.
4. **Any survey function.** Regression models, tests and any other function of the survey package.
5. **Saved tables.** Add or subtract two tables from independent samples.

Every result can be saved with an **R script, with comments, that makes it again**. The *R script* tabs show it.

## Weights and standard errors

* **Strata, clusters and weights.** Choose the weight, the strata, the clusters (primary sampling units first, then
  later stages if the file has them) and the finite population corrections. The standard errors use Taylor series
  linearization. With a weight only, each record is its own cluster.
* **Replicate weights.** Choose the weight, type a pattern that matches the names of the replicate weights (such as
  `REPWT[0-9]+`), and choose the method. The survey's documentation says which method and scale to use.
* **Strata with one cluster** stop the survey package by default. Choose what to do instead, if the
  documentation of your survey says so.
* **Separate samples.** If the file stacks several years, choose the year variable. Each year then has its own design.

## Creating variables

A mutate statement is a name, `=`, and how to compute the variable from variables already in the data:

```r
Adult = AGEP >= 18
AgeGroup = case_when(AGEP < 25 ~ "Under 25", AGEP < 65 ~ "25 to 64", TRUE ~ "65 and over")
Degree = as.numeric(SCHL >= 20)
```

Write one statement per line, or separate them with commas. Later statements can use earlier ones. Every dplyr
function works, such as `case_when()`, `if_else()`, `between()` and `coalesce()`. Comments that start with `#` are kept in
the R script.

Survey files store answers as codes, and some codes mean "missing" or "not asked". Check every new variable with
**Check variables**, which counts the records in each value, before you use it.

### One variable from two questions

Race and ethnicity often come from two questions. Because Hispanic people can be of any race, ask about Hispanic origin
first. `case_when()` uses the first condition that is true:

```r
RaceEth = case_when(
  HISP > 1       ~ "Hispanic",       # ACS: HISP 1 is not Hispanic, 2 to 24 are origins
  RAC1P == 1     ~ "White",
  RAC1P == 2     ~ "Black",
  TRUE           ~ "Another group"
)
```

### Order of the groups

Groups are shown in alphabetical order, unless the variable is a factor with its own order:

```r
Sex = factor(if_else(SEX == 1, "Male", "Female"), levels = c("Male", "Female"))
```

## Keeping records: in step 2, or in the table?

* **Step 2** drops records before the design is made. Use it for whole parts of the sample that you do not need,
  such as other states in a national file.
* **"Estimate for the records where"** in steps 3 and 4 keeps the whole design and estimates for a subgroup. Use it
  for groups such as adults 25 to 64. With strata and clusters, this gives the right standard errors for a subgroup.

## Statistics in a table

| Statistic | What each cell has |
|---|---|
| Proportion or mean | Weighted mean. For a 0/1 or TRUE/FALSE variable, a proportion |
| Percent in each category | Share of each value of the variable |
| Number of people | Sum of the weights |
| Row proportions, row percents | Share of the row group that is in the column group. Each row adds to 1 (or 100) within each block of columns. No variable is needed |
| Column proportions, column percents | Share of the column group that is in the row group. Each column adds to 1 (or 100) within each block of rows |
| Total of a variable | Weighted sum |
| Median, other quantile | Weighted quantile |
| Ratio | Weighted sum of one variable divided by the weighted sum of another |
| Variance | Population variance |
| Another survey function | Any function that works with `svyby()`, such as `svyciprop` with `method = "beta"` |

Each cell has its standard error, confidence interval, relative standard error (SE / estimate), margin of error,
design effect, N (unweighted records), weighted N (sum of weights) and, with clusters, the number of clusters.

## Any survey function

Choose the function, type its formula, and type other arguments as they would appear in R, such as
`family = quasibinomial()` for a logistic regression with `svyglm`. Examples:

| Function | Formula | Other arguments |
|---|---|---|
| `svyglm` | `Degree ~ Female + AGEP` | `family = quasibinomial()` |
| `svychisq` | `~ SEX + SCH` | |
| `svyttest` | `PINCP ~ SEX` | |
| `svyquantile` | `~ PINCP` | `quantiles = c(0.25, 0.5, 0.75)` |
| `svyby` | `~ PINCP` | `by = ~SEX, FUN = svymean, na.rm = TRUE` |
| `svyratio` | `~ PINCP` | `denominator = ~AGEP` |

*Then run* takes code that uses the result, called `fit`, such as `regTermTest(fit, ~Female)` or
`svycontrast(fit, c(Female = 1))`.

## Reading the results

* **No cells are hidden.** You decide what to publish. Cells marked * have a relative standard error of 0.25 or more,
  a proportion of 2% or less or 98% or more, a standard error of zero, or fewer than 30 records.
* **N** counts survey records. **Weighted N** is the sum of their weights, an estimate of the number of people.

## Adding or subtracting tables

Two tables from independent samples, such as two surveys or two years, can be added or subtracted cell by cell. The
standard error is the square root of the sum of the squared standard errors. Tables from the same sample are not
independent: for them, make one variable that combines both, in one table.

## More help

In R, `?estimate_table`, `?estimate_survey`, `?design_taylor` and `vignette("surveytablemaker")`.

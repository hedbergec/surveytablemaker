# Your first table: a step-by-step example

This example makes a simple table in the app: the share of people age 16 to 64 who are working, by state (rows) and
by sex (columns). It uses the made-up example data that come with the package, so you do not
need a data file. It takes about five minutes.

*Every number in these pictures comes from made-up data and means nothing.*

## Before you start

Install the package (see the [main README](../README.md#install)), then open R and run:

```r
library(surveytablemaker)
report_survey_estimation()
```

The app opens in your web browser. It runs on your own computer.

## Step 1. Load the example data

On the **1. Data** tab, choose **Example: made-up ACS data** and press **Load data**.

The app says that 6,000 records and 104 variables are loaded. It also sets two things for you:

* **How the standard errors are computed**: *ACS PUMS person files: 80 replicate weights*. The example data have the
  weights of the real American Community Survey files.
* **Variable whose values are separate samples**: *YEAR*. The data have two years, and each is estimated on its own.

The list at the bottom shows every variable and some of its values. The codes are explained in the package's help
(`?acs_example`): for example, `STATE` is a state code, `SEX` is 1 for male and 2 for female, and `ESR` is employment
status.

![The Data tab after loading the example](images/02-data-loaded.png)

## Step 2. Say what the rows, columns and cells are

Go to the **3. Table** tab. Each part takes a short *mutate statement*: a name, `=`, and how to compute it from the
codes in the data. Type (or copy) these:

**Title:**

```
Working, age 16 to 64, by state and sex (made-up data)
```

**Rows**, in *Mutate statements that define row variables*. This gives each state code its name:

```r
State = factor(STATE,
  levels = c(4, 6, 8, 32, 35, 49),
  labels = c("Arizona", "California", "Colorado",
             "Nevada", "New Mexico", "Utah"))
```

**Columns**, in *Mutate statements that define column variables*:

```r
Sex = if_else(SEX == 1, "Male", "Female")
```

**What to estimate**: keep the statistic *Proportion or mean*, and in *Mutate statements that define analysis
variables* type:

```r
# ESR 1, 2, 4, 5: employed (civilian or armed forces)
Working = as.numeric(ESR %in% c(1, 2, 4, 5))
```

`Working` is 1 for people who are employed and 0 for others, so its mean is the share working.

As you type, the new names appear in the boxes below each statement: *Row variables to use* (`State`), *Column
variables to use* (`Sex`) and *Estimate the statistic from* (`Working`). If one is missing, click the box and choose it.

![The Table tab with rows, columns and the analysis variable](images/03-define-table.png)

## Step 3. Say who is estimated

Open **Who is estimated** at the bottom of the left side, and type:

```r
AGEP >= 16 & AGEP <= 64
```

This estimates for people age 16 to 64. The app keeps the whole sample design, so the standard errors are right for
this group. Leave *Years* empty to get both years.

![Who is estimated: people age 16 to 64](images/04-who-is-estimated.png)

## Step 4. Check the new variables

Press **Check variables**. The *Check variables* tab counts the records (N) in each value of each new variable, by
year. Check that every group has the records you expect, and that nothing you meant to include is missing.

![Counts of the new variables](images/05-check-variables.png)

## Step 5. Make the table

Press **Make table**. Each cell shows the estimate and, in parentheses, its standard error. The **Total** column and
row include everyone in the group. Choose another year with **Year**.

Cells marked with `*` have a high relative standard error, a proportion near 0% or 100%, a standard error of zero, or
fewer than 30 records. No cell is ever hidden: you decide what to publish.

![The finished table](images/06-table.png)

Use **Show** to see other values of the same cells: the estimate alone, the standard error, the confidence
interval, the relative standard error, the margin of error, the design effect, **N** (the number of records behind
each estimate) or the weighted N. Here is N:

![The same table showing N, the number of records in each cell](images/07-table-N.png)

## Step 6. See the R script

The **R script** tab has R code, with comments, that makes the same table again. Your own comments, such as
`# ESR 1, 2, 4, 5: employed`, are kept.

![The R script that makes the table again](images/08-r-script.png)

## Step 7. Save the table

Below the table:

* **Save Excel file and R script** saves both in the folder shown, with the file name shown. The folder starts as
  your Documents folder; press **Browse...** to choose another, or type one.
* **Or download** saves the Excel file or the R script through your browser.

The Excel file has one sheet for each value: estimates, standard errors, confidence intervals, relative standard
errors, margins of error, design effects, N, weighted N and flags. It also has a sheet with every cell, a sheet
that explains the table, and the R script.

## Try next

* Change the statistic to **Row percents**: each cell becomes the percent of the row group in each column group, so
  each row adds to 100. No analysis variable is needed.
* Add a second column variable, such as `Hispanic = if_else(HISP > 1, "Hispanic", "Not Hispanic")`, and choose both
  `Sex` and `Hispanic` under *Column variables to use*.
* Use the **2. Prepare** tab to keep only some states before making tables.
* Use **4. Any survey function** for a regression: function `svyglm`, formula `Working ~ AGEP`, other arguments
  `family = quasibinomial()`, and the `Working` statement in its mutate box.

When you have your own data, choose its file on the **1. Data** tab and say how its sample was drawn. Your survey's
documentation has the weights, strata, clusters or replicate weights to use.

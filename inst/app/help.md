## How to make a table

1. **Data.** Choose the kind of data, type the path of the file (or choose the file), and press **Load data**. To try the app
   without a file, choose one of the made-up examples.
2. **Table.** Say what the rows are, what the columns are, and what to estimate. Press **Make table**.
3. **Save.** Press **Save Excel file and R script**. The script makes the same table again without the app.

## Defining variables

Each box takes `mutate()` statements from the dplyr package: a name, `=`, and how to compute it. Put a comma
or a new line between statements. A statement can use any variable in the data and any variable defined above it.

| To make | Write |
|---|---|
| Two groups | `Adult = if_else(AGEP >= 18, "Adult", "Child")` |
| Several groups | `Region = case_when(PUMA < 200 ~ "Maricopa", PUMA %in% 1901:1909 ~ "Pima", TRUE ~ "Elsewhere")` |
| Groups in a set order | `AgeGroup = factor(if_else(AGEP < 45, "Younger", "Older"), levels = c("Younger", "Older"))` |
| A 0/1 variable for a proportion | `Degree = as.numeric(SCHL >= 20)` |
| Arizona county groups from PUMAs | `County = az_puma_group(PUMA, YEAR, "County")` |

`==` tests whether values are equal, `%in%` tests whether a value is in a set, `&` means and, `|` means or.

Every variable you define in the row box becomes a set of rows, and the same for columns. You can remove one from the list below the box, or
add a variable that is already in the data. People with a missing group are left out of that variable's
rows or columns, but are still in the total.

**Check variables** shows how many records are in each group you defined. Use it before you trust a table.

## Statistics

| Statistic | Analysis variable |
|---|---|
| Proportion or mean | A 0/1 variable gives a proportion. Any other number gives a mean |
| Percent in each category | A variable with categories |
| Number of people | None |
| Total of a variable | A number |
| Median, other quantile | A number |
| Ratio of two variables | Two numbers |

The estimates and standard errors come from R's **survey** package. CPS basic monthly files have no replicate weights, so
their standard errors use the Bureau of Labor Statistics' generalized variance function. It covers proportions
and counts, but not medians or means.

## Reading the results

* **N** is the number of survey records in the cell. **Weighted N** is the number of people they represent. For CPS
  basic monthly files, N counts person-months, and weighted N is a monthly average.
* **SE** is the standard error, **relative standard error** is the SE divided by the estimate, and the
  **margin of error** is for 90% confidence.
* The app never hides a cell. The mark **\*** is a reason to look closer before you publish a number.
* When several years are loaded, each year is estimated as its own sample.

## Adding two tables

Arizona postsecondary attainment adds a share from the ACS to a share from the CPS:

1. Load the ACS data, use the Academic Attainment template, and keep the table.
2. Load the CPS data, use the certificate template, and keep that table.
3. In **Saved tables**, add the two.

The standard error of the sum is the square root of the sum of the two squared standard errors.

## More help

In R, run `help(package = "surveytablemaker")` or `vignette("surveytablemaker")`.

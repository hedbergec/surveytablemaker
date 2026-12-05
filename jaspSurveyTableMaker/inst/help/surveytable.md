Survey Table
============

Makes a table of survey estimates: row groups against column groups, for one or more analysis variables, with a
standard error, confidence interval, relative standard error, margin of error, design effect, N and weighted N in
every cell. The work is done by the R packages `survey` and `surveytablemaker`. Every result comes with an **R script,
with comments, that makes it again** outside JASP.

### Data
- *The data open in JASP*: the analysis uses every column of the data set. Type the path of the file the data came
  from, so that the R script can read it.
- *A file on this computer*: the analysis reads the file itself. This is the better choice for large survey files,
  such as ACS PUMS person files with 80 replicate weights. ACS PUMS files get a `YEAR` variable from `SERIALNO`; IPUMS
  CPS extracts need their DDI file (`.xml`).

### Create Variables and Keep Records
- *Create variables*: dplyr mutate statements, one per line, such as `Degree = as.numeric(SCHL >= 20)` or
  `AgeGroup = case_when(AGEP < 25 ~ "Under 25", AGEP < 65 ~ "25 to 64", TRUE ~ "65 and over")`.
- *Keep only the records where*: drops records before the design is made, such as `STATE == 4`. Use it for whole parts
  of the sample. For a subgroup, such as adults, use *Estimate for the records where* in the Table section.
- *Keep only these variables*: names separated by commas. Keep the weights and design variables.
- *Save the prepared data*: writes a CSV file and the R script that makes it from the original file.

### Weights and Standard Errors
- *Strata, clusters and weights*: Taylor series linearization. Give the strata, the clusters (primary sampling units
  first) and the finite population corrections, each as names separated by commas, one per stage.
- *Replicate weights*: the weight, a pattern that matches the names of the replicate weights, and the method.
- *ACS PUMS* and *CPS March supplement*: ready-made replicate weight settings.
- *Variable whose values are separate samples*: for files that stack several years.

### Table
- *Row variables*, *Column variables*: names separated by commas. Each variable is a block of rows or columns.
- *Statistic*: proportion or mean, percent in each category, number of people, row or column proportions and
  percents (each row or column adds to 1 or 100; no variable is needed), total, median, quantile, ratio,
  variance, or any other function of the survey package that works with `svyby()`, such as `svyciprop`.
- *Estimate for the records where*: the subgroup to estimate for. The whole design is kept.

### Output
No cells are hidden. Cells are marked when the relative standard error is 0.25 or more, the proportion is 2% or less
or 98% or more, the standard error is zero, or there are fewer than 30 records. N counts records; weighted N is the sum
of their weights.

### R packages
- survey (Lumley)
- surveytablemaker
- dplyr

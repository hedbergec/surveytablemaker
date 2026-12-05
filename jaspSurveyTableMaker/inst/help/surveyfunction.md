Any Survey Function
===================

Runs any function of the R `survey` package on the design of the records chosen, and shows a table of its estimates,
the output the survey package prints, and the **R script, with comments, that makes them again** outside JASP.

The Data, Create Variables and Keep Records, and Weights and Standard Errors sections work as in *Survey Table*.

### Survey Function
- *Function*: such as `svyglm` (regression), `svychisq` (test of independence), `svyttest`, `svyquantile`,
  `svyby`, `svyolr` or `svycoxph`, or any other function whose arguments are a formula and a design.
- *Formula*: as in R, such as `Degree ~ Female + AGEP` for a model or `~ SEX + SCH` for a table.
- *Other arguments*: as in R, separated by commas, such as `family = quasibinomial()` for a logistic regression,
  `quantiles = c(0.25, 0.5)`, or `by = ~SEX, FUN = svymean` for `svyby`.
- *Estimate for the records where*: the subgroup to estimate for. The whole design is kept.
- *Then run*: R code that uses the result, called `fit`, such as `regTermTest(fit, ~Female)`.

### R packages
- survey (Lumley)
- surveytablemaker

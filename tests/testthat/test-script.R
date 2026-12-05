# Run a script in an empty environment and return what it makes
rerun <- function(x) {
  file <- tempfile(fileext = ".R")
  save_script(x, file)
  env <- new.env(parent = globalenv())
  suppressPackageStartupMessages(source(file, local = env))
  env$result
}
same <- function(x, y) {
  force(x)
  expect_equal(as.data.frame(y), as.data.frame(x), ignore_attr = TRUE)
}

test_that("the script makes the same table, with the comments that were typed", {
  x <- estimate_table(
    acs_example, rows = c("Sex", "SEX"), cols = "Race", statistic = "mean", variable = c("Degree", "AGEP"),
    design = design_acs(), year = "YEAR",
    filter = "
      # adults 25 to 64
      AGEP >= 25,
      AGEP <= 64",
    row_total = "Everyone", col_total = NULL, conf_level = 0.9,
    mutate = "
      Sex = if_else(SEX == 1, 'Male', \"Female\")          # a comment at the end
      # a comment before
      Race = factor(case_when(HISP > 1 ~ 'Hispanic', RAC1P == 1 ~ 'White', TRUE ~ 'Another group'),
                    levels = c('White', 'Hispanic', 'Another group'))
      Degree = as.numeric(SCHL >= 20)
    "
  )
  code <- table_script(x)
  expect_true(any(grepl("a comment at the end", code, fixed = TRUE)))
  expect_true(any(grepl("# a comment before", code, fixed = TRUE)))
  expect_true(any(grepl("# adults 25 to 64", code, fixed = TRUE)))
  same(x, rerun(x))
})

test_that("other statistics, designs and arguments are written into the script", {
  same(x <- estimate_table(acs_example, statistic = "quantile", prob = 0.9, variable = "PINCP", design = design_acs(),
                           year = "YEAR"), rerun(x))
  same(x <- estimate_table(acs_example, statistic = "percent", variable = "ESR", rows = "SEX", design = design_acs(),
                           filter = "YEAR == 2024"), rerun(x))
  same(x <- estimate_table(acs_example, statistic = "svyciprop", method = "beta", variable = "D",
                           mutate = "D = as.numeric(SCHL >= 20)", design = design_acs(), filter = "YEAR == 2024"),
       rerun(x))
  same(x <- estimate_table(acs_example, statistic = "mean", variable = "AGEP", filter = "YEAR == 2024",
                           design = design_replicate("PWGTP", "PWGTP[0-9]+", "JK1", mse = FALSE)), rerun(x))
  data(api, package = "survey", envir = environment())
  same(x <- estimate_table(apiclus2, rows = "stype", statistic = "mean", variable = "api00",
                           design = design_taylor(psu = c("dnum", "snum"), fpc = c("fpc1", "fpc2"), lonely_psu = "adjust")),
       {
         code <- table_script(x)
         expect_true(any(grepl("data_name|apiclus2", code)))
         x
       })
})

test_that("results of any survey function have a script", {
  x <- estimate_survey(acs_example, fun = "svyglm", formula = Degree ~ AGEP, family = quasibinomial(),
                       design = design_acs(), year = "YEAR", filter = "AGEP >= 25",
                       mutate = "Degree = as.numeric(SCHL >= 20)", then = "regTermTest(fit, ~AGEP)")
  code <- table_script(x)
  expect_true(any(grepl("svyglm(Degree ~ AGEP, design = des, family = quasibinomial())", code, fixed = TRUE)))
  expect_equal(rerun(x)$results, x$results)
})

test_that("the sum of two tables has one script", {
  a <- estimate_table(acs_example, statistic = "mean", variable = "D", mutate = "D = SCHL >= 20", design = design_acs(),
                      filter = "YEAR == 2024")
  b <- estimate_table(cps_example, statistic = "mean", variable = "C", design = design_taylor("WTFINL", psu = "CPSID"),
                      mutate = "C = PROFCERT == 2")
  s <- add_estimates(a, b, "Either")
  same(s, rerun(s))
})

test_that("steps done before the table are remembered", {
  file <- tempfile(fileext = ".csv")
  utils::write.csv(acs_example[, setdiff(names(acs_example), "YEAR")], file, row.names = FALSE)
  acs <- apply_subset(apply_mutate(read_acs_pums(file), "Young = AGEP < 30"), "STATE %in% c(4, 6)")
  x <- estimate_table(acs, rows = "Young", statistic = "mean", variable = "Degree", design = design_acs(),
                      year = "YEAR", mutate = "Degree = as.numeric(SCHL >= 20)")
  code <- table_script(x)
  expect_true(any(grepl("read_acs_pums(", code, fixed = TRUE)))
  expect_true(any(grepl("filter(", code, fixed = TRUE)))
  same(x, rerun(x))
})

test_that("an existing file is not replaced without asking", {
  x <- estimate_table(acs_example, statistic = "count", design = design_acs(), year = "YEAR")
  file <- tempfile(fileext = ".xlsx")
  files <- write_estimates(x, file)
  expect_true(all(file.exists(files)))
  expect_equal(tools::file_ext(files), c("xlsx", "R"))
  expect_error(write_estimates(x, file), "already exists")
  expect_error(save_script(x, files[2]), "already exists")
})

test_that("row and column percents are written into the script", {
  same(x <- estimate_table(acs_example, rows = "SEX", cols = "SCH", statistic = "col_percent", design = design_acs(),
                           year = "YEAR"), rerun(x))
})

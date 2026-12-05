# Run a script in an empty environment and return the table it makes
rerun <- function(x) {
  file <- new_file(".R")
  save_script(x, file)
  env <- new.env(parent = globalenv())
  suppressPackageStartupMessages(source(file, local = env))
  env$result
}
new_file <- function(ext) tempfile(fileext = ext)
same <- function(x, y) {
  force(x)
  expect_equal(as.data.frame(y), as.data.frame(x), ignore_attr = TRUE)
}

test_that("the script makes the same table", {
  x <- estimate_table(
    acs_example, rows = c("Sex", "SEX"), cols = "Race", statistic = "mean", variable = c("Degree", "AGEP"),
    filter = "AGEP >= 25,\n AGEP <= 64", row_total = "Arizona", col_total = NULL, conf_level = 0.95,
    mutate = "
      Sex = if_else(SEX == 1, 'Male', \"Female\")          # comments are fine
      Race = factor(case_when(HISP > 1 ~ 'Hispanic', RAC1P == 1 ~ 'White', TRUE ~ 'Another group'), levels = c('White', 'Hispanic', 'Another group'))
      Degree = as.numeric(SCHL >= 20)
    "
  )
  same(x, rerun(x))
})

test_that("other statistics and designs are written into the script", {
  same(x <- estimate_table(acs_example, statistic = "quantile", prob = 0.9, variable = "PINCP"), rerun(x))
  same(x <- estimate_table(acs_example, statistic = "percent", variable = "ESR", rows = "SEX"), rerun(x))
  same(x <- estimate_table(acs_example, statistic = "count", rows = "SEX", year = NULL), rerun(x))
  same(x <- estimate_table(acs_example, statistic = "mean", variable = "AGEP",
                           design = design_replicate("PWGTP", "PWGTP[0-9]+", "JK1", mse = FALSE)), rerun(x))
  npop <- rbind(cps_npop, data.frame(year = 2030, npop = 3e8))
  same(x <- estimate_table(transform(cps_example, YEAR = 2024), statistic = "count", design = design_cps_gvf(npop = npop)), {
    code <- table_script(x)
    expect_true(any(grepl("npop = data.frame(", code, fixed = TRUE)))
    x
  })
})

test_that("the sum of two tables has one script", {
  a <- estimate_table(acs_example, statistic = "mean", variable = "D", mutate = "D = SCHL >= 20")
  b <- estimate_table(cps_example, statistic = "mean", variable = "C", design = design_cps_gvf(), mutate = "C = PROFCERT == 2")
  s <- add_estimates(a, b, "Either")
  same(s, rerun(s))
})

test_that("steps done before the table are remembered", {
  file <- new_file(".csv")
  utils::write.csv(acs_example[, setdiff(names(acs_example), "YEAR")], file, row.names = FALSE)
  acs <- apply_mutate(read_acs_pums(file), "Young = AGEP < 30")
  x <- estimate_table(acs, rows = "Young", statistic = "mean", variable = "Degree", mutate = "Degree = as.numeric(SCHL >= 20)")
  code <- table_script(x)
  expect_true(any(grepl("read_acs_pums(", code, fixed = TRUE)))
  same(x, rerun(x))
})

test_that("an existing file is not replaced without asking", {
  x <- estimate_table(acs_example, statistic = "count")
  file <- new_file(".xlsx")
  files <- write_estimates(x, file)
  expect_true(all(file.exists(files)))
  expect_equal(tools::file_ext(files), c("xlsx", "R"))
  expect_error(write_estimates(x, file), "already exists")
  expect_error(save_script(x, files[2]), "already exists")
})

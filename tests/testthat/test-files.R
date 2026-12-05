test_that("ACS files are stacked even when the state name and a code's type change", {
  base <- acs_example[1:50, setdiff(names(acs_example), "YEAR")]
  older <- base
  older$SERIALNO <- sub("^2024", "2021", older$SERIALNO)
  names(older)[names(older) == "STATE"] <- "ST"
  older$RAC2P <- 1
  older$FAGEP <- 0
  older$FOD1P <- 2
  newer <- base
  newer$RAC2P <- rep(c("1000", "10A0"), 25)
  f <- c(tempfile(fileext = ".csv"), tempfile(fileext = ".csv"))
  utils::write.csv(older, f[1], row.names = FALSE, na = "")
  utils::write.csv(newer, f[2], row.names = FALSE, na = "")
  x <- read_acs_pums(f)
  expect_equal(as.vector(table(x$YEAR)), c(50, 50))
  expect_true("STATE" %in% names(x) && !("ST" %in% names(x)))
  expect_type(x$RAC2P, "character")
  expect_false("FAGEP" %in% names(x))
  expect_true("FOD1P" %in% names(x))
})

test_that("fixed-width files use the layout and drop supplement records", {
  file <- tempfile(fileext = ".dat")
  writeLines(c("2024 10400000012345000", "2024 3040            ", "2024 2060000054321000"), file)
  layout <- data.frame(name = c("YEAR", "MONTH", "STATEFIP", "WTFINL"), start = c(1, 5, 7, 9), end = c(4, 6, 8, 21), decimals = c(0, 0, 0, 4))
  writeLines(c("2024010400000123450005", "2024030400000000000000", "202402060000054321000 "), file)
  x <- read_cps_ipums(file, layout = layout)
  expect_equal(x$WTFINL[1], 1234.5)
  expect_equal(nrow(read_cps_ipums(file, layout = layout, state = 4)), 2)
  wrong <- transform(layout, start = start + 1, end = end + 1)
  expect_error(read_cps_ipums(file, layout = wrong), "column positions do not fit")
  expect_error(read_cps_ipums(file), "not known")
})

test_that("files that are missing or of the wrong kind give plain messages", {
  expect_error(read_acs_pums("no_such_file.csv"), "File not found")
  f <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(a = 1), f, row.names = FALSE)
  expect_error(read_acs_pums(f), "not an ACS PUMS person file")
  expect_error(read_survey_file(tempfile(fileext = ".csv")), "File not found")
  expect_equal(read_survey_file(f)$a, 1)
})

test_that("the workbook has the tables, the cells and the script", {
  x <- estimate_table(acs_example, rows = "SEX", statistic = "mean", variable = c("AGEP", "PINCP"))
  f <- tempfile(fileext = ".xlsx")
  write_estimates(x, f, title = "Test")
  expect_equal(openxlsx::getSheetNames(f), c("AGEP", "PINCP", "All cells", "About", "Script"))
  cells <- openxlsx::read.xlsx(f, "All cells")
  expect_equal(cells$estimate, x$estimate)
})

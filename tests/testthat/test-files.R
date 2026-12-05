test_that("ACS files are stacked even when the state name and a code's type change", {
  base <- acs_example[acs_example$YEAR == 2024, setdiff(names(acs_example), "YEAR")][1:50, ]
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
  expect_error(read_cps_ipums(file), "Give the DDI file")
})

test_that("files that are missing or of the wrong kind give plain messages", {
  expect_error(read_acs_pums("no_such_file.csv"), "File not found")
  f <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(a = 1), f, row.names = FALSE)
  expect_error(read_acs_pums(f), "not an ACS PUMS person file")
  expect_error(read_survey_file(tempfile(fileext = ".csv")), "File not found")
  expect_equal(read_survey_file(f)$a, 1)
})

test_that("other kinds of files are read", {
  d <- data.frame(a = 1:3, b = c("x", "y", NA))
  f <- tempfile(fileext = ".tsv")
  utils::write.table(d, f, sep = "\t", row.names = FALSE, na = "")
  expect_equal(read_survey_file(f)$a, 1:3)
  f <- tempfile(fileext = ".rds")
  saveRDS(d, f)
  expect_equal(read_survey_file(f), d, ignore_attr = TRUE)
  expect_match(attr(read_survey_file(f), "stm_recipe")$source, "read_survey_file(", fixed = TRUE)
  expect_error(read_survey_file(tempfile(fileext = ".json")), "File not found")
})

test_that("the workbook has the tables, the cells and the script", {
  x <- estimate_table(acs_example, rows = "SEX", statistic = "mean", variable = c("AGEP", "PINCP"),
                      design = design_acs(), year = "YEAR")
  f <- tempfile(fileext = ".xlsx")
  write_estimates(x, f, title = "Test")
  expect_equal(openxlsx::getSheetNames(f),
               c("Estimates", "Standard errors", "CI lower", "CI upper", "Relative SE", "Margins of error",
                 "Design effects", "N", "Weighted N", "Flags", "All cells", "About", "Script"))
  cells <- openxlsx::read.xlsx(f, "All cells")
  expect_equal(cells$estimate, x$estimate)
  # The first block of the RSE and N sheets is AGEP in 2023, laid out like the table
  rse <- openxlsx::read.xlsx(f, "Relative SE", rows = 9:12)
  expect_equal(rse$Total, as_grid(x, "rse", year = 2023, variable = "AGEP")$Total)
  n <- openxlsx::read.xlsx(f, "N", rows = 9:12)
  expect_equal(n$Total, as_grid(x, "N", year = 2023, variable = "AGEP")$Total)
})

test_that("the workbook of any survey function has the results and the output", {
  x <- estimate_survey(acs_example, "svymean", formula = ~AGEP, design = design_acs(), filter = "YEAR == 2024")
  f <- tempfile(fileext = ".xlsx")
  write_estimates(x, f)
  expect_equal(openxlsx::getSheetNames(f), c("Results", "Output", "About", "Script"))
  expect_equal(openxlsx::read.xlsx(f, "Results", startRow = 3)$estimate, x$results$estimate)
})

# The made-up ACS data of surveytablemaker, two states
data <- surveytablemaker::acs_example
data <- data[data$STATE %in% c(4, 6), ]
attr(data, "stm_recipe") <- NULL

table_options <- function() {
  options <- jaspTools::analysisOptions("SurveyTable")
  options$design <- "acs"
  options$yearVariable <- "YEAR"
  options$rows <- "State"
  options$columns <- "SEX"
  options$variables <- "Degree"
  options$filter <- "AGEP >= 25"
  options$createVariables <- "# state names\nState = if_else(STATE == 4, 'Arizona', 'California')\nDegree = as.numeric(SCHL >= 20)"
  options$filePath <- "C:/data/acs_two_states.csv"
  options
}

test_that("Survey Table gives the estimates of surveytablemaker", {
  options <- table_options()
  results <- jaspTools::runAnalysis("SurveyTable", data, options, view = FALSE, quiet = TRUE)
  table <- results$results$tables$collection$tables_block2$collection$tables_block2_table1$data
  direct <- surveytablemaker::estimate_table(
    surveytablemaker::apply_mutate(data, options$createVariables), rows = "State", cols = "SEX", statistic = "mean",
    variable = "Degree", design = surveytablemaker::design_acs(), year = "YEAR", filter = "AGEP >= 25"
  )
  arizona <- direct[direct$year == 2024 & direct$row == "Arizona", ]
  expect_equal(unname(unlist(table[[1]][c("c1", "c2", "c3")])), arizona$estimate)
  script <- results$results$script$rawtext
  if (is.null(script)) script <- results$results$script$text
  expect_match(script, "read_survey_file(\"C:/data/acs_two_states.csv\")", fixed = TRUE)
  expect_match(script, "# state names", fixed = TRUE)
})

test_that("Survey Table reads a file, saves the results, and the saved script makes the same table", {
  folder <- tempfile()
  dir.create(folder)
  csv <- file.path(folder, "acs.csv")
  data.table::fwrite(data, csv)
  options <- table_options()
  options$dataSource <- "file"
  options$filePath <- csv
  options$saveResults <- TRUE
  options$saveFolder <- folder
  options$saveName <- "degrees"
  results <- jaspTools::runAnalysis("SurveyTable", NULL, options, view = FALSE, quiet = TRUE)
  expect_true(all(file.exists(file.path(folder, c("degrees.xlsx", "degrees.R")))))
  env <- new.env()
  # The script writes its workbook in the working folder
  withr::with_dir(folder, suppressPackageStartupMessages(source("degrees.R", local = env)))
  table <- results$results$tables$collection$tables_block2$collection$tables_block2_table1$data
  arizona <- env$result[env$result$year == 2024 & env$result$row == "Arizona", ]
  expect_equal(unname(unlist(table[[1]][c("c1", "c2", "c3")])), arizona$estimate)
})

test_that("Survey Table explains a mistake", {
  options <- table_options()
  options$rows <- "Nope"
  results <- jaspTools::runAnalysis("SurveyTable", data, options, view = FALSE, quiet = TRUE)
  expect_match(results$results$errorMessage, "Not in the data: Nope")
})

test_that("Any Survey Function runs svyglm and a test on it", {
  options <- jaspTools::analysisOptions("SurveyFunction")
  options$design <- "acs"
  options$formula <- "Degree ~ Female + AGEP"
  options$args <- "family = quasibinomial()"
  options$createVariables <- "Degree = as.numeric(SCHL >= 20)\nFemale = as.numeric(SEX == 2)"
  options$filter <- "AGEP >= 25 & YEAR == 2024"
  options$then <- "regTermTest(fit, ~Female)"
  results <- jaspTools::runAnalysis("SurveyFunction", data, options, view = FALSE, quiet = TRUE)
  rows <- results$results$results$data
  direct <- surveytablemaker::estimate_survey(
    data, "svyglm", formula = "Degree ~ Female + AGEP", family = quasibinomial(),
    design = surveytablemaker::design_acs(), filter = options$filter, mutate = options$createVariables,
    then = options$then
  )
  expect_equal(vapply(rows[1:3], `[[`, 0, "estimate"), direct$results$estimate[1:3])
  expect_equal(rows[[4]]$p_value, direct$results$p_value[4])
})

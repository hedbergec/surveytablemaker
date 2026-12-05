test_that("the three ways of writing statements give the same variables", {
  lines <- "a = AGEP >= 18\nb = case_when(a ~ 'adult', TRUE ~ 'child')"
  commas <- "a = AGEP >= 18,\nb = case_when(a ~ 'adult', TRUE ~ 'child'),"
  native <- "acs <- acs |> mutate(a = AGEP >= 18) |> mutate(b = case_when(a ~ 'adult', TRUE ~ 'child'))"
  magrittr <- "acs %>% dplyr::mutate(a = AGEP >= 18) %>% mutate(b = case_when(a ~ 'adult', TRUE ~ 'child'))"
  for (text in list(commas, native, magrittr)) {
    expect_equal(parse_mutate(text), parse_mutate(lines))
  }
  x <- apply_mutate(acs_example, lines)
  expect_equal(x$b, ifelse(acs_example$AGEP >= 18, "adult", "child"))
})

test_that("comments and layout are kept for the script", {
  text <- "
    # before a
    a = case_when(
      AGEP < 18 ~ 'child',   # inside
      TRUE      ~ 'adult'
    ),   # after a
    b = SEX == 1
    # at the end
  "
  block <- surveytablemaker:::read_block(text, "mutate")
  expect_equal(block$pieces[[1]]$before, "# before a")
  expect_equal(block$pieces[[1]]$trailing, "# after a")
  expect_match(paste(block$pieces[[1]]$code, collapse = "\n"), "# inside", fixed = TRUE)
  expect_equal(block$after, "# at the end")
  code <- surveytablemaker:::piece_lines(block$pieces, block$after, named = TRUE)
  expect_true(any(grepl("^    a = case_when\\($", code)))
  expect_true(any(grepl("^      AGEP < 18 ~ 'child',   # inside$", code)))
})

test_that("empty text and comments make no variables", {
  expect_length(parse_mutate(""), 0)
  expect_length(parse_mutate("# nothing here\n"), 0)
  expect_identical(apply_mutate(acs_example, "# nothing"), acs_example)
})

test_that("mistakes give plain messages", {
  expect_error(parse_mutate("AGEP >= 18"), "needs a name")
  expect_error(parse_mutate("a = ("), "not valid R code")
  expect_error(apply_mutate(acs_example, "a = NOPE + 1"), "Could not create `a`.*NOPE")
})

test_that("conditions drop missing values and reject assignment", {
  keep <- surveytablemaker:::filter_rows(acs_example, "SCHL >= 20")
  expect_equal(keep, !is.na(acs_example$SCHL) & acs_example$SCHL >= 20)
  expect_equal(surveytablemaker:::filter_rows(acs_example, "AGEP >= 25, AGEP <= 64"),
               acs_example$AGEP >= 25 & acs_example$AGEP <= 64)
  expect_equal(surveytablemaker:::filter_rows(acs_example, "AGEP >= 25 # adults\nAGEP <= 64"),
               acs_example$AGEP >= 25 & acs_example$AGEP <= 64)
  expect_true(all(surveytablemaker:::filter_rows(acs_example, " ")))
  expect_error(surveytablemaker:::filter_rows(acs_example, "SEX = 1"), "Use ==")
  expect_error(surveytablemaker:::filter_rows(acs_example, "AGEP"), "TRUE or FALSE")
})

test_that("a subset keeps the records and variables asked for", {
  x <- apply_subset(acs_example, "STATE == 4 & YEAR == 2024", c("AGEP", "PWGTP"))
  expect_equal(names(x), c("AGEP", "PWGTP"))
  expect_equal(nrow(x), sum(acs_example$STATE == 4 & acs_example$YEAR == 2024))
  expect_identical(apply_subset(acs_example), acs_example)
  expect_error(apply_subset(acs_example, "AGEP > 200"), "keeps no records")
  expect_error(apply_subset(acs_example, select = "NOPE"), "Not in the data: NOPE")
})

test_that("check_variables counts records by value and group", {
  x <- apply_mutate(acs_example, "Adult = AGEP >= 18")
  counts <- check_variables(x, c("Adult", "PINCP"), by = "YEAR")
  expect_equal(sum(counts$Adult[, -1]), nrow(x))
  expect_equal(counts$PINCP$value[1], "records with a value")
})

test_that("a prepared file and its script make the same data", {
  small <- apply_subset(apply_mutate(acs_example, "Degree = SCHL >= 20 # a degree"), "STATE == 4",
                        c("YEAR", "AGEP", "Degree", "PWGTP"))
  folder <- tempfile()
  dir.create(folder)
  files <- write_survey_file(small, file.path(folder, "small.csv"))
  expect_equal(basename(files), c("small.csv", "small.R"))
  expect_equal(read_survey_file(files[1])$AGEP, small$AGEP)
  expect_error(write_survey_file(small, files[1]), "already exists")
  unlink(files[1])
  env <- new.env()
  withr::with_dir(folder, suppressPackageStartupMessages(source(files[2], local = env)))
  expect_true(file.exists(files[1]))
  expect_equal(as.data.frame(env$survey_data), as.data.frame(small), ignore_attr = TRUE)
})

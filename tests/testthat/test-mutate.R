test_that("the three ways of writing statements give the same result", {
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

test_that("empty text and comments make no variables", {
  expect_length(parse_mutate(""), 0)
  expect_length(parse_mutate("# nothing here\n"), 0)
})

test_that("mistakes give plain messages", {
  expect_error(parse_mutate("AGEP >= 18"), "needs a name")
  expect_error(parse_mutate("a = ("), "not valid R code")
  expect_error(apply_mutate(acs_example, "a = NOPE + 1"), "Could not create `a`.*NOPE")
})

test_that("filters drop missing values and reject assignment", {
  keep <- surveytablemaker:::filter_rows(acs_example, "SCHL >= 20")
  expect_equal(keep, !is.na(acs_example$SCHL) & acs_example$SCHL >= 20)
  expect_equal(surveytablemaker:::filter_rows(acs_example, "AGEP >= 25, AGEP <= 64"),
               acs_example$AGEP >= 25 & acs_example$AGEP <= 64)
  expect_true(all(surveytablemaker:::filter_rows(acs_example, " ")))
  expect_error(surveytablemaker:::filter_rows(acs_example, "SEX = 1"), "Use ==")
  expect_error(surveytablemaker:::filter_rows(acs_example, "AGEP"), "TRUE or FALSE")
})

des <- as_survey_design(acs_example, design_acs())
one <- function(x, row, col = "Total") as.data.frame(x)[x$row == row & x$col == col, ]

test_that("a proportion matches the survey package and the Census formula", {
  x <- estimate_table(acs_example, rows = "SEX", statistic = "mean", variable = "Degree",
                      filter = "AGEP >= 25 & AGEP <= 64", mutate = "Degree = as.numeric(SCHL >= 20)")
  s <- survey::svymean(~I(as.numeric(SCHL >= 20)), subset(des, AGEP >= 25 & AGEP <= 64 & SEX == 1))
  expect_equal(one(x, "1")$estimate, as.numeric(coef(s)))
  expect_equal(one(x, "1")$se, as.numeric(survey::SE(s)))

  d <- acs_example[acs_example$AGEP >= 25 & acs_example$AGEP <= 64 & acs_example$SEX == 1, ]
  y <- d$SCHL >= 20
  theta <- sum(d$PWGTP * y) / sum(d$PWGTP)
  reps <- vapply(1:80, function(r) sum(d[[paste0("PWGTP", r)]] * y) / sum(d[[paste0("PWGTP", r)]]), 0)
  expect_equal(one(x, "1")$se, sqrt(4 / 80 * sum((reps - theta)^2)))
  expect_equal(one(x, "1")$N, nrow(d))
  expect_equal(one(x, "1")$weighted_N, sum(d$PWGTP))
  expect_equal(one(x, "1")$moe, 1.645 * one(x, "1")$se)
})

test_that("totals, counts, ratios and quantiles match the survey package", {
  adults <- subset(des, AGEP >= 18)
  f <- "AGEP >= 18"
  check <- function(x, s) {
    expect_equal(one(x, "Total")$estimate, as.numeric(coef(s)))
    expect_equal(one(x, "Total")$se, as.numeric(survey::SE(s)))
  }
  check(estimate_table(acs_example, statistic = "total", variable = "PINCP", filter = f), survey::svytotal(~PINCP, adults))
  check(estimate_table(acs_example, statistic = "count", filter = f), survey::svytotal(~I(rep(1, length(AGEP))), adults))
  check(estimate_table(acs_example, statistic = "ratio", variable = "PINCP", denominator = "AGEP", filter = f),
        survey::svyratio(~PINCP, ~AGEP, adults))
  q <- survey::svyquantile(~PINCP, adults, 0.25, qrule = "math", interval.type = "quantile")
  check(estimate_table(acs_example, statistic = "quantile", prob = 0.25, variable = "PINCP", filter = f), q)
})

test_that("the percent distribution adds to one and matches 0/1 means", {
  x <- estimate_table(acs_example, rows = "SEX", statistic = "percent", variable = "ESR", filter = "AGEP >= 16")
  totals <- tapply(x$estimate, x$row, sum)
  expect_equal(as.vector(totals), rep(1, length(totals)))
  y <- estimate_table(acs_example, rows = "SEX", statistic = "mean", variable = "works", filter = "AGEP >= 16",
                      mutate = "works = as.numeric(ESR == 1)")
  expect_equal(x$estimate[x$variable == "ESR: 1"], y$estimate)
  expect_equal(x$se[x$variable == "ESR: 1"], y$se)
})

test_that("a design object from the survey package can be used", {
  data(api, package = "survey", envir = environment())
  schools <- survey::svydesign(id = ~dnum, weights = ~pw, data = apiclus1, fpc = ~fpc)
  x <- estimate_table(schools, rows = "stype", statistic = "mean", variable = "api00")
  s <- survey::svyby(~api00, ~stype, schools, survey::svymean)
  expect_equal(x$estimate[x$row != "Total"], as.numeric(coef(s)))
  expect_equal(x$se[x$row != "Total"], as.numeric(survey::SE(s)))

  v <- estimate_table(schools, rows = "stype", statistic = survey::svyvar, variable = "api00")
  expect_equal(one(v, "Total")$estimate, as.numeric(coef(survey::svyvar(~api00, schools))))

  spec <- estimate_table(apiclus1, rows = "stype", statistic = "mean", variable = "api00",
                         design = design_taylor("pw", psu = "dnum"))
  no_fpc <- survey::svydesign(id = ~dnum, weights = ~pw, data = apiclus1)
  expect_equal(one(spec, "Total")$se, as.numeric(survey::SE(survey::svymean(~api00, no_fpc))))
})

test_that("each year is its own sample", {
  two <- rbind(acs_example, transform(acs_example, YEAR = 2023L, SCHL = pmax(SCHL - 2L, 1L)))
  x <- estimate_table(two, statistic = "mean", variable = "AGEP")
  expect_equal(x$year, c(2023, 2024))
  expect_equal(x$se[1], x$se[2])
  alone <- estimate_table(acs_example, statistic = "mean", variable = "AGEP")
  expect_equal(x$se[2], alone$se)
})

test_that("cells where everyone is the same have an exact estimate and a flag", {
  x <- estimate_table(acs_example, rows = "SEX", statistic = "mean", variable = "male", mutate = "male = SEX == 1")
  expect_identical(one(x, "1")$estimate, 1)
  expect_identical(one(x, "1")$se, 0)
  expect_true(one(x, "1")$flag_se_zero)
  expect_true(one(x, "1")$flag_extreme)
})

test_that("missing groups leave their own cells but stay in the total", {
  x <- estimate_table(acs_example, cols = "ENG", statistic = "count")
  expect_equal(sum(x$N[x$col != "Total"]), sum(!is.na(acs_example$ENG)))
  expect_equal(x$N[x$col == "Total"], nrow(acs_example))
})

test_that("requests that cannot be met give plain messages", {
  expect_error(estimate_table(acs_example, rows = "SEXX", variable = "AGEP"), "Not in the data: SEXX")
  expect_error(estimate_table(acs_example, variable = "SERIALNO"), "not a number")
  expect_error(estimate_table(acs_example, rows = "SERIALNO", variable = "AGEP"), "different values")
  expect_error(estimate_table(acs_example, variable = "AGEP", filter = "AGEP > 200"), "leaves no records")
  expect_error(estimate_table(cps_example, variable = "AGE"), "not in the data: PWGTP")
  expect_error(estimate_table(acs_example, statistic = "ratio", variable = "AGEP"), "denominator")
  bad <- acs_example
  bad$PWGTP[1] <- NA
  expect_error(estimate_table(bad, variable = "AGEP"), "missing for 1 records")
})

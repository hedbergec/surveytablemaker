des <- as_survey_design(acs_example[acs_example$YEAR == 2024, ], design_acs())
acs24 <- function(x, ...) estimate_table(acs_example, ..., design = design_acs(), filter = paste("YEAR == 2024", x))
one <- function(x, row, col = "Total") as.data.frame(x)[x$row == row & x$col == col, ]

test_that("a proportion matches the survey package and the replicate formula", {
  x <- estimate_table(acs_example, rows = "SEX", statistic = "mean", variable = "Degree", design = design_acs(),
                      year = "YEAR", filter = "AGEP >= 25 & AGEP <= 64", mutate = "Degree = as.numeric(SCHL >= 20)")
  x <- x[x$year == 2024, ]
  s <- survey::svymean(~I(as.numeric(SCHL >= 20)), subset(des, AGEP >= 25 & AGEP <= 64 & SEX == 1), deff = TRUE)
  expect_equal(one(x, "1")$estimate, as.numeric(coef(s)))
  expect_equal(one(x, "1")$se, as.numeric(survey::SE(s)))
  expect_equal(one(x, "1")$deff, as.numeric(survey::deff(s)))
  expect_equal(c(one(x, "1")$ci_lower, one(x, "1")$ci_upper), as.numeric(confint(s)))

  d <- acs_example[acs_example$YEAR == 2024 & acs_example$AGEP >= 25 & acs_example$AGEP <= 64 & acs_example$SEX == 1, ]
  y <- d$SCHL >= 20
  theta <- sum(d$PWGTP * y) / sum(d$PWGTP)
  reps <- vapply(1:80, function(r) sum(d[[paste0("PWGTP", r)]] * y) / sum(d[[paste0("PWGTP", r)]]), 0)
  expect_equal(one(x, "1")$se, sqrt(4 / 80 * sum((reps - theta)^2)))
  expect_equal(one(x, "1")$N, nrow(d))
  expect_equal(one(x, "1")$weighted_N, sum(d$PWGTP))
  expect_equal(one(x, "1")$moe, stats::qnorm(0.975) * one(x, "1")$se)
})

test_that("totals, counts, ratios, quantiles and variances match the survey package", {
  adults <- subset(des, AGEP >= 18)
  check <- function(x, s) {
    expect_equal(one(x, "Total")$estimate, as.numeric(coef(s)))
    expect_equal(one(x, "Total")$se, as.numeric(survey::SE(s)))
  }
  check(acs24("& AGEP >= 18", statistic = "total", variable = "PINCP"), survey::svytotal(~PINCP, adults, na.rm = TRUE))
  check(acs24("& AGEP >= 18", statistic = "count"), survey::svytotal(~I(rep(1, length(AGEP))), adults))
  check(acs24("& AGEP >= 18", statistic = "ratio", variable = "PINCP", denominator = "AGEP"),
        survey::svyratio(~PINCP, ~AGEP, subset(adults, !is.na(PINCP))))
  q <- survey::svyquantile(~PINCP, adults, 0.25, qrule = "math", interval.type = "quantile", na.rm = TRUE)
  check(acs24("& AGEP >= 18", statistic = "quantile", prob = 0.25, variable = "PINCP"), q)
  check(acs24("& AGEP >= 18", statistic = "variance", variable = "AGEP"), survey::svyvar(~AGEP, adults))
})

test_that("any svyby function can be a statistic, with its own arguments and interval", {
  a <- acs24("& AGEP >= 25", statistic = "svyciprop", variable = "Degree", method = "beta",
             mutate = "Degree = as.numeric(SCHL >= 20)")
  b <- acs24("& AGEP >= 25", statistic = survey::svyciprop, variable = "Degree", args = "method = 'beta'",
             mutate = "Degree = as.numeric(SCHL >= 20)")
  s <- survey::svyciprop(~I(SCHL >= 20), subset(des, AGEP >= 25), method = "beta")
  expect_equal(one(a, "Total")$estimate, as.numeric(coef(s)))
  expect_equal(one(a, "Total")$ci_lower, unname(attr(s, "ci")[1]))
  expect_equal(a$ci_upper, b$ci_upper)
  m <- acs24("& AGEP >= 25", statistic = "mean", variable = "Degree", ci_method = "beta",
             mutate = "Degree = as.numeric(SCHL >= 20)")
  expect_equal(m$ci_lower, a$ci_lower)
  expect_equal(attr(m, "ci_method"), "beta")
})

test_that("the percent distribution adds to one and matches 0/1 means", {
  x <- acs24("& AGEP >= 16", rows = "SEX", statistic = "percent", variable = "ESR")
  totals <- tapply(x$estimate, x$row, sum)
  expect_equal(as.vector(totals), rep(1, length(totals)))
  y <- acs24("& AGEP >= 16", rows = "SEX", statistic = "mean", variable = "works", mutate = "works = as.numeric(ESR == 1)")
  expect_equal(x$estimate[x$variable == "ESR: 1"], y$estimate)
  expect_equal(x$se[x$variable == "ESR: 1"], y$se)
  expect_equal(x$deff[x$variable == "ESR: 1"], y$deff)
})

test_that("Taylor designs: strata, clusters, stages and finite population corrections", {
  data(api, package = "survey", envir = environment())
  x <- estimate_table(apistrat, rows = "stype", statistic = "mean", variable = "api00",
                      design = design_taylor("pw", strata = "stype", fpc = "fpc"))
  d <- survey::svydesign(id = ~1, strata = ~stype, weights = ~pw, data = apistrat, fpc = ~fpc)
  s <- survey::svyby(~api00, ~stype, d, survey::svymean)
  expect_equal(x$se[x$row != "Total"], as.numeric(survey::SE(s)))
  expect_null(x$N_clusters)

  y <- estimate_table(apiclus2, rows = "stype", statistic = "total", variable = "enroll",
                      design = design_taylor(psu = c("dnum", "snum"), fpc = c("fpc1", "fpc2")))
  d2 <- survey::svydesign(id = ~dnum + snum, fpc = ~fpc1 + fpc2, data = apiclus2)
  expect_equal(one(y, "Total")$se, as.numeric(survey::SE(survey::svytotal(~enroll, d2, na.rm = TRUE))))
  expect_equal(one(y, "Total")$N_clusters, length(unique(apiclus2$dnum[!is.na(apiclus2$enroll)])))

  c1 <- estimate_table(cps_example, cols = "SEX", statistic = "mean", variable = "Cert",
                       design = design_taylor("WTFINL", psu = "CPSID"), mutate = "Cert = as.numeric(PROFCERT == 2)")
  d3 <- survey::svydesign(ids = ~CPSID, weights = ~WTFINL, data = cps_example)
  expect_equal(one(c1, "Total")$se, as.numeric(survey::SE(survey::svymean(~I(PROFCERT == 2), d3)))[2])
  expect_equal(one(c1, "Total")$N_clusters, length(unique(cps_example$CPSID)))
})

test_that("strata with one cluster follow the lonely_psu setting", {
  data(api, package = "survey", envir = environment())
  lonely <- apistrat[!(apistrat$stype == "H" & seq_len(nrow(apistrat)) %% 50 != 0), ]
  lonely$psu <- seq_len(nrow(lonely))
  lonely <- lonely[!(lonely$stype == "H") | !duplicated(lonely$stype), ]
  expect_error(estimate_table(lonely, statistic = "mean", variable = "api00",
                              design = design_taylor("pw", strata = "stype", psu = "psu")), "has only one PSU")
  before <- getOption("survey.lonely.psu")
  x <- estimate_table(lonely, statistic = "mean", variable = "api00",
                      design = design_taylor("pw", strata = "stype", psu = "psu", lonely_psu = "adjust"))
  expect_true(is.finite(x$se))
  expect_identical(getOption("survey.lonely.psu"), before)
})

test_that("a design object from the survey package can be used", {
  data(api, package = "survey", envir = environment())
  schools <- survey::svydesign(id = ~dnum, weights = ~pw, data = apiclus1, fpc = ~fpc)
  x <- estimate_table(schools, rows = "stype", statistic = "mean", variable = "api00")
  s <- survey::svyby(~api00, ~stype, schools, survey::svymean)
  expect_equal(x$estimate[x$row != "Total"], as.numeric(coef(s)))
  expect_equal(x$se[x$row != "Total"], as.numeric(survey::SE(s)))
})

test_that("each year is its own sample", {
  x <- estimate_table(acs_example, statistic = "mean", variable = "AGEP", design = design_acs(), year = "YEAR")
  expect_equal(x$year, c(2023, 2024))
  alone <- estimate_table(acs_example[acs_example$YEAR == 2024, ], statistic = "mean", variable = "AGEP",
                          design = design_acs())
  expect_equal(x$se[2], alone$se)
  expect_warning(estimate_table(acs_example, statistic = "count", design = design_acs()), "several values of YEAR")
  expect_silent(estimate_table(acs_example, statistic = "count", design = design_acs(), filter = "YEAR == 2024"))
})

test_that("cells where everyone is the same have an exact estimate and a flag", {
  x <- acs24("", rows = "SEX", statistic = "mean", variable = "male", mutate = "male = SEX == 1")
  expect_identical(one(x, "1")$estimate, 1)
  expect_identical(one(x, "1")$se, 0)
  expect_true(one(x, "1")$flag_se_zero)
  expect_true(one(x, "1")$flag_extreme)
})

test_that("missing groups leave their own cells but stay in the total", {
  x <- acs24("", cols = "ENG", statistic = "count")
  in_year <- acs_example$YEAR == 2024
  expect_equal(sum(x$N[x$col != "Total"]), sum(!is.na(acs_example$ENG[in_year])))
  expect_equal(x$N[x$col == "Total"], sum(in_year))
})

test_that("requests that cannot be met give plain messages", {
  expect_error(estimate_table(acs_example, variable = "AGEP"), "Give a design")
  expect_error(acs24("", rows = "SEXX", variable = "AGEP"), "Not in the data: SEXX")
  expect_error(acs24("", variable = "SERIALNO"), "not a number")
  expect_error(acs24("", rows = "SERIALNO", variable = "AGEP"), "different values")
  expect_error(acs24("& AGEP > 200", variable = "AGEP"), "leaves no records")
  expect_error(estimate_table(cps_example, variable = "AGE", design = design_acs()), "not in the data: PWGTP")
  expect_error(acs24("", statistic = "ratio", variable = "AGEP"), "denominator")
  expect_error(acs24("", statistic = "svynothing", variable = "AGEP"), "no function called")
  bad <- acs_example
  bad$PWGTP[1] <- NA
  expect_error(estimate_table(bad, variable = "AGEP", design = design_acs()), "missing for 1 records")
})

test_that("row and column proportions match svymean within each group, and percents are 100 times", {
  rp <- acs24("& AGEP >= 18", rows = "SEX", cols = "SCH", statistic = "row_proportion")
  s <- survey::svyby(~factor(SCH), ~SEX, subset(des, AGEP >= 18), survey::svymean)
  men <- rp[rp$row == "1" & rp$col != "Total", ]
  expect_equal(men$estimate, unname(coef(s)[c("1:factor(SCH)1", "1:factor(SCH)2", "1:factor(SCH)3")]))
  expect_equal(men$se, unname(unlist(survey::SE(s)[1, ])))
  expect_equal(as.vector(tapply(rp$estimate[rp$col != "Total"], rp$row[rp$col != "Total"], sum)), c(1, 1, 1))
  expect_equal(rp$estimate[rp$col == "Total"], c(1, 1, 1))
  expect_equal(unique(rp$variable), "Row proportions")

  cp <- acs24("& AGEP >= 18", rows = "SEX", cols = "SCH", statistic = "col_proportion")
  s2 <- survey::svyby(~factor(SEX), ~SCH, subset(des, AGEP >= 18), survey::svymean)
  public <- cp[cp$col == "2" & cp$row != "Total", ]
  expect_equal(public$estimate, unname(coef(s2)[c("2:factor(SEX)1", "2:factor(SEX)2")]))
  expect_equal(as.vector(tapply(cp$estimate[cp$row != "Total"], cp$col[cp$row != "Total"], sum)), rep(1, 4))

  pc <- acs24("& AGEP >= 18", rows = "SEX", cols = "SCH", statistic = "row_percent")
  expect_equal(pc$estimate, 100 * rp$estimate)
  expect_equal(pc$se, 100 * rp$se)
  expect_equal(pc$ci_upper, 100 * rp$ci_upper)
  expect_equal(pc$rse, rp$rse)
  expect_equal(pc$flag_extreme, rp$flag_extreme)
  expect_true(attr(pc, "percent"))
})

test_that("a share of zero is a cell with N = 0", {
  x <- acs24("", rows = "Kid", cols = "Working", statistic = "row_proportion",
             mutate = "Kid = AGEP < 16, Working = if_else(!is.na(ESR) & ESR %in% c(1, 2, 4, 5), 'yes', 'no')")
  kids_working <- x[x$row == "TRUE" & x$col == "yes", ]
  expect_equal(kids_working$estimate, 0)
  expect_equal(kids_working$N, 0)
})

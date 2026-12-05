test_that("the level formula matches BLS illustration 1.1", {
  # BLS guide, p. 8: 4,000,000 unemployed men, N = 250,000,000
  x <- data.frame(YEAR = 2000, MONTH = 1, WTFINL = c(4e6, 246e6), y = c(1, 0))
  params <- data.frame(group = "Total", also = "", alpha = -6127.75, beta = 0.00003934, f_quarterly = 0.8, f_yearly = 0.6)
  r <- estimate_table(x, statistic = "total", variable = "y",
                      design = design_cps_gvf(params = params, npop = data.frame(year = 2000, npop = 250e6)))
  expect_equal(r$estimate, 4e6)
  expect_equal(r$se, 120796, tolerance = 1e-5)
})

test_that("a yearly proportion follows the formula and the group's parameters", {
  x <- estimate_table(cps_example, cols = "Race", statistic = "mean", variable = "Cert", design = design_cps_gvf(),
                      mutate = "Race = case_when(RACE == 100 ~ 'White', RACE == 200 ~ 'Black', TRUE ~ 'Other'), Cert = PROFCERT == 2")
  w <- cps_example$WTFINL[cps_example$RACE == 100]
  p <- sum(w * (cps_example$PROFCERT[cps_example$RACE == 100] == 2)) / sum(w)
  k <- cps_gvf[cps_gvf$group == "White", ]
  n <- cps_npop$npop[cps_npop$year == 2024]
  white <- as.data.frame(x)[x$col == "White", ]
  expect_equal(white$estimate, p)
  expect_equal(white$weighted_N, sum(w) / 12)
  expect_equal(white$se, k$f_yearly * sqrt((k$alpha + k$beta * n) / (sum(w) / 12) * p * (1 - p)))

  # "Other" has no parameters, so it borrows the row with the highest standard error
  size <- cps_gvf$f_yearly^2 * (cps_gvf$alpha + cps_gvf$beta * n)
  expect_equal(as.data.frame(x)$gvf_group[x$col == "Other"], cps_gvf$group[which.max(size)])
  expect_equal(as.data.frame(x)$gvf_group[x$col == "Total"], "Total")
})

test_that("statistics the function does not cover are refused", {
  d <- design_cps_gvf()
  expect_error(estimate_table(cps_example, statistic = "median", variable = "AGE", design = d), "does not cover")
  expect_error(estimate_table(cps_example, statistic = "mean", variable = "AGE", design = d), "0/1 or TRUE/FALSE")
  later <- transform(cps_example, YEAR = 2050)
  expect_error(estimate_table(later, statistic = "count", design = d), "no population total for 2050")
})

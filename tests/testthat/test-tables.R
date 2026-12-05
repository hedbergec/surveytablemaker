x <- estimate_table(acs_example, rows = c("SEX", "Group"), cols = "ESR", statistic = "mean", variable = "AGEP",
                    mutate = "Group = if_else(AGEP < 40, 'Younger', 'Older')", row_total = "Everyone")

test_that("the grid has the total first in columns and last in rows", {
  g <- as_grid(x)
  expect_equal(names(g), c("row_var", "group", "Total", "1", "3", "6"))
  expect_equal(g$group, c("1", "2", "Older", "Younger", "Everyone"))
  expect_equal(g$Total[5], x$estimate[x$row == "Everyone" & x$col == "Total"])
  expect_equal(as_grid(x, "N")$Total[1], sum(acs_example$SEX == 1))
})

test_that("factor order is kept", {
  y <- estimate_table(acs_example, rows = "Group", statistic = "count",
                      mutate = "Group = factor(if_else(AGEP < 40, 'Younger', 'Older'), levels = c('Younger', 'Older'))")
  expect_equal(as_grid(y)$group, c("Younger", "Older", "Total"))
})

test_that("tables from two samples add up", {
  a <- estimate_table(acs_example, rows = "G", statistic = "mean", variable = "D", mutate = "G = if_else(SEX == 1, 'Men', 'Women'), D = SCHL >= 20")
  b <- estimate_table(cps_example, rows = "G", statistic = "mean", variable = "C", design = design_cps_gvf(),
                      mutate = "G = if_else(SEX == 1, 'Men', 'Women'), C = PROFCERT == 2")
  s <- add_estimates(a, b, "Either")
  expect_equal(nrow(s), 3)
  expect_equal(s$estimate, a$estimate + b$estimate)
  expect_equal(s$se, sqrt(a$se^2 + b$se^2))
  expect_equal(s$rse, s$se / s$estimate)
  expect_error(add_estimates(a, estimate_table(acs_example, statistic = "count")), "cannot be added")
})

test_that("Arizona PUMAs are matched to the boundaries of the survey year", {
  expect_equal(as.character(az_puma_group(c(400, 400, 500, 500), c(2019, 2024, 2021, 2022))),
               c("Coconino", "Gila-Graham-Greenlee", "Yavapai", "Coconino"))
  expect_equal(as.character(az_puma_group(c(700, 1101, 601), c(2019, 2024, 2024), "TrendGeo")),
               rep("Yuma-La Paz-Mohave", 3))
  expect_true(is.na(az_puma_group(99999, 2024)))
  expect_error(az_puma_group(400, 2010), "2012")
})

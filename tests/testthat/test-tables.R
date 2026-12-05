x <- estimate_table(acs_example, rows = c("SEX", "Group"), cols = "ESR", statistic = "mean", variable = "AGEP",
                    design = design_acs(), filter = "YEAR == 2024",
                    mutate = "Group = if_else(AGEP < 40, 'Younger', 'Older')", row_total = "Everyone")

test_that("the grid has the total first in columns and last in rows", {
  g <- as_grid(x)
  in_year <- acs_example$YEAR == 2024
  expect_equal(names(g), c("row_var", "group", "Total", as.character(sort(unique(acs_example$ESR)))))
  expect_equal(g$group, c("1", "2", "Older", "Younger", "Everyone"))
  expect_equal(g$Total[5], x$estimate[x$row == "Everyone" & x$col == "Total"])
  expect_equal(as_grid(x, "N")$Total[1], sum(acs_example$SEX[in_year] == 1))
  expect_equal(as_grid(x, "ci_lower")$Total[5], x$ci_lower[x$row == "Everyone" & x$col == "Total"])
  expect_error(as_grid(x, "N_clusters"), "no N_clusters")
})

test_that("factor order is kept", {
  y <- estimate_table(acs_example, rows = "Group", statistic = "count", design = design_acs(), filter = "YEAR == 2024",
                      mutate = "Group = factor(if_else(AGEP < 40, 'Younger', 'Older'), levels = c('Younger', 'Older'))")
  expect_equal(as_grid(y)$group, c("Younger", "Older", "Total"))
})

test_that("tables from two samples add up, and years can be subtracted", {
  a <- estimate_table(acs_example, rows = "G", statistic = "mean", variable = "D", design = design_acs(),
                      filter = "YEAR == 2024", mutate = "G = if_else(SEX == 1, 'Men', 'Women'), D = SCHL >= 20")
  b <- estimate_table(cps_example, rows = "G", statistic = "mean", variable = "C",
                      design = design_taylor("WTFINL", psu = "CPSID"),
                      mutate = "G = if_else(SEX == 1, 'Men', 'Women'), C = PROFCERT == 2")
  s <- add_estimates(a, b, "Either")
  expect_equal(nrow(s), 3)
  expect_equal(s$estimate, a$estimate + b$estimate)
  expect_equal(s$se, sqrt(a$se^2 + b$se^2))
  expect_equal(s$rse, s$se / s$estimate)
  expect_error(add_estimates(a, estimate_table(acs_example, statistic = "count", design = design_acs(),
                                               filter = "YEAR == 2024")), "cannot be combined")

  older <- estimate_table(acs_example, rows = "G", statistic = "mean", variable = "D", design = design_acs(),
                          filter = "YEAR == 2023", mutate = "G = if_else(SEX == 1, 'Men', 'Women'), D = SCHL >= 20")
  d <- add_estimates(a, older, "Change", operation = "difference")
  expect_equal(d$estimate, a$estimate - older$estimate)
  expect_equal(d$se, sqrt(a$se^2 + older$se^2))
  expect_true(all(is.na(d$year)))
})

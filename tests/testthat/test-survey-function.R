des <- as_survey_design(acs_example[acs_example$YEAR == 2024, ], design_acs())

test_that("a regression matches svyglm, with a test run on it", {
  x <- estimate_survey(acs_example, fun = "svyglm", formula = "Degree ~ Female + AGEP", family = quasibinomial(),
                       design = design_acs(), filter = "YEAR == 2024 & AGEP >= 25",
                       mutate = "Degree = as.numeric(SCHL >= 20)\nFemale = as.numeric(SEX == 2)",
                       then = "regTermTest(fit, ~Female)")
  d <- update(subset(des, AGEP >= 25), Degree = as.numeric(SCHL >= 20), Female = as.numeric(SEX == 2))
  fit <- survey::svyglm(Degree ~ Female + AGEP, design = d, family = quasibinomial())
  main <- x$results[x$results$part == "svyglm", ]
  expect_equal(main$estimate, unname(coef(fit)))
  expect_equal(main$se, unname(survey::SE(fit)))
  expect_equal(main$ci_lower, unname(confint(fit)[, 1]))
  test <- x$results[x$results$part == "then", ]
  expect_equal(test$p_value, as.numeric(survey::regTermTest(fit, ~Female)$p))
  expect_match(paste(x$output$All, collapse = "\n"), "design = des", fixed = TRUE)
  expect_false(any(grepl("SERIALNO", x$output$All)))
})

test_that("tests, tables, quantiles and svyby give tidy rows", {
  chi <- estimate_survey(acs_example, fun = "svychisq", formula = ~SEX + SCH, design = design_acs(), filter = "YEAR == 2024")
  expect_equal(chi$results$p_value, unname(survey::svychisq(~SEX + SCH, des)$p.value))

  tab <- estimate_survey(acs_example, fun = "svytable", formula = ~SEX, design = design_acs(), filter = "YEAR == 2024")
  expect_equal(tab$results$estimate, as.vector(survey::svytable(~SEX, des)))

  q <- estimate_survey(acs_example, fun = survey::svyquantile, formula = ~PINCP, quantiles = c(0.25, 0.5),
                       na.rm = TRUE, design = design_acs(), year = "YEAR")
  expect_equal(q$results$year, c(2023, 2023, 2024, 2024))
  expect_equal(q$results$estimate[3:4],
               as.vector(coef(survey::svyquantile(~PINCP, des, c(0.25, 0.5), na.rm = TRUE))))

  by <- estimate_survey(acs_example, "svyby", formula = ~AGEP, args = "by = ~SEX, FUN = svymean",
                        design = design_acs(), filter = "YEAR == 2024")
  expect_equal(by$results$estimate, unname(coef(survey::svyby(~AGEP, ~SEX, des, survey::svymean))))
})

test_that("mistakes give plain messages", {
  expect_error(estimate_survey(acs_example, "svynothing", design = design_acs()), "no function called")
  expect_error(estimate_survey(acs_example, "svyglm", formula = "Y ~ ", design = design_acs()), "formula is not valid")
  expect_error(estimate_survey(acs_example, "svyglm", formula = "NOPE ~ AGEP", design = design_acs(),
                               filter = "YEAR == 2024"), "svyglm\\(\\) failed")
  expect_error(estimate_survey(acs_example, "svymean", formula = ~AGEP, design = design_acs(), filter = "YEAR == 2024",
                               then = "nope(fit)"), "`then` failed")
})

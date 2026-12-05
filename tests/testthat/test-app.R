test_that("the app makes, keeps and adds tables", {
  templates <- surveytablemaker:::table_templates()
  shiny::testServer(surveytablemaker:::app_server, {
    use <- function(t, source, rows_use = t$rows_use) {
      session$setInputs(source = source, paths = "", load = stats::runif(1))
      session$setInputs(
        design = t$design, year_var = "YEAR", row_code = t$rows, col_code = t$cols, stat_code = t$stat,
        rows = rows_use, cols = "RaceEth", variable = t$stat_use, filter = t$filter, statistic = "mean",
        row_total = "Arizona Total", col_total = "Total", title = t$label
      )
      session$setInputs(run = stats::runif(1))
    }

    use(templates$academic, "example_acs")
    expect_s3_class(state$result, "survey_estimates")
    direct <- estimate_table(
      acs_example, rows = "County", cols = "RaceEth", statistic = "mean", variable = "AABetter",
      filter = templates$academic$filter, row_total = "Arizona Total",
      mutate = paste(templates$academic$rows, templates$academic$cols, templates$academic$stat, sep = ",\n")
    )
    expect_equal(state$result$estimate, direct$estimate)
    expect_equal(state$result$se, direct$se)
    expect_match(output$script, "estimate_table(", fixed = TRUE)
    session$setInputs(main_name = "Degree", main_keep = 1)

    session$setInputs(check = 1)
    expect_equal(state$check$total, nrow(acs_example))

    use(templates$certificate, "example_cps")
    session$setInputs(main_name = "Certificate", main_keep = 2)
    expect_equal(names(state$saved), c("Degree", "Certificate"))

    session$setInputs(sum_a = "Degree", sum_b = "Certificate", sum_label = "Either", add = 1)
    expect_equal(state$saved$Either$estimate,
                 add_estimates(state$saved$Degree, state$saved$Certificate)$estimate)
  })
})

test_that("saving writes the workbook and the script", {
  folder <- tempfile()
  dir.create(folder)
  shiny::testServer(surveytablemaker:::app_server, {
    session$setInputs(source = "example_acs", paths = "", load = 1, design = "acs")
    session$setInputs(year_var = "YEAR", row_code = "", col_code = "", stat_code = "", rows = "SEX", statistic = "count",
                      filter = "", row_total = "Total", col_total = "Total", title = "People")
    session$setInputs(run = 1)
    session$setInputs(main_folder = folder, main_file = "people", main_write = 1)
    expect_setequal(list.files(folder), c("people.xlsx", "people.R"))
  })
})

test_that("every template runs on the made-up data", {
  for (t in surveytablemaker:::table_templates()) {
    data <- if (t$design == "acs") acs_example else cps_example
    design <- if (t$design == "acs") design_acs() else design_cps_gvf()
    x <- estimate_table(data, rows = t$rows_use, cols = names(parse_mutate(t$cols)), statistic = "mean",
                        variable = t$stat_use, design = design, filter = t$filter, row_total = t$row_total,
                        mutate = paste(t$rows, t$cols, t$stat, sep = ",\n"))
    expect_true("Arizona Total" %in% x$row)
  }
})

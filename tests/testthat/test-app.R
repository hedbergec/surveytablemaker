test_that("the app loads, prepares, makes and combines tables", {
  shiny::testServer(surveytablemaker:::app_server, {
    session$setInputs(source = "example_acs", paths = "", load = 1)
    expect_equal(nrow(state$data), nrow(acs_example))

    # Step 2: create a variable and keep two states
    session$setInputs(prep_code = "# state names\nState = if_else(STATE == 4, 'AZ', 'CA')", prep_filter = "STATE %in% c(4, 6)",
                      prep_select = character(), prep_apply = 1)
    expect_equal(nrow(state$prepared), sum(acs_example$STATE %in% c(4, 6)))
    expect_match(output$prep_script, "State = if_else", fixed = TRUE)

    # Step 3: a table
    session$setInputs(design = "acs", year_var = "YEAR", row_code = "", col_code = "", tay_lonely = "",
                      stat_code = "Degree = as.numeric(SCHL >= 20)", rows = "State", cols = "SEX", variable = "Degree",
                      filter = "AGEP >= 25", statistic = "mean", row_total = "Total", col_total = "Total",
                      title = "Degrees", conf = 95, ci_method = "wald", years = character())
    session$setInputs(run = 1)
    expect_s3_class(state$result, "survey_estimates")
    prepared <- apply_subset(apply_mutate(acs_example, "State = if_else(STATE == 4, 'AZ', 'CA')"), "STATE %in% c(4, 6)")
    direct <- estimate_table(prepared, rows = "State", cols = "SEX", statistic = "mean", variable = "Degree",
                             design = design_acs(), year = "YEAR", filter = "AGEP >= 25",
                             mutate = "Degree = as.numeric(SCHL >= 20)")
    expect_equal(state$result$estimate, direct$estimate)
    expect_equal(state$result$se, direct$se)
    expect_match(output$script, "# state names", fixed = TRUE)
    session$setInputs(main_name = "Degree", main_keep = 1)

    session$setInputs(check = 1)
    expect_equal(state$check$total, nrow(prepared))

    session$setInputs(stat_code = "Old = as.numeric(AGEP >= 65)", variable = "Old", run = 2)
    session$setInputs(main_name = "Old", main_keep = 2)
    session$setInputs(sum_a = "Degree", sum_b = "Old", sum_label = "Difference", sum_op = "difference", add = 1)
    expect_equal(state$saved$Difference$estimate, state$saved$Degree$estimate - state$saved$Old$estimate)

    # Step 4: any survey function
    session$setInputs(fn = "svyglm", fn_formula = "Degree ~ AGEP", fn_args = "family = quasibinomial()",
                      fn_code = "Degree = as.numeric(SCHL >= 20)", fn_filter = "AGEP >= 25", fn_then = "",
                      fn_years = "2024", fn_conf = 95, fn_run = 1)
    expect_s3_class(state$fn_result, "survey_result")
    expect_equal(nrow(state$fn_result$results), 2)
    expect_match(output$fn_script, "estimate_survey(", fixed = TRUE)
  })
})

test_that("a Taylor design is set from the inputs, and saving writes the workbook and the script", {
  folder <- tempfile()
  dir.create(folder)
  shiny::testServer(surveytablemaker:::app_server, {
    session$setInputs(source = "example_cps", paths = "", load = 1)
    session$setInputs(design = "taylor", tay_weight = "WTFINL", tay_psu = "CPSID", tay_strata = character(),
                      tay_fpc = character(), tay_nest = TRUE, tay_lonely = "", year_var = "",
                      row_code = "", col_code = "", stat_code = "", rows = "SEX", statistic = "count", filter = "",
                      row_total = "Total", col_total = "Total", title = "People", conf = 95, ci_method = "wald",
                      years = character())
    session$setInputs(run = 1)
    expect_equal(state$result$N_clusters[state$result$row == "Total"], length(unique(cps_example$CPSID)))
    session$setInputs(main_folder = folder, main_file = "people", main_write = 1)
    expect_setequal(list.files(folder), c("people.xlsx", "people.R"))
  })
})

test_that("Browse puts the folder chosen in the box, which starts at Documents", {
  expect_true(dir.exists(surveytablemaker:::documents_folder()))
  updated <- NULL
  local_mocked_bindings(choose_folder = function(start) "/chosen/folder")
  local_mocked_bindings(updateTextInput = function(session, inputId, label = NULL, value = NULL, ...) {
    updated <<- list(id = inputId, value = value)
  }, .package = "shiny")
  shiny::testServer(surveytablemaker:::app_server, {
    session$setInputs(prep_folder = surveytablemaker:::documents_folder(), prep_browse = 1)
    expect_equal(updated, list(id = "prep_folder", value = "/chosen/folder"))
  })

  updated <- NULL
  local_mocked_bindings(choose_folder = function(start) NULL)
  shiny::testServer(surveytablemaker:::app_server, {
    session$setInputs(prep_folder = "~", prep_browse = 1)
    expect_null(updated)
  })
})

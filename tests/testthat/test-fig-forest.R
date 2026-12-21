# The forest plot from the figure's own ARD (tflplanner #293 phase 6): the
# analyses the design brings, the ARD they make, the pieces that draw it.

test_that("tfl_fig_forest_analyses() gives the rows of the figure's own ARD definition", {
  an <- tfl_fig_forest_analyses("ADTTE", "OS", "FASFL", "TRT01P", c("SEX", "AGEGR1"))
  expect_named(an, c("analysis_data", "analyses"))
  # <data>_<population>_<param>, the population without its flag's FL
  expect_identical(an$analysis_data$data_id, "adtte_fas_os")
  expect_identical(tfl_fig_forest_analyses(pop = "SAF")$analysis_data$data_id, "adtte_saf_os")
  expect_identical(an$analysis_data$add, "SEX | AGEGR1")
  expect_identical(an$analysis_data$where, "PARAMCD == \"OS\"")
  expect_identical(an$analyses$analysis_id, c("HR", "HR_SEX", "HR_AGEGR1"))
  expect_true(all(an$analyses$method == "custom"))
  # the model under a name, the event written as the KM figures write it
  # (the subjects the model leaves out are counted in a warning first)
  expect_match(an$analyses$code[1], "n_no_arm <- sum(is.na(data$TRT01P))",
               fixed = TRUE)
  expect_match(an$analyses$code[1], "n_no_time <- ", fixed = TRUE)
  expect_true(endsWith(an$analyses$code[1], paste0(
    "cox <- survival::coxph(survival::Surv(AVAL, CNSR == 0) ~ TRT01P, data = data)
",
    "cardx::ard_regression(cox, exponentiate = TRUE)")))
  # (a blank or missing subgroup value is no subgroup)
  expect_match(an$analyses$code[2], "  dplyr::filter(data, !is.na(SEX)),
  .strata = SEX,
  .f = ~ cardx::ard_regression(",
               fixed = TRUE)
  # one string of subgroups reads the same; none: the overall only
  expect_identical(tfl_fig_forest_analyses(subgroups = "SEX, AGEGR1")$analyses$analysis_id,
                   an$analyses$analysis_id)
  expect_identical(tfl_fig_forest_analyses(subgroups = character())$analyses$analysis_id, "HR")
  expect_true(is.na(tfl_fig_forest_analyses(subgroups = character())$analysis_data$add))
})

test_that("the analyses make an ARD whose hazard ratios are coxph()'s, overall and by subgroup", {
  skip_on_cran()
  skip_if_not_installed("cardx")
  skip_if_not_installed("survival")
  adam <- exact_data()
  dir <- exact_dir(adam)
  an <- tfl_fig_forest_analyses("ADTTE", unique(adam$ADTTE$PARAMCD)[1], "SAF", "TRTA", "SEX")
  S <- .ard_spec_sheets
  sh <- function(rows, cols) exact_sheet(lapply(seq_len(nrow(rows)), function(i)
    c(list(output_id = "F1"), as.list(rows[i, ]))), cols)
  sp <- tfl_ard_spec(list(
    study = exact_sheet(list(list(key = "id", value = "USUBJID")), S$study),
    datasets = exact_sheet(list(list(dataset = "ADSL", path = "adam/ADSL.rds"),
                                list(dataset = "ADTTE", path = "adam/ADTTE.rds")), S$datasets),
    populations = exact_sheet(list(list(population_id = "SAF", dataset = "ADSL",
                                        where = "SAFFL == \"Y\"")), S$populations),
    analysis_data = sh(an$analysis_data, S$analysis_data),
    analyses = sh(an$analyses, S$analyses)))
  ard <- suppressMessages(suppressWarnings(tfl_build_ard(sp, dir = dir, save = FALSE)))
  expect_setequal(unique(ard$analysis_id), c("HR", "HR_SEX"))
  # the numbers are the model's
  adsl <- adam$ADSL
  d <- adam$ADTTE[adam$ADTTE$PARAMCD == unique(adam$ADTTE$PARAMCD)[1], ]
  d <- d[d$USUBJID %in% adsl$USUBJID[adsl$SAFFL == "Y"], ]
  d$SEX <- adsl$SEX[match(d$USUBJID, adsl$USUBJID)]
  fit <- survival::coxph(survival::Surv(AVAL, CNSR == 0) ~ TRTA, data = d)
  hr <- ard[ard$analysis_id == "HR" & ard$stat_name == "estimate", ]
  expect_equal(sort(unname(unlist(hr$stat)))[-1], sort(unname(exp(coef(fit)))), tolerance = 1e-6)
  f <- d[d$SEX == "F", ]
  fit_f <- survival::coxph(survival::Surv(AVAL, CNSR == 0) ~ TRTA, data = f)
  hr_f <- ard[ard$analysis_id == "HR_SEX" & ard$stat_name == "estimate" &
                vapply(ard$group1_level, function(v) identical(as.character(v), "F"), NA), ]
  expect_equal(sort(unname(unlist(hr_f$stat)))[-1], sort(unname(exp(coef(fit_f)))), tolerance = 1e-6)
})

test_that("text_column: its columns, a panel at the right; not with one below", {
  expect_identical(.text_columns("N = n_obs | Hazard ratio (95% CI) = txt"),
                   c(N = "n_obs", "Hazard ratio (95% CI)" = "txt"))
  expect_identical(.text_columns("txt"), c(txt = "txt"))
  expect_error(.text_columns(""), "columns")
  pieces <- tfl_fig_parts()
  expect_true("text_column" %in% pieces$piece[pieces$section == "layers"])
  expect_true("errorbar_h" %in% pieces$piece[pieces$section == "layers"])
  d <- tfl_fig_template("forest_hr", group = "TRT01P")
  d$layers <- c(d$layers, list(list(layer = "n_table", data = "est", x = "y", group = "TRT01P")))
  expect_error(tfl_fig_design_code(d, "F1", save = FALSE), "below it or at its right, not both")
})

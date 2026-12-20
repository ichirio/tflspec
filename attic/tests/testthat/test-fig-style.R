# Moved out of tests/testthat/test-fig-style.R (attic).

# tflspec's adtte: ggsurvfit's, attached by an earlier test, has no TRT01A
# (under devtools::test() the helpers' copy is behind it)
adtte <- tflspec::adtte

test_that("the generators take their defaults from the style", {
  code <- paste(tfl_fig_km(style = "single_arm"), collapse = "\n")
  expect_match(code, 'linetype = "dashed"', fixed = TRUE)
  expect_match(code, "add_censor_mark(shape = 3, size = 3, stroke = 0.6", fixed = TRUE)
  wf <- paste(tfl_fig_waterfall(), collapse = "\n")
  expect_match(wf, "geom_col(width = 0.8)", fixed = TRUE)
  expect_match(wf, "hjust = -0.3, size = 3.7", fixed = TRUE)

  # a company's style wins
  s <- tfl_fig_style()
  s$settings$value[s$settings$key == "censor_size"] <- "2.5"
  s$colors$colour[s$colors$palette == "response" & s$colors$value == "CR"] <- "#00AA00"
  old <- options(tflspec.fig_style = s)
  on.exit(options(old), add = TRUE)
  expect_match(paste(tfl_fig_km(style = "single_arm"), collapse = "\n"),
               "size = 2.5", fixed = TRUE)
  expect_equal(tfl_fig_palettes()$response[["CR"]], "#00AA00")
})

test_that("the KM number at risk can come from the table's ARD", {
  skip_if_not_installed("cardx")
  skip_if_not_installed("ggsurvfit")
  skip_if_not_installed("patchwork")
  adam <- tfl_example_adam()
  adtte <- adam$ADTTE
  adtte <- adtte[adtte$PARAMCD == "OS" & adtte$FASFL == "Y", ]
  times <- seq(0, 24, by = 6) * 30.4375
  km_table_ard <- cardx::ard_survival_survfit(
    survival::survfit(survival::Surv(AVAL, CNSR == 0) ~ TRT01P, data = adtte),
    times = times)
  code <- paste(tfl_fig_km(adam, param = "OS", ard = "km_table_ard", x_max = 24,
                      x_by = 6), collapse = "\n")
  expect_match(code, "km_ard  <- km_table_ard", fixed = TRUE)
  # (the ARD's times in AVAL's own unit, converted as the curve's)
  expect_match(code, 'tte_time(data.frame(AVAL = risk_df$time, AVALU = km_unit), "months")', fixed = TRUE)
  run <- function(ard) {
    e <- new.env()
    e$adtte <- adam$ADTTE
    e$ADTTE <- adam$ADTTE
    e$km_table_ard <- ard
    e$output_path <- tempdir()
    w <- character()
    withCallingHandlers(
      suppressMessages(eval(parse(text = sub('file.path("output", "km.png")',
                                             'file.path(tempdir(), "km.png")',
                                             code, fixed = TRUE)), envir = e)),
      warning = function(x) { w <<- c(w, conditionMessage(x)); invokeRestart("muffleWarning") })
    w
  }
  expect_false(any(grepl("Figure check", run(km_table_ard))))
  bad <- km_table_ard
  i <- which(bad$stat_name == "n.risk")[3]
  bad$stat[[i]] <- bad$stat[[i]] + 1
  expect_true(any(grepl("Figure check: the number at risk", run(bad))))
})

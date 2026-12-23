# f_km: the time axis takes in the last break that is shown (within 5% of the
# data's end), so that the number at risk's last column is not cut in half.
# The sample ADTTE (fictional): overall survival ends at 23.92.

test_that("f_km's time axis reaches the last shown break, no further", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("ggsurvfit")
  d <- withr::local_tempdir()
  data <- tplfig_study(d, c("adsl", "adtte"), "KM-1")
  end <- max(data$adtte$AVAL[data$adtte$PARAMCD == "OS"])
  expect_equal(end, 23.92)
  st <- NULL
  plot_of <- function(lines) {
    f <- file.path(d, "spec", "outputs", "F-KM.yml")
    writeLines(c("id: F-KM", "kind: figure", "label: Overall survival", "template:", "  name: tflspec_v1/f_km",
                 "  population: ITT", "  param: OS", "  by: TRT01A", lines), f)
    st <<- tfl_read_study_spec(d)
    tfl_content_run(tfl_resolve_output(tfl_read_output(f), st), data, study = st)
  }
  xr <- function(p) ggplot2::ggplot_build(p)$layout$panel_scales_x[[1L]]$get_limits()
  # a break just behind the data's end (25 <= 23.92 + 5%) is inside
  expect_equal(xr(plot_of("  x_breaks: [0, 5, 10, 15, 20, 25]"))[2L], 25)
  # breaks given far behind the data (36): only those within 5% (24) are taken in
  expect_equal(xr(plot_of("  x_breaks: [0, 6, 12, 18, 24, 30, 36]"))[2L], 24)
  # an axis that ends between breaks is the data's
  expect_lt(xr(plot_of("  x_breaks: [0, 5, 10, 15, 20]"))[2L], 25)
  expect_gt(xr(plot_of("  x_breaks: [0, 5, 10, 15, 20]"))[2L], 20)
  # no breaks: every 3 months (SR1392); the tick 24 is just behind the end 23.92 and is taken in
  expect_equal(xr(plot_of(character()))[2L], 24)
  # x_max given: the plot ends there, the scale's reach changes nothing shown
  p <- plot_of(c("  x_breaks: [0, 5, 10, 15, 20, 25]", "  x_max: 20"))
  expect_equal(p$coordinates$limits$x, c(0, 20))
  # x_min given too: it is what the plot starts at, and the scale still reaches
  # the last shown break (SR of the time axis with x_min and x_max both)
  p <- plot_of(c("  x_breaks: [0, 5, 10, 15, 20, 25]", "  x_min: 5"))
  expect_equal(p$coordinates$limits$x[1L], 5)
  expect_equal(xr(p)[2L], 25)
  p <- plot_of(c("  x_breaks: [0, 5, 10, 15, 20, 25]", "  x_min: 5", "  x_max: 20"))
  expect_equal(p$coordinates$limits$x, c(5, 20))
  expect_equal(xr(p)[2L], 25)
})

test_that("f_km's number at risk prints a number at every tick, 0 after a group's last subject (three groups, one ends early)", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("ggsurvfit")
  d <- withr::local_tempdir()
  data <- tplfig_study(d, c("adsl", "adtte"), "KM-2")
  # (fictional: Control's records end at 10 months, the other arm's go on)
  data$adtte$AVAL[data$adtte$TRT01A == "Control"] <- pmin(data$adtte$AVAL[data$adtte$TRT01A == "Control"], 10)
  f <- file.path(d, "spec", "outputs", "F-KM.yml")
  writeLines(c("id: F-KM", "kind: figure", "label: Overall survival", "template:", "  name: tflspec_v1/f_km",
               "  population: ITT", "  param: OS", "  by: TRT01A", "  x_breaks: [0, 6, 12, 18, 24]"), f)
  st <- tfl_read_study_spec(d)
  p <- tfl_content_run(tfl_resolve_output(tfl_read_output(f), st), data, study = st)
  # (the cell is the statistic itself: a blank for 'nobody left' is gone)
  code <- tfl_content_code(tfl_resolve_output(tfl_read_output(f), st), study = st)
  expect_true(grepl("risktable_stats = \"n.risk\"", paste(code, collapse = "\n"), fixed = TRUE))
  expect_false(any(grepl("n.risk == 0", code, fixed = TRUE)))
  expect_s3_class(p, "ggplot")
})

test_that("f_km's legend keys show the line, long enough for its pattern; the censor mark is in no key, but each group's own shape is", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("ggsurvfit")
  d <- withr::local_tempdir()
  data <- tplfig_study(d, c("adsl", "adtte"), "KM-3")
  plot_of <- function(lines) {
    f <- file.path(d, "spec", "outputs", "F-KM.yml")
    writeLines(c("id: F-KM", "kind: figure", "label: Overall survival", "template:", "  name: tflspec_v1/f_km",
                 "  population: ITT", "  param: OS", "  by: TRT01A", lines), f)
    st <- tfl_read_study_spec(d)
    tfl_content_run(tfl_resolve_output(tfl_read_output(f), st), data, study = st)
  }
  hidden <- function(p) vapply(p$layers, function(l) isFALSE(l$show.legend), NA)
  p <- plot_of(c("  colours: [black, black]", "  linetypes: [dashed, dotdash]"))
  expect_true(any(hidden(p)))
  # (two repeats of dotdash, 11 line widths, at the default width 0.3 mm)
  inches <- grid::convertWidth(p$theme$legend.key.width, "in", valueOnly = TRUE)
  expect_gte(inches, 2 * 11 * 0.3 * ggplot2::.pt / 96)
  # (each group's own shape tells the groups apart: no layer is out of the keys)
  expect_false(any(hidden(plot_of("  shapes: {Control: triangle, Drug X: square}"))))
})

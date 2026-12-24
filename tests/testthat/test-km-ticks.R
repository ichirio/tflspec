# The time axis's ticks follow the time unit when `x_breaks` is not given
# (SR1392, 3-14-7-5): one helper, time_breaks(), for f_km, f_km_fn, sample_km_fn
# and sample_km_hybrid; the number at risk stands at the axis's own ticks.
# The sample ADTTE (fictional): overall survival ends at 23.92 months.

tb <- function(unit, end, ...) tflspec:::.fig_helpers_env()$time_breaks(unit, end, ...)

test_that("time_breaks(): the usual step by the unit, a longer one past 12 steps, a finer one on a short axis", {
  expect_equal(tb("months", 24), seq(0, 24, 3))
  # 12 steps drawn are still by 3: 36, and 36.4 (the tick within 5% is 36)
  expect_equal(tb("months", 36), seq(0, 36, 3))
  # a tick just behind the end is taken in (24 <= 23.5 + 5%)
  expect_equal(tb("months", 23.5), seq(0, 24, 3))
  expect_equal(tb("months", 36.4), seq(0, 36, 3))
  expect_equal(tb("months", 37.1), seq(0, 36, 3))
  # from about 37.15 the tick 39 is taken in by the 5% reach, and it makes 13 steps: by 6
  expect_equal(tb("months", 37.3), seq(0, 36, 6))
  expect_equal(tb("months", 39), seq(0, 36, 6))
  expect_equal(tb("months", 39.1), seq(0, 36, 6))
  expect_equal(tb("months", 72), seq(0, 72, 6))
  expect_equal(tb("months", 74), seq(0, 72, 6))
  expect_equal(tb("months", 76), seq(0, 72, 12))
  # a short axis: shorter than two usual steps
  expect_equal(tb("months", 5), 0:5)
  expect_equal(tb("months", 5.9), 0:6)
  expect_equal(tb("months", 6), seq(0, 6, 3))
  expect_equal(tb("weeks", 5), 0:5)
  expect_equal(tb("weeks", 7.9), seq(0, 8, 2))
  expect_equal(tb("weeks", 8), seq(0, 8, 4))
  expect_equal(tb("weeks", 48), seq(0, 48, 4))
  expect_equal(tb("weeks", 52), seq(0, 48, 8))
  expect_equal(tb("years", 1.5), seq(0, 1.5, 0.5))
  expect_equal(tb("years", 2), 0:2)
  expect_equal(tb("years", 12), 0:12)
  expect_equal(tb("years", 15), seq(0, 14, 2))
  expect_equal(tb("days", 84), seq(0, 84, 7))
  expect_equal(tb("days", 100), seq(0, 98, 14))
  # a unit the rule does not know: ggplot2's own ticks (waiver), as before
  expect_s3_class(tb("fortnights", 24), "waiver")
})

test_that("time_breaks(): the shown range counts: x_max, and an axis that starts after 0", {
  # x_max: ticks up to it, whatever the data's end; the step by the shown range
  expect_equal(tb("months", 23.9, NULL, 36), seq(0, 36, 3))
  expect_equal(tb("months", 23.9, NULL, 40), seq(0, 36, 6))
  expect_equal(tb("months", 23.9, NULL, 4), 0:4)
  # x_min > 0: multiples of the step, from the first one after it
  expect_equal(tb("months", 30, 7), seq(9, 30, 3))
  expect_equal(tb("months", 30, 6, 20), seq(6, 18, 3))
})

km_plot <- function(template, end = NULL, lines = character(), risk = TRUE) {
  d <- withr::local_tempdir(.local_envir = parent.frame())
  data <- tplfig_study(d, c("adsl", "adtte"), "KM-1")
  if (length(end)) {
    # (the report reads the study's file: the time stretched to end at `end`)
    data$adtte$AVAL <- data$adtte$AVAL * end / 23.92
    haven::write_xpt(data$adtte, file.path(d, "adam", "adtte.xpt"), version = 5)
  }
  f <- file.path(d, "spec", "outputs", "F-KM.yml")
  writeLines(c("id: F-KM", "kind: figure", "label: Overall survival", "template:",
               paste0("  name: tflspec_v1/", template), "  population: ITT",
               if (template %in% c("f_km", "f_km_fn")) "  param: OS",
               # (the legend's N reads the study ARD: not built here)
               if (template == "f_km_fn") "  legend_n: false", "  by: TRT01A", lines), f)
  st <- tfl_read_study_spec(d)
  tfl_content_run(tfl_resolve_output(tfl_read_output(f), st), data, study = st)
}
axis_ticks <- function(p) as.numeric(stats::na.omit(ggplot2::ggplot_build(p)$layout$panel_params[[1L]]$x$breaks))
# the times the number at risk is drawn at: what ggsurvfit resolves (the scale's built breaks
# when `times` is not given) and hands to its table builder
risk_times <- function(p) {
  got <- NULL
  orig <- getFromNamespace(".create_list_of_gg_risk_tables", "ggsurvfit")
  testthat::local_mocked_bindings(
    .create_list_of_gg_risk_tables = function(df_times, risktable_stats, times, ...) {
      got <<- times
      orig(df_times, risktable_stats, times, ...)
    }, .package = "ggsurvfit")
  invisible(ggsurvfit::ggsurvfit_build(p))
  sort(as.numeric(got))
}
# the end of the curves as drawn (the stretched data's own)
data_end <- function(p) max(ggplot2::layer_data(p, 1L)$x, na.rm = TRUE)
limit_end <- function(p) max(ggplot2::ggplot_build(p)$layout$panel_scales_x[[1L]]$get_limits())

skip_km <- function() {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("ggsurvfit")
}

test_that("f_km: the axis and the number at risk stand at the same ticks, by the unit", {
  skip_km()
  for (end in c(5, 12, 24, 36.4, 37.3, 40)) {
    p <- km_plot("f_km", end)
    b <- tb("months", data_end(p))
    b <- b[b <= limit_end(p)]
    expect_equal(axis_ticks(p), b, info = paste("end", end))
    expect_equal(risk_times(p), axis_ticks(p), info = paste("risk table, end", end))
  }
})

test_that("f_km: x_max gives the shown range (the axis starts at 0); x_breaks given are as written", {
  skip_km()
  p <- km_plot("f_km", 24, "  x_max: 36")
  expect_equal(axis_ticks(p), seq(0, 36, 3))
  expect_equal(risk_times(p), seq(0, 36, 3))
  p <- km_plot("f_km", 24, "  x_breaks: [0, 5, 10, 15, 20, 25]")
  expect_equal(axis_ticks(p), seq(0, 25, 5))
  expect_equal(risk_times(p), seq(0, 25, 5))
})

test_that("f_km_fn, sample_km_fn, sample_km_hybrid: the same ticks as f_km", {
  skip_km()
  for (end in c(12, 36.4, 40)) {
    pf <- km_plot("f_km_fn", end)
    want <- tb("months", data_end(pf))
    # (its axis ends at the data and shows what the 3% margin holds)
    expect_equal(axis_ticks(pf), want[want <= data_end(pf) * 1.03], info = paste("f_km_fn, end", end))
    for (tp in c("sample_km_fn", "sample_km_hybrid")) {
      p <- km_plot(tp, end)
      want <- tb("months", data_end(p))
      expect_equal(axis_ticks(p), want[want <= limit_end(p)],
                   info = paste(tp, "end", end))
      expect_equal(risk_times(p), axis_ticks(p), info = paste(tp, "risk table, end", end))
    }
  }
  p <- km_plot("sample_km_hybrid", 24, "  x_breaks: [0, 5, 10, 15, 20, 25]")
  expect_equal(axis_ticks(p), seq(0, 25, 5))
  expect_equal(risk_times(p), seq(0, 25, 5))
  p <- km_plot("f_km_fn", 24, "  x_breaks: [0, 8, 16, 24]")
  expect_equal(axis_ticks(p), c(0, 8, 16, 24))
})

test_that("a program written new never calls time_breaks() without fig_setup.R defining it", {
  # (SR1392) the figure programs source programs/tfl/fig_setup.R, which is written from the
  # package each time (a save, a batch run): an older file gets the helper at the next one
  code <- tfl_fig_setup_code()
  expect_true(any(grepl("^time_breaks <- function", code)))
  fx <- file.path("fixtures", "programs-family", "out", "sample", "tfl", "F-14-2-3.R")
  skip_if_not(file.exists(fx))
  prog <- readLines(fx, warn = FALSE)
  expect_true(any(grepl("time_breaks(", prog, fixed = TRUE)))
  expect_true(any(grepl("fig_setup.R", prog, fixed = TRUE)))
  # the step depends on the shown range alone: the curves' end (or x_max), not the group order,
  # and no KM figure template has page_by: a figure is one axis (a table's pages are rows)
  for (t in c("f_km", "f_km_fn", "sample_km_fn", "sample_km_hybrid")) {
    y <- yaml::read_yaml(system.file("series", "tflspec_v1", "templates", paste0(t, ".yml"), package = "tflspec"))
    expect_false("page_by" %in% names(y$args), info = t)
  }
})

test_that("SR1259 f_km has no x_min (the time axis starts at 0): a report that writes it stops, naming it", {
  skip_km()
  e <- tryCatch(km_plot("f_km", 24, "  x_min: 6"), error = conditionMessage)
  expect_type(e, "character")
  expect_match(e, "x_min", fixed = TRUE)
  expect_match(e, "f_km", fixed = TRUE)
  # without it the axis starts at 0
  expect_equal(axis_ticks(km_plot("f_km", 24)), seq(0, 24, 3))
})

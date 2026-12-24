# Rows of chapter 3 that no test named (f_km, the km samples): one basic
# check each, on the sample data (fictional).

rk_report <- function(template, ...) {
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f), add = TRUE)
  writeLines(c("id: F-9", "kind: figure", "label: KM", "template:",
               paste0("  name: tflspec_v1/", template), "  population: FAS",
               "  by: TRT01P", "  param: OS", ...), f)
  .series_read_yaml(f)
}

rk_cards <- function(o) vapply(o$content, function(it) .schema_fn_name(it$fn), "")

rk_plot <- function(lines = character()) {
  d <- withr::local_tempdir(.local_envir = parent.frame())
  data <- tplfig_study(d, c("adsl", "adtte"), "KM-1")
  f <- file.path(d, "spec", "outputs", "F-KM.yml")
  writeLines(c("id: F-KM", "kind: figure", "label: Overall survival", "template:",
               "  name: tflspec_v1/f_km", "  population: ITT", "  param: OS",
               "  by: TRT01A", lines), f)
  st <- tfl_read_study_spec(d)
  tfl_content_run(tfl_resolve_output(tfl_read_output(f), st), data, study = st)
}

# the curve's y at the start, from the first layer that has the time 0
rk_start_y <- function(p) {
  b <- ggplot2::ggplot_build(p)
  for (i in seq_along(b$data)) {
    dd <- b$data[[i]]
    if (all(c("x", "y") %in% names(dd)) && any(dd$x == 0)) return(sort(unique(dd$y[dd$x == 0])))
  }
  NULL
}

test_that("SR0809 f_km draws the groups' Kaplan-Meier curves, survival or cumulative", {
  skip_on_cran()
  for (p in c("ggsurvfit", "survival", "haven")) skip_if_not_installed(p)
  s <- rk_plot()
  expect_s3_class(s, "ggplot")
  expect_equal(rk_start_y(s), 1)
  r <- rk_plot("  y_type: risk")
  expect_s3_class(r, "ggplot")
  expect_equal(rk_start_y(r), 0)
})

test_that("SR0810 f_km extends page_standard and style_figure and draws with the study's figure style", {
  d <- file.path(tfl_series_dir("tflspec_v1"), "templates")
  expect_identical(.series_read_yaml(file.path(d, "f_km.yml"))$extends, c("page_standard", "style_figure"))
  o <- tfl_template_resolve(rk_report("f_km"), study = list(settings = list()))
  cards <- rk_cards(o)
  expect_true(all(c("theme_tfl", "scale_colour_tfl") %in% cards))
  # the km rows of the figure style are in the series
  fs <- .series_read_yaml(file.path(d, "style_figure.yml"))$figure_style
  km <- unlist(lapply(fs$settings, function(r) if (identical(r$type, "km")) r$key))
  expect_true(all(c("censor_shape", "median_linetype") %in% km))
})

test_that("SR0857 sample_km_hybrid is f_km with the legend's derive and theme card replaced by sample_km_legend_theme", {
  st <- list(settings = list())
  a <- tfl_template_resolve(rk_report("f_km"), study = st)
  h <- tfl_template_resolve(rk_report("sample_km_hybrid"), study = st)
  ca <- rk_cards(a)
  ch <- rk_cards(h)
  expect_identical(sum(ch == "sample_km_legend_theme"), 1L)
  expect_identical(length(ch), length(ca))
  # every other card is f_km's (by function; the model's call is written in the ggsurvfit card)
  k <- which(ch != "sample_km_legend_theme")
  expect_identical(ch[k], ca[k])
  expect_identical(h$data, a$data)
})

test_that("SR0156 the figure's groups are in the order the table's rule gives: the study's list, else the number variable's", {
  skip_on_cran()
  for (p in c("ggsurvfit", "survival", "haven", "patchwork")) skip_if_not_installed(p)
  legend <- function(setup = NULL) {
    d <- withr::local_tempdir(.local_envir = parent.frame())
    data <- tplfig_study(d, c("adsl", "adtte"), "KM-1")
    if (!is.null(setup)) setup(d)
    f <- file.path(d, "spec", "outputs", "F-KM.yml")
    writeLines(c("id: F-KM", "kind: figure", "label: Overall survival", "template:",
                 "  name: tflspec_v1/f_km", "  population: ITT", "  param: OS", "  by: TRT01A"), f)
    st <- tfl_read_study_spec(d)
    p <- tfl_content_run(tfl_resolve_output(tfl_read_output(f), st), data, study = st)
    sub("\\s*\\(N=.*$", "", kc_drawn_colours(p)$labels)
  }
  arms <- c("Drug X", "Control")
  base <- legend()
  expect_setequal(base, arms)
  rev_arms <- rev(base)
  got <- legend(function(d) define_levels_set(d, list(list(dataset = "ADSL", variable = "TRT01A", values = rev_arms))))
  expect_identical(got, rev_arms)
})

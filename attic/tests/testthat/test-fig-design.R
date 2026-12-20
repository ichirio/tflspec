# Moved out of tests/testthat/test-fig-design.R (attic).

test_that("a figure's group has no default: a template that splits the arms stops, naming itself (PRINCIPLES 1.14)", {
  # every preset that draws the arms: its name, the argument, what it is
  tp <- tfl_fig_templates()
  for (t in tp$template[tp$parts]) {
    if (is.null(fig_group_of(t))) next
    expect_error(tfl_fig_template(t), sprintf("%s: `group` is required (the variable that splits the arms).", t),
                 fixed = TRUE, info = t)
    expect_error(tfl_fig_template(t, group = ""), "`group` is required", fixed = TRUE, info = t)
    expect_s3_class(tfl_fig_template(t, group = fig_group_of(t)), "tfl_fig_design")
  }
  # the ones that draw no arms need none
  for (t in c("km_single_arm", "individual_spider", "waterfall_response", "swimmer_full")) {
    expect_s3_class(tfl_fig_template(t), "tfl_fig_design")
  }
  # the template SPECs: `group` required, no default (like km's `by`)
  for (nm in c("mean_se", "mean_ci", "forest_hr")) {
    g <- tfl_template_params(nm)$group
    expect_true(isTRUE(g$required), info = nm)
    expect_null(g$default, info = nm)
    expect_error(tfl_template_expand(nm, list(param = "SYSBP", population = "SAF")), "group", info = nm)
  }
  # the functions: the same stop, before the data
  expect_error(tpl_mean_se(advs, param = "SYSBP"), "mean_se: `group` is required", fixed = TRUE)
  expect_error(tpl_mean_ci(advs, param = "SYSBP"), "mean_ci: `group` is required", fixed = TRUE)
  expect_error(tpl_forest_hr(data.frame()), "forest_hr: `group` is required", fixed = TRUE)
})

test_that("the km template's axis_title_width goes to its design; NULL / !unset: no wrap", {
  x <- function(...) tfl_template_expand("km", list(param = "PFS", by = "TRT01A", ...))$plot
  expect_identical(x()$axis_title_width, 50)
  expect_identical(x(axis_title_width = 30)$axis_title_width, 30)
  expect_s3_class(x(axis_title_width = tfl_unset())$axis_title_width, "tfl_unset")
  # the study standard's key, its fallback the template's 50
  p <- tfl_template_params("km")$axis_title_width
  expect_identical(p$study, "figure_style.axis_title_width")
  expect_identical(p$default, 50)
  # (the template's settings with none over them: `!unset` kept)
  base <- list(y_label = "Y", axis_title_width = tfl_unset())
  expect_identical(tflspec:::.tpl_plot_over(base, NULL), base)
  expect_identical(tflspec:::.tpl_plot_over(base, list(axis_title_width = 40))$axis_title_width, 40)
  # a report's `plot:` saying `!unset` over the template's width: no wrap, kept
  base50 <- list(y_label = "Y", axis_title_width = 50)
  expect_s3_class(tflspec:::.tpl_plot_over(base50, list(axis_title_width = tfl_unset()))$axis_title_width,
                  "tfl_unset")
  expect_s3_class(x(plot = list(axis_title_width = tfl_unset()))$axis_title_width, "tfl_unset")
  # (another setting's `!unset` removes it, as before)
  expect_null(tflspec:::.tpl_plot_over(base50, list(y_label = tfl_unset()))$y_label)
  # drawn: tfl_tpl()
  skip_if_not_installed("ggsurvfit")
  skip_if_not_installed("ggplot2", "3.5.2")
  adtte <- tflspec::adtte
  df <- adtte[adtte$PARAMCD == "PFS", ]
  y_of <- function(...) ggplot2::get_labs(tfl_tpl(df, "km", by = TRT01A, risk_table = FALSE,
                                                  y_label = fd_t90, ...))$y
  expect_identical(y_of(), fd_t90_50)
  expect_identical(y_of(axis_title_width = tfl_unset()), fd_t90)
})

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

test_that("a design goes to YAML and back", {
  d <- tfl_fig_template("mean_ci", group = "TRT01A", param = "ALT")
  f <- tempfile(fileext = ".yml")
  tfl_write_fig_design(d, f)
  expect_equal(unclass(tfl_read_fig_design(f)), unclass(d))
  # a type / style / args design (0.0.12) reads as a whole-figure layer
  writeLines(c("type: km", "style: simple", "args:", "  param: OS"), f)
  d1 <- tfl_read_fig_design(f)
  expect_equal(d1$layers[[1]]$layer, "figure")
  expect_match(paste(tfl_fig_design_code(d1), collapse = "\n"), "PARAMCD == \"OS\"")
})

test_that("every template has its clinical category and the data it reads", {
  tp <- tfl_fig_templates()
  expect_true(all(c("category", "data") %in% names(tp)))
  expect_false(anyNA(tp$category))
  expect_false(anyNA(tp$data))
  # the catalog's categories, not new ones
  expect_true(all(tp$category %in% tfl_fig_catalog()$category))
  expect_identical(tp$data[tp$template == "km_risk_table"], "ADTTE")
  expect_identical(tp$category[tp$template == "ae_dot_incidence"], "Safety")
  expect_identical(tp$data[tp$template == "mean_se"], "ADLB / ADVS + ADSL")
})

test_that("the new statistics and settings write what they say", {
  d <- tfl_fig_template("bar_rate_ci", group = "TRT01P")
  code <- paste(tfl_fig_design_code(d), collapse = "\n")
  expect_match(code, "binom.test", fixed = TRUE)
  expect_match(code, 'label = paste0(fmt_num(rate, 1), "% (", x, "/", n, ")")', fixed = TRUE)
  d <- tfl_fig_template("pk_individual", group = "TRT01A")
  code <- paste(tfl_fig_design_code(d), collapse = "\n")
  expect_match(code, "scale_y_log10()", fixed = TRUE)
  expect_match(code, "facet_wrap(vars(TRT01A))", fixed = TRUE)
  d <- tfl_fig_template("swimmer_assessment")
  code <- paste(tfl_fig_design_code(d), collapse = "\n")
  expect_match(code, "assess <- adrs |>", fixed = TRUE)
  expect_match(code, "inner_join(adsl_sub |> select(USUBJID, Y_ID)", fixed = TRUE)
  expect_match(code, "arrow = arrow(", fixed = TRUE)
  # a whole-script template is one figure layer
  d <- tfl_fig_template("edish_alt")
  expect_equal(d$layers[[1]]$layer, "figure")
  expect_equal(nrow(tfl_fig_advice(d)), 0L)
})

test_that("a template whose own code calls rtfreporter:: names it in its script", {
  needs_line <- function(code) grep("^# also needs:", unlist(strsplit(code, "\n", fixed = TRUE)), value = TRUE)
  for (tpl in c("forest_or", "butterfly_soc", "butterfly_pt")) {
    own <- tfl_fig_design_code(tfl_fig_template(tpl), "F1")
    expect_true(any(grepl("rtfreporter", needs_line(own))), info = tpl)
    st <- tfl_fig_design_code(tfl_fig_template(tpl), "F1", setup = TRUE)
    # the code is there, only the line is gone
    expect_true(any(grepl("rtfreporter::round_num", st, fixed = TRUE)), info = tpl)
    expect_length(needs_line(st), 0L)
  }
})

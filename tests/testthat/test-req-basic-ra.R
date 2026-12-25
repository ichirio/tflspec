# Basic checks of rows of chapters 1 and 5 whose test proved less than the row says
# (the "how" of the weak lists).  Fictional data only.

rbs_def <- function(name) tflspec:::.tpl_def(paste0("tflspec_v1/", name))

test_that("SR0026 a shipped template is one YAML file with its arguments and their defaults, and cards in its content", {
  d <- rbs_def("t_summary")
  expect_gt(length(d$params), 5L)
  expect_true(all(c("population", "by", "continuous") %in% names(d$params)))
  expect_true(any(vapply(d$params, function(p) !is.null(p$default), NA)))
  expect_gt(length(d$content), 0L)
  expect_true("table_plan" %in% vapply(d$content, tflspec:::.tpl_card_fn, ""))
})

test_that("SR0153 the last card of a figure's content is rtfplot, which carries the size and the dpi", {
  for (n in c("f_box", "f_trend", "f_km")) {
    cards <- rbs_def(n)$content
    last <- cards[[length(cards)]]
    expect_identical(tflspec:::.tpl_card_fn(last), "rtfplot", info = n)
    args <- last[["rtfplot"]]
    expect_true(any(c("render_dpi", "dpi") %in% names(args)), info = n)
  }
})

test_that("SR1340 an ARD function's arguments carry an input form and a tier, as a content card's do", {
  for (d in list(tfl_ard_args("cards::ard_summary"), tfl_arg_defs(fn = "rtf_style"))) {
    expect_gt(nrow(d), 0L)
    expect_true(all(d$input %in% c("pick", "text", "condition", "table", "r")))
    expect_true(all(d$tier %in% c("required", "key", "usual", "other")))
  }
})

test_that("SR0872 a report's whole content can be written as R with `content: !r`, read as code and written back", {
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("id: F-1", "kind: figure", "label: x", "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_figure]}", "content: !r 'df <- adsl'"), f)
  o <- tfl_read_output(f)
  expect_s3_class(o$content, "tfl_r")
  g <- withr::local_tempfile(fileext = ".yml")
  tfl_write_output(o, g)
  expect_identical(as.character(unclass(tfl_read_output(g)$content)), as.character(unclass(o$content)))
})

# SR1565 SR1566: a report's own items of a plot its template names
# (`- box: [items]`): laid on that plot, after the template's.

fpi_report <- function(content, template = "f_box") {
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("id: F-1", "kind: figure", "template:", paste0("  name: tflspec_v1/", template),
               "  population: SAF", "  from: ADLB", "  param: ALT", "  by: TRT01A", "  value: AVAL", "content:", content), f)
  tfl_read_output(f)
}
fpi_fns <- function(o, plot) {
  p <- Filter(function(x) identical(x$fn, plot), o$content)
  expect_length(p, 1L)
  vapply(p[[1L]]$items, function(i) i$fn, "")
}

test_that("SR1565: a report's items of its template's plot are laid after the template's; an item of the same id changes it", {
  skip_if_not_installed("ggplot2", "3.5.2")
  d <- withr::local_tempdir()
  data <- tplfig_study(d, c("adsl", "adlb"))
  st <- tfl_read_study_spec(d)
  none <- tfl_resolve_output(fpi_report("  []"), st)
  own <- c("  - box:", "      - geom_hline: {yintercept: 30, linetype: dashed}", "        id: limit",
           "      - annotate: {geom: text, x: 1, y: 32, label: Limit}", "      - theme: {legend.position: top}")
  o <- fpi_report(own)
  r <- tfl_resolve_output(o, st)
  expect_identical(fpi_fns(r, "box"), c(fpi_fns(none, "box"), "geom_hline", "annotate", "theme"))
  # the other plot, their arrangement and the image as they were
  expect_identical(vapply(r$content, function(x) x$fn, ""), vapply(none$content, function(x) x$fn, ""))
  expect_identical(r$content[-1L], none$content[-1L])
  # drawn, and the same after the report is written and read back (a figure of no ARD)
  f <- withr::local_tempfile(fileext = ".yml")
  scatter <- function(content) {
    writeLines(c("id: F-2", "kind: figure", "template:", "  name: tflspec_v1/f_scatter_ref", "  population: SAF",
                 "  from: ADLB", "  where: !r PARAMCD == \"ALT\" & AVISITN == 2", "  x: BASE", "  y: AVAL", "  by: TRT01A",
                 "content:", content), f)
    tfl_read_output(f)
  }
  draw <- function(o) suppressMessages(tfl_content_run(tfl_resolve_output(o, st), data, study = st))
  plain <- draw(scatter("  []"))
  o <- scatter(c(sub("- box:", "- scatter:", own, fixed = TRUE), "      - !r ggplot2::geom_rug()"))
  p <- draw(o)
  expect_identical(length(p$layers), length(plain$layers) + 3L)
  expect_identical(p$theme$legend.position, "top")
  tfl_write_output(o, f)
  expect_identical(tplfig_png(draw(tfl_read_output(f))), tplfig_png(p))
  # one id: the later definition's item is in the earlier one's place; `!unset` takes it out
  base <- list(list(box = list(list(ggplot = list(data = "d")), list(geom_hline = list(yintercept = 1), id = "limit"),
                               list(theme_tfl = list()))), list(rtfplot = list()))
  over <- function(...) .cards_over(base, list(list(box = list(...))), "r")$cards
  x <- over(list(geom_hline = list(yintercept = 2), id = "limit"), list(ggplot = list(mapping = list(x = "a"))))
  expect_length(x, 2L)
  expect_identical(x[[1L]]$box[[1L]], list(ggplot = list(data = "d", mapping = list(x = "a"))))
  expect_identical(x[[1L]]$box[[2L]]$geom_hline$yintercept, 2)
  expect_identical(vapply(x[[1L]]$box, function(i) names(i)[1L], ""), c("ggplot", "geom_hline", "theme_tfl"))
  expect_error(over(list(geom_point = list(), id = "a"), list(geom_line = list(), id = "a")), "two cards have id a", fixed = TRUE)
})

test_that("SR1566: a plot the template has not, with no function that makes it, is an error that names the template's plots", {
  d <- withr::local_tempdir()
  tplfig_study(d, c("adsl", "adlb"))
  st <- tfl_read_study_spec(d)
  r <- tfl_resolve_output(fpi_report(c("  - boxes:", "      - geom_hline: {yintercept: 30}")), st)
  expect_error(tfl_content_code(r, study = st),
               "`boxes` starts with the function that makes it .*not `geom_hline`.*give its name: box, n_plot")
})

test_that("SR1565: every item of the box, trend and scatter plots has an id, one item each; a report's of that id takes its place", {
  for (tp in c("f_box", "f_trend", "f_scatter_ref")) {
    content <- .tpl_def(paste0("tflspec_v1/", tp))$content
    plots <- Filter(function(x) names(x)[1L] %in% c("box", "trend", "scatter", "n_plot"), content)
    items <- unlist(lapply(plots, function(x) x[[1L]]), recursive = FALSE)
    items <- Filter(function(x) names(x)[1L] != "ggplot", items)
    ids <- vapply(items, function(x) as.character(x$id %||% ""), "")
    expect_false(any(ids == ""), info = tp)
    expect_identical(anyDuplicated(ids), 0L, info = tp)
  }
  d <- withr::local_tempdir()
  tplfig_study(d, c("adsl", "adlb"))
  st <- tfl_read_study_spec(d)
  none <- tfl_resolve_output(fpi_report("  []"), st)
  r <- tfl_resolve_output(fpi_report(c("  - box:", "      - labs: {x: Week}", "        id: labels")), st)
  expect_identical(fpi_fns(r, "box"), fpi_fns(none, "box"))
  item <- Find(function(i) identical(i$id, "labels"), r$content[[1L]]$items)
  expect_identical(item$args, list(x = "Week"))
})

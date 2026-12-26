# The check of a report's header cells (a `col_header` cell with a line and cols; its keys the template's type
# names) runs for every bundled template that has the argument: each is given a wrong cell and stops.  The type
# is recognised by its start, not its whole text: a template that adds a key (bold, align ...) must not
# silence the check.  Fictional reports.

hc_templates <- function() {
  dir <- system.file("series", "tflspec_v1", "templates", package = "tflspec")
  f <- list.files(dir, pattern = "^[tf]_.*\\.yml$", full.names = TRUE)
  has <- vapply(f, function(p) any(grepl("^  col_header:", readLines(p, warn = FALSE))), NA)
  sub("\\.yml$", "", basename(f[has]))
}
hc_report <- function(short, cells) {
  y <- yaml::yaml.load(paste(c(ep_reports[[short]]), collapse = "\n"))
  y$id <- "X"
  y$template$col_header <- cells
  y
}

test_that("a header cell with no `cols` stops, for every bundled template with a col_header", {
  have <- hc_templates()
  expect_true(length(have) >= 8L)
  for (short in have) {
    expect_error(tfl_template_resolve(hc_report(short, list(list(line = "1", text = "x"))), study = list(settings = list(output_path = "output/tfl"))),
                 "is the header's cells", info = short)
  }
})

test_that("the old row form stops saying how a cell is written; a cell with a key of the type is accepted", {
  st <- list(settings = list(output_path = "output/tfl"))
  expect_error(tfl_template_resolve(hc_report("t_summary", list(list(row_label = "", .values = "{col}"))), study = st),
               "old row form", info = "t_summary")
  ok <- list(list(line = "1", cols = "row_label", text = "", bold = TRUE), list(line = "1", cols = ".values", text = "{col}", align = "center"))
  r <- tfl_template_resolve(hc_report("t_summary", ok), study = st)
  expect_identical(Filter(function(i) identical(i$fn, "plan_col_header"), r$content)[[1L]]$args$header, ok)
  # {by} and the other arguments are filled in the report's own cells
  by <- list(list(line = "1", cols = "row_label", text = ""), list(line = "1", cols = ".values", span = "{by}", text = "{col}"))
  r <- tfl_template_resolve(hc_report("t_summary", by), study = st)
  expect_false(any(grepl("{by}", unlist(Filter(function(i) identical(i$fn, "plan_col_header"), r$content)[[1L]]$args$header), fixed = TRUE)))
})

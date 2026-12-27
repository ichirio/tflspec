# The study's copied templates listed (tflspec:::.series_templates()).  The copy
# itself is made by tflplanner (copy_series_templates()); here by the test helper
# copy_series_templates().  Only tflspec_v1's basic templates are named;
# the series's full list is read from its folder, never counted here.
# Fictional names and data only.

ssc_root <- function() {
  root <- tempfile("ssc")
  dir.create(root)
  root
}

ssc_study <- function(root, id = "STUDY-W") {
  st <- file.path(root, id)
  dir.create(file.path(st, "spec", "outputs"), recursive = TRUE)
  writeLines(c("spec_version: 3", paste0("study_id: ", id)), file.path(st, "study.yml"))
  # (the study's rounding is spec/options.yml `rounding:`, not study.yml `settings:`)
  writeLines(tflspec:::.rounding_yaml("sas"), file.path(st, "spec", "options.yml"))
  st
}

ssc_copy <- function(st, ...) file.path(st, "spec", "series", "tflspec_v1", ...)

ssc_basic <- c("t_summary", "t_hierarchy", "t_shift", "l_records", "f_km")

# the package's tflspec_v1 templates, as its folder has them
ssc_source_templates <- function() {
  d <- system.file("series", "tflspec_v1", "templates", package = "tflspec")
  # (the series' styles left out: the look a template extends, no template)
  st <- c("page_standard", "page_small",
          "style_table", "style_figure")
  setdiff(sort(sub("[.]yml$", "", list.files(d, "[.]yml$"))), st)
}
test_that("SR1198: a template's `ai: false` is read (the samples), a template without it is TRUE", {
  d <- tfl_series_dir("tflspec_v1")
  rows <- tflspec:::.series_template_rows(dirname(d), basename(d))
  sample <- startsWith(rows$template, "sample_")
  expect_true(any(sample))
  expect_false(any(rows$ai[sample]))
  # f_km_fn is a function-built sample of a figure: not offered either
  fn <- rows$template == "f_km_fn"
  expect_false(any(rows$ai[fn]))
  expect_true(all(rows$ai[!sample & !fn]))
})

test_that(".series_templates() lists the study's copied templates with label and kind", {
  root <- ssc_root()
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  st <- ssc_study(root)
  none <- tflspec:::.series_templates(st)
  expect_identical(names(none), c("series", "template", "label", "kind", "ai", "file"))
  expect_identical(nrow(none), 0L)
  invisible(copy_series_templates(st, series = "tflspec_v1"))
  x <- tflspec:::.series_templates(st)
  expect_identical(names(x), c("series", "template", "label", "kind", "ai", "file"))
  expect_identical(x$template, ssc_source_templates())
  expect_identical(unique(x$series), "tflspec_v1")
  expect_true(all(x$kind %in% c("table", "listing", "figure")))
  b <- x[match(ssc_basic, x$template), , drop = FALSE]
  expect_identical(b$kind, c("table", "table", "table", "listing", "figure"))
  expect_false(anyNA(b$label))
  expect_identical(b$file, normalizePath(ssc_copy(st, "templates", paste0(ssc_basic, ".yml")),
                                         winslash = "/"))
  expect_error(tflspec:::.series_templates(file.path(root, "none")), "no study folder")
})

test_that(".series_templates(): the kind its blocks and cards make (the kinds table), else a table; a style is none", {
  root <- ssc_root()
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  src <- file.path(root, "src")
  d <- file.path(src, "acme_v1", "templates")
  dir.create(d, recursive = TRUE)
  writeLines(c("name: acme_v1", "label: Acme", "values: {}"), file.path(src, "acme_v1", "series.yml"))
  writeLines(c("name: a_fig", "label: \"A figure: by key\"", "params: {}", "content: [{km_curves: {}}]"),
             file.path(d, "a_fig.yml"))
  writeLines(c("# kind: figure in a comment is not a kind", "name: b_lst", "params: {}",
               "content:", "  - plan_listing: {cols: [USUBJID]}"), file.path(d, "b_lst.yml"))
  writeLines(c("name: c_tab", "label: A table", "params: {}"), file.path(d, "c_tab.yml"))
  # (an old form: the chain does not read; the file alone, its blocks and cards)
  writeLines(c("name: d_old", "kind: listing", "params: {}", "content: [{km_curves: {}}]"),
             file.path(d, "d_old.yml"))
  # (a style definition: the look a template extends, no template)
  writeLines(c("name: e_sty", "label: A style", "page: {rtf_style: {font_size_half_points: 14}}"),
             file.path(d, "e_sty.yml"))
  st <- ssc_study(root, "STUDY-K")
  copy_series_templates(st, series = "acme_v1", dir = src)
  x <- tflspec:::.series_templates(st)
  expect_identical(x$template, c("a_fig", "b_lst", "c_tab", "d_old"))
  expect_identical(x$kind, c("figure", "listing", "table", "figure"))
  expect_identical(x$label, c("A figure: by key", NA, "A table", NA))
  # a series folder without series.yml is not a copied series
  dir.create(file.path(st, "spec", "series", "stray_v1", "templates"), recursive = TRUE)
  writeLines("name: z", file.path(st, "spec", "series", "stray_v1", "templates", "z.yml"))
  expect_identical(unique(tflspec:::.series_templates(st)$series), "acme_v1")
})

test_that("SR0885 a report is made from the study's copy of the series: the source changed, the report not", {
  src <- withr::local_tempdir()
  file.copy(system.file("series", "tflspec_v1", package = "tflspec"), src, recursive = TRUE)
  root <- ssc_root()
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  st <- ssc_study(root)
  invisible(copy_series_templates(st, series = "tflspec_v1", dir = src))
  o <- tfl_output("T-1", "table",
                  content = list(tfl_item("table_plan", list(cols = "TRT01A"))),
                  template = list(name = "tflspec_v1/page_standard+style_table"))
  size <- function() tfl_resolve_output(o, tfl_read_study_spec(st))$page$rtf_style$font_size_half_points
  expect_identical(size(), 18L)
  # the source series is changed: the study's report still has the copy's size
  f <- file.path(src, "tflspec_v1", "templates", "page_standard.yml")
  writeLines(sub("font_size_half_points: 18", "font_size_half_points: 20", readLines(f), fixed = TRUE), f)
  expect_identical(size(), 18L)
  # the copy changed (copied again): now the report follows it
  g <- ssc_copy(st, "templates", "page_standard.yml")
  writeLines(sub("font_size_half_points: 18", "font_size_half_points: 20", readLines(g), fixed = TRUE), g)
  expect_identical(size(), 20L)
})

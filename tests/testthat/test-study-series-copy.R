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
  writeLines(c("spec_version: 2", paste0("study_id: ", id)), file.path(st, "study.yml"))
  # (the study's rounding is spec/options.yml `rounding:`, not study.yml `settings:`)
  writeLines(tflspec:::.rounding_yaml("sas"), file.path(st, "spec", "options.yml"))
  st
}

ssc_copy <- function(st, ...) file.path(st, "spec", "series", "tflspec_v1", ...)

ssc_basic <- c("tflspec_summary", "tflspec_hierarchy", "tflspec_shift", "tflspec_listing", "km_cards")

# the package's tflspec_v1 templates, as its folder has them
ssc_source_templates <- function() {
  d <- system.file("series", "tflspec_v1", "templates", package = "tflspec")
  sort(sub("[.]yml$", "", list.files(d, "[.]yml$")))
}
test_that(".series_templates() lists the study's copied templates with label and kind", {
  root <- ssc_root()
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  st <- ssc_study(root)
  none <- tflspec:::.series_templates(st)
  expect_identical(names(none), c("series", "template", "label", "kind", "file"))
  expect_identical(nrow(none), 0L)
  invisible(copy_series_templates(st, series = "tflspec_v1"))
  x <- tflspec:::.series_templates(st)
  expect_identical(names(x), c("series", "template", "label", "kind", "file"))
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

test_that(".series_templates(): the kind is kind:, else figure:, else a listing style, else a table", {
  root <- ssc_root()
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  src <- file.path(root, "src")
  d <- file.path(src, "acme_v1", "templates")
  dir.create(d, recursive = TRUE)
  writeLines(c("name: acme_v1", "label: Acme", "values:", "  style: tfl_standard",
               "  style_listing: tfl_small"), file.path(src, "acme_v1", "series.yml"))
  writeLines(c("template: a_kind", "label: Kind given", "kind: figure", "params: {}"),
             file.path(d, "a_kind.yml"))
  writeLines(c("template: b_fig", "label: \"A figure: by key\"", "figure: km_curves", "params: {}"),
             file.path(d, "b_fig.yml"))
  writeLines(c("# style: listing in a comment is not a style", "template: c_lst", "params: {}",
               "style: !series style_listing"), file.path(d, "c_lst.yml"))
  writeLines(c("template: d_tab", "label: A table", "params: {}", "style: !series style"),
             file.path(d, "d_tab.yml"))
  writeLines(c("template: e_kind", "kind: listing", "figure: km_curves", "params: {}"),
             file.path(d, "e_kind.yml"))
  st <- ssc_study(root, "STUDY-K")
  copy_series_templates(st, series = "acme_v1", dir = src)
  x <- tflspec:::.series_templates(st)
  expect_identical(x$template, c("a_kind", "b_fig", "c_lst", "d_tab", "e_kind"))
  expect_identical(x$kind, c("figure", "figure", "listing", "table", "listing"))
  expect_identical(x$label, c("Kind given", "A figure: by key", NA, "A table", NA))
  # a series folder without series.yml is not a copied series
  dir.create(file.path(st, "spec", "series", "stray_v1", "templates"), recursive = TRUE)
  writeLines("template: z", file.path(st, "spec", "series", "stray_v1", "templates", "z.yml"))
  expect_identical(unique(tflspec:::.series_templates(st)$series), "acme_v1")
})

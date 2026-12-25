# The old names of the bundled series' templates (canon 12-14; spec 9-3-3):
# a reader stops on one.
# (The old names here are written out on purpose: a rename script leaves
# this file as it is.)

# a file of these lines
rn_put <- function(f, ...) {
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  writeLines(c(...), f)
  invisible(f)
}

# a fictional study: an old-name report, an A4 report, a copy of the
# bundled series with copied.yml, an AI draft and a company series whose
# template extends an old bundled name
rn_study <- function() {
  d <- withr::local_tempdir(.local_envir = parent.frame())
  write_study_yml(d, "study_id: RN-01")
  sp <- file.path(d, "spec")
  rn_put(file.path(sp, "outputs", "T-1.yml"), "id: T-1", "kind: table", "label: Demography",
         "template:", "  name: tflspec_v1/tflspec_summary", "  by: [TRT01A]")
  rn_put(file.path(sp, "outputs", "T-2.yml"), "id: T-2", "kind: table", "label: Summary on A4",
         "template: {name: [tflspec_v1/standard_a4, tflspec_v1/standard_table_style]}")
  s <- file.path(sp, "series", "tflspec_v1")
  rn_put(file.path(s, "series.yml"), "name: tflspec_v1")
  rn_put(file.path(s, "templates", "standard_letter.yml"), "name: standard_letter",
         "page:", "  rtf_page: {paper_size: letter}")
  rn_put(file.path(s, "templates", "standard_table_style.yml"), "name: standard_table_style")
  rn_put(file.path(s, "templates", "tflspec_summary.yml"), "name: tflspec_summary",
         "extends: [standard_letter, standard_table_style]")
  rn_put(file.path(s, "templates", "sample_dm_rows.yml"), "name: sample_dm_rows",
         "extends: tflspec_summary")
  rn_put(file.path(s, "templates", "sample_dm_fn.yml"), "name: sample_dm_fn",
         "extends: [standard_letter, standard_table_style]")
  md5 <- function(t) unname(tools::md5sum(file.path(s, "templates", paste0(t, ".yml"))))
  rn_put(file.path(s, "copied.yml"), "templates/standard_letter.yml:",
         "  from: {folder: /x/tflspec_v1, source: package, template: standard_letter}",
         paste0("  md5: ", md5("standard_letter")),
         "templates/tflspec_summary.yml:",
         "  from: {folder: /x/tflspec_v1, source: package, template: tflspec_summary}",
         paste0("  md5: ", md5("tflspec_summary")))
  rn_put(file.path(d, "ai", "spec", "outputs", "F-1.yml"), "id: F-1", "kind: figure",
         "template: {name: tflspec_v1/km_1}")
  a <- file.path(sp, "series", "acme_v1")
  rn_put(file.path(a, "series.yml"), "name: acme_v1")
  rn_put(file.path(a, "templates", "acme_dm.yml"), "name: acme_dm", "extends:", "  - tflspec_summary")
  rn_put(file.path(sp, "toc.yml"), "outputs:", "  - id: T-1", "    kind: table",
         "    template: tflspec_v1/tflspec_summary")
  d
}

test_that("SR1191: an old bundled name in template: or extends: stops, naming the new name", {
  d <- rn_study()
  e <- tryCatch(tfl_read_output(file.path(d, "spec", "outputs", "T-1.yml")), error = function(e) e)
  expect_s3_class(e, "tflspec_old_form")
  expect_identical(e$form, "old_template_name")
  expect_match(conditionMessage(e), "tflspec_v1/t_summary", fixed = TRUE)
  # (a definition's extends:)
  e <- tryCatch(tflspec:::.tpl_def("tflspec_v1/sample_dm_rows", d), error = function(e) e)
  expect_identical(e$form, "old_template_name")
  expect_match(conditionMessage(e), "t_summary", fixed = TRUE)
})

test_that("SR1191: a bare old name in the tflspec_v1 copy's extends: stops", {
  d <- rn_study()
  e <- tryCatch(tflspec:::.tpl_def("tflspec_v1/sample_dm_fn", d), error = function(e) e)
  expect_identical(e$form, "old_template_name")
})

test_that("SR1191: a company series' own template of an old name is its own: no stop", {
  d <- withr::local_tempdir()
  write_study_yml(d, "study_id: RN-02")
  a <- file.path(d, "spec", "series", "acme_v1")
  rn_put(file.path(a, "series.yml"), "name: acme_v1")
  rn_put(file.path(a, "templates", "standard_letter.yml"), "name: standard_letter",
         "page:", "  rtf_page: {paper_size: letter}")
  f <- rn_put(file.path(a, "templates", "acme_tbl.yml"), "name: acme_tbl", "extends: standard_letter")
  expect_no_error(tflspec:::.tpl_def("acme_v1/acme_tbl", d))
})


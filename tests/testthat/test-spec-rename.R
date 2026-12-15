# The old names of the bundled series' templates (canon 12-14; spec 9-3-3):
# a reader stops on one, tfl_spec_rename_templates() rewrites a study's.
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

test_that("SR1191: an old bundled name in template: or extends: stops, naming the new name and the fix", {
  d <- rn_study()
  e <- tryCatch(tfl_read_output(file.path(d, "spec", "outputs", "T-1.yml")), error = function(e) e)
  expect_s3_class(e, "tflspec_old_form")
  expect_identical(e$form, "old_template_name")
  expect_match(conditionMessage(e), "tflspec_v1/t_summary", fixed = TRUE)
  expect_match(conditionMessage(e), "tfl_spec_rename_templates(", fixed = TRUE)
  # (a definition's extends:)
  e <- tryCatch(tflspec:::.tpl_def("tflspec_v1/sample_dm_rows", d), error = function(e) e)
  expect_identical(e$form, "old_template_name")
  expect_match(conditionMessage(e), "t_summary", fixed = TRUE)
})

test_that("SR1192: tfl_spec_rename_templates() rewrites reports, the series copy, AI drafts, a company extends: and the TOC", {
  d <- rn_study()
  # (a workbook of the study: its old name listed, the file not changed)
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "report")
  openxlsx::writeData(wb, "report", "tflspec_v1/km_1", startCol = 3L, startRow = 2L)
  xl <- file.path(d, "spec", "RN-01_report.xlsx")
  openxlsx::saveWorkbook(wb, xl)
  md5 <- tools::md5sum(xl)
  out <- suppressMessages(tfl_spec_rename_templates(d))
  sp <- file.path(d, "spec")
  rd <- function(...) readLines(file.path(...))
  expect_true("  name: tflspec_v1/t_summary" %in% rd(sp, "outputs", "T-1.yml"))
  tdir <- file.path(sp, "series", "tflspec_v1", "templates")
  expect_setequal(list.files(tdir), c("page_standard.yml", "style_table.yml", "t_summary.yml",
                                      "sample_dm_rows.yml", "sample_dm_fn.yml"))
  expect_identical(rd(tdir, "t_summary.yml"), c("name: t_summary", "extends: [page_standard, style_table]"))
  expect_true("extends: t_summary" %in% rd(tdir, "sample_dm_rows.yml"))
  cy <- yaml::read_yaml(file.path(sp, "series", "tflspec_v1", "copied.yml"))
  expect_setequal(names(cy), c("templates/page_standard.yml", "templates/t_summary.yml"))
  expect_identical(cy[["templates/t_summary.yml"]]$from$template, "t_summary")
  expect_identical(cy[["templates/t_summary.yml"]]$md5,
                   unname(as.character(tools::md5sum(file.path(tdir, "t_summary.yml")))))
  expect_true("template: {name: tflspec_v1/f_km}" %in% rd(d, "ai", "spec", "outputs", "F-1.yml"))
  expect_true("  - t_summary" %in% rd(sp, "series", "acme_v1", "templates", "acme_dm.yml"))
  expect_true("    template: tflspec_v1/t_summary" %in% rd(sp, "toc.yml"))
  x <- out[out$file == "spec/RN-01_report.xlsx", ]
  expect_identical(x$where, "xlsx:report!C2")
  expect_identical(x$note, "not changed")
  expect_identical(tools::md5sum(xl), md5)
})

test_that("SR1191, SR1192: a bare old name in the tflspec_v1 copy's extends: stops; the rename rewrites it", {
  d <- rn_study()
  e <- tryCatch(tflspec:::.tpl_def("tflspec_v1/sample_dm_fn", d), error = function(e) e)
  expect_identical(e$form, "old_template_name")
  suppressMessages(tfl_spec_rename_templates(d))
  expect_identical(readLines(file.path(d, "spec", "series", "tflspec_v1", "templates", "sample_dm_fn.yml")),
                   c("name: sample_dm_fn", "extends: [page_standard, style_table]"))
  expect_no_error(tflspec:::.tpl_def("tflspec_v1/sample_dm_fn", d))
})

test_that("SR1191, SR1192: a company series' own template of an old name is its own: not rewritten, no stop", {
  d <- withr::local_tempdir()
  write_study_yml(d, "study_id: RN-02")
  a <- file.path(d, "spec", "series", "acme_v1")
  rn_put(file.path(a, "series.yml"), "name: acme_v1")
  rn_put(file.path(a, "templates", "standard_letter.yml"), "name: standard_letter",
         "page:", "  rtf_page: {paper_size: letter}")
  f <- rn_put(file.path(a, "templates", "acme_tbl.yml"), "name: acme_tbl", "extends: standard_letter")
  md5 <- tools::md5sum(list.files(d, recursive = TRUE, full.names = TRUE))
  out <- suppressMessages(tfl_spec_rename_templates(d))
  expect_identical(nrow(out), 0L)
  expect_identical(tools::md5sum(list.files(d, recursive = TRUE, full.names = TRUE)), md5)
  expect_no_error(tflspec:::.tpl_def("acme_v1/acme_tbl", d))
})

test_that("SR1193: a report on a removed A4 page style uses the Letter one and says paper_size: A4", {
  d <- rn_study()
  suppressMessages(tfl_spec_rename_templates(d))
  y <- yaml::read_yaml(file.path(d, "spec", "outputs", "T-2.yml"))
  expect_identical(unlist(y$template$name), c("tflspec_v1/page_standard", "tflspec_v1/style_table"))
  expect_identical(y$page$rtf_page$paper_size, "A4")
})

test_that("SR1194: each file's old -> new names are returned and shown; a second run changes nothing", {
  d <- rn_study()
  msg <- capture_messages(out <- tfl_spec_rename_templates(d))
  expect_true(any(grepl("T-1.yml: tflspec_v1/tflspec_summary -> tflspec_v1/t_summary", msg, fixed = TRUE)))
  r <- out[out$file == "spec/outputs/T-1.yml", ]
  expect_identical(r$old, "tflspec_v1/tflspec_summary")
  expect_identical(r$new, "tflspec_v1/t_summary")
  expect_true(all(c("ai/spec/outputs/F-1.yml", "spec/series/acme_v1/templates/acme_dm.yml",
                    "spec/series/tflspec_v1/copied.yml") %in% out$file))
  before <- tools::md5sum(list.files(d, recursive = TRUE, full.names = TRUE))
  expect_message(again <- tfl_spec_rename_templates(d), "no old template names")
  expect_identical(nrow(again), 0L)
  expect_identical(tools::md5sum(list.files(d, recursive = TRUE, full.names = TRUE)), before)
})

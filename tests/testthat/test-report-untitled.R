# A report whose page prints {OUTPUT_TITLE} and which has no title (SR: 5-2-12):
# the program says so (a comment line, `.untitled_marker`), for the official run to
# warn.  A page that does not print the title, or a report with a label (or a
# `tokens: OUTPUT_TITLE`), is not untitled.

ru_study <- function(env = parent.frame()) {
  d <- file.path(withr::local_tempdir(.local_envir = env), "study")
  dir.create(file.path(d, "spec", "outputs"), recursive = TRUE)
  writeLines(c("spec_version: 3", "study_id: RU-1", "settings: {file: '{output_id}.rtf'}"),
             file.path(d, "study.yml"))
  writeLines(c("outputs:", "  - {id: T-1, kind: table}", "  - {id: T-2, kind: table}",
               "  - {id: T-3, kind: table}", "  - {id: T-4, kind: table}"), file.path(d, "spec", "toc.yml"))
  copy_series_templates(d, series = "tflspec_v1")
  own <- list("T-1" = "label: Demographics", "T-2" = character(),
              "T-3" = c("tokens: {OUTPUT_TITLE: Given by tokens}"),
              # (a header and titles that do not print the title)
              "T-4" = c("page:", "  header: !unset", "  titles:", "    '1': {center: Own title line}"))
  for (id in names(own)) {
    writeLines(c(paste0("id: ", id), "kind: table", "template: {name: tflspec_v1/page_standard}", own[[id]]),
               file.path(d, "spec", "outputs", paste0(id, ".yml")))
  }
  d
}

test_that("5-2-12 a report whose page prints {OUTPUT_TITLE} and has no title is untitled; the others are not", {
  d <- ru_study()
  st <- suppressMessages(tfl_read_study_spec(d))
  untitled <- function(id) {
    ro <- suppressMessages(tfl_resolve_output(tfl_read_output(file.path(d, "spec", "outputs", paste0(id, ".yml"))), st))
    .output_untitled(ro, st)
  }
  expect_false(untitled("T-1"))
  expect_true(untitled("T-2"))
  expect_false(untitled("T-3"))
  # (what the page does not print is not a title gone missing)
  expect_false(untitled("T-4"))
})

test_that("5-2-12 a report with its own title text in `titles:` is not untitled (the reader has a title)", {
  d <- ru_study()
  writeLines(c("id: T-5", "kind: table", "template: {name: tflspec_v1/page_standard}",
               "page:", "  titles:", "    '2': {center: A title the report prints itself}"),
             file.path(d, "spec", "outputs", "T-5.yml"))
  st <- suppressMessages(tfl_read_study_spec(d))
  ro <- suppressMessages(tfl_resolve_output(tfl_read_output(file.path(d, "spec", "outputs", "T-5.yml")), st))
  expect_false(.output_untitled(ro, st))
})

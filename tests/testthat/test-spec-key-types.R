# The type of each key's value (R/spec_key_types.R, spec ch.9 SR0008):
# tfl_check_spec() reports a value that is not of its key's type as an error.

type_study <- function(study_lines, report_lines = NULL, id = "T-1") {
  d <- withr::local_tempdir(.local_envir = parent.frame())
  write_study_yml(d, study_lines)
  copy_series_parts(d)
  dir.create(file.path(d, "spec", "outputs"), recursive = TRUE)
  if (!is.null(report_lines)) writeLines(report_lines, file.path(d, "spec", "outputs", paste0(id, ".yml")))
  d
}

test_that("SR0008 a key's value that is not of the key's type is an error row: file, key, type, what was found", {
  d <- type_study(
    c("study_id: [A, B]", "title: {a: 1}", "phase: 3", "settings: x", "ai:", "  max_rounds: three",
      "  language: [en, ja]"),
    c("id: T-1", "kind: table", "label: {a: 1}", "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_table]}",
      "codelists: [a, b]", "content: []"))
  r <- tfl_check_spec(d, adam = FALSE)
  k <- r[r$part == "file", , drop = FALSE]
  expect_true(all(k$level == "error"))
  expect_setequal(k$item, c("study.yml: study_id", "study.yml: title", "study.yml: settings",
                            "study.yml: ai: max_rounds", "study.yml: ai: language",
                            "T-1.yml: label", "T-1.yml: codelists"))
  expect_true(all(is.na(k$output_id[grepl("^study", k$item)])))
  expect_true(all(k$output_id[grepl("^T-1", k$item)] == "T-1"))
  m <- function(i) k$message[k$item == i]
  expect_identical(m("study.yml: study_id"), "`study_id` takes a text (one value); found a list of 2 values.")
  expect_match(m("study.yml: title"), "found a map (keys `a`)", fixed = TRUE)
  expect_match(m("study.yml: ai: max_rounds"), "takes a whole number; found the text \"three\"", fixed = TRUE)
  expect_match(m("T-1.yml: codelists"), "takes a map (keys with values); found a list of 2 values", fixed = TRUE)
  # (a number is a text: `phase: 3`; a value of the type is no row)
  expect_false(any(grepl("phase", k$item)))
})

test_that("SR0008 a value of its key's type, `!r`, an empty value, a key with type `any` are no row", {
  d <- type_study(
    c("study_id: S-1", "phase: 3", "title:", "settings: {output_path: out, formats: [a, b]}",
      "ai: {max_rounds: 2, carry: [all, dataset]}", "tflplanner: 0.0.2.9285"),
    c("id: T-1", "kind: table", "label: !r paste('a', 'b')", "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_table]}",
      "note: [a, b]", "content: []"))
  r <- tfl_check_spec(d, adam = FALSE)
  expect_identical(nrow(r[r$part == "file", , drop = FALSE]), 0L)
})

test_that("SR0008 defaults.yml, options.yml and a series' template file are checked by the same list", {
  d <- type_study("study_id: S-1")
  writeLines(c("codelists: [a, b]"), file.path(d, "spec", "defaults.yml"))
  writeLines(c("rounding: [sas, r]"), file.path(d, "spec", "options.yml"))
  td <- file.path(d, "spec", "series", "s1", "templates")
  dir.create(td, recursive = TRUE)
  writeLines(c("name: t1", "extends: {a: 1}"), file.path(td, "t1.yml"))
  r <- tfl_check_spec(d, adam = FALSE)
  k <- r[r$part == "file", , drop = FALSE]
  expect_setequal(k$item, c("defaults.yml: codelists", "options.yml: rounding", "t1.yml: extends"))
  expect_true(all(k$level == "error"))
})

test_that("SR0008 a report with a key it does not take and a value of the wrong type has both rows", {
  d <- type_study("study_id: S-1",
                  c("id: T-1", "kind: table", "label: [a, b]", "mood: ok",
                    "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_table]}", "content: []"))
  r <- tfl_check_spec(d, adam = FALSE)
  expect_setequal(r$item[r$part == "file"], c("T-1.yml: label", "T-1.yml: mood"))
})

test_that("SR0008 every key has a type: a key added to the list gets its check by its row", {
  k <- tflspec:::.spec_keys_all()
  ty <- tflspec:::.spec_key_types_all()
  expect_false(anyDuplicated(paste(ty$part, ty$key)) > 0L)
  have <- paste(ty$part, ty$key)
  expect_identical(setdiff(paste(k$part, k$key), have), character())
  expect_identical(setdiff(have, paste(k$part, k$key)), character())
  one <- unique(unlist(strsplit(ty$type, "|", fixed = TRUE)))
  expect_true(all(one %in% c("text", "integer", "logical", "map", "list", "code", "any")))
  # (study.yml's keys take their type from inst/spec/study_fields.yml)
  s <- tflspec:::.study_fields_table()
  expect_identical(ty$type[ty$part == "study"], ifelse(s$type == "timestamp", "text", s$type))
})

test_that("SR0008 the types fit the values of the bundled study and its series", {
  d <- system.file("extdata", "spec-yaml", package = "tflspec")
  r <- tfl_check_spec(d, adam = FALSE)
  expect_identical(nrow(r[r$part == "file", , drop = FALSE]), 0L)
})

test_that("SR1540 a `settings:`, `toc:` or a pattern written as a text or a map does not stop the check", {
  # (the file-name check reads only a map; the type row says what the key should be)
  d <- type_study(c("study_id: S", "settings: x", "toc:", "  outputs: [T-1, T-2]"))
  r <- expect_no_error(tfl_check_spec(d, adam = FALSE))
  expect_true("study.yml: settings" %in% r$item)
  d2 <- type_study(c("study_id: S", "settings:", "  file: {a: 1}", "  program: [x, y]", "toc: just text"))
  expect_no_error(tfl_check_spec(d2, adam = FALSE))
  d3 <- type_study(c("study_id: S", "study: text"))
  expect_no_error(tfl_check_spec(d3, adam = FALSE))
})

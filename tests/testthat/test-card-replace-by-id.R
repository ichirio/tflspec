# A template extending another replaces one of its content cards by the
# card's `id:` (#1105, canon 12-01 and 12-05): the whole card, `when:`
# included; a card with no matching id is added after.

crb_resolve <- function(d, child, card, report) {
  td <- file.path(d, "spec", "series", "tflspec_v1", "templates")
  writeLines(c(paste0("name: ", child), "label: A child", card), file.path(td, paste0(child, ".yml")))
  od <- file.path(d, "spec", "outputs")
  unlink(list.files(od, full.names = TRUE))
  f <- file.path(od, "T-CRB.yml")
  writeLines(c("id: T-CRB", "label: x", report), f)
  suppressMessages(tfl_resolve_output(tfl_read_output(f), tfl_read_study_spec(d)))
}

crb_cards <- function(r, id) Filter(function(it) identical(it$id, id), r$content)

test_that("a child of km_1 replaces its censor card by id", {
  d <- as_study(withr::local_tempdir())
  invisible(suppressMessages(copy_series_templates(d, "tflspec_v1/km_1")))
  r <- crb_resolve(d, "my_km",
                   c("extends: [km_1]", "content:", "  - add_censor_mark: {shape: 3}", "    id: censor"),
                   c("kind: figure", "template:", "  name: tflspec_v1/my_km", "  population: FAS", "  param: OS", "  by: TRT01A"))
  got <- crb_cards(r, "censor")
  expect_length(got, 1L)
  expect_identical(got[[1L]]$fn, "add_censor_mark")
  expect_identical(names(got[[1L]]$args), "shape")
})

test_that("a child of tflspec_summary replaces its paginate card by id", {
  d <- as_study(withr::local_tempdir())
  invisible(suppressMessages(copy_series_templates(d, "tflspec_v1/tflspec_summary")))
  r <- crb_resolve(d, "my_sum",
                   c("extends: [tflspec_summary]", "content:",
                     "  - plan_paginate_rows: {max_rows: 7}", "    id: paginate"),
                   c("kind: table", "template:", "  name: tflspec_v1/my_sum",
                     "  population: SAF", "  by: [TRT01A]", "  continuous: [AGE]", "  categorical: [SEX]"))
  got <- crb_cards(r, "paginate")
  expect_length(got, 1L)
  expect_identical(got[[1L]]$args, list(max_rows = 7L))
})

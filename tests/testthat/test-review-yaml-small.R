# Small reading fixes of #1459's review: a `#` comment in a `where` list item,
# `kind: Table`, a report read alone when another report's file is broken.

test_that("a # comment in one item of a where list does not swallow the next item", {
  expect_identical(tflspec:::.tpl_and("AGE >= 18  # adults", "SEX == \"F\""),
                   "AGE >= 18 & SEX == \"F\"")
  # (a # inside a string is not a comment)
  expect_identical(tflspec:::.tpl_and("ID == \"#1\"", "SEX == \"F\""), "ID == \"#1\" & SEX == \"F\"")
})

test_that("kind: Table stops with the key, the value and the file", {
  skip_if_not_installed("haven")
  d <- ep_study(withr::local_tempdir())
  f <- file.path(d, "spec", "outputs", "X-t_dm_baseline.yml")
  writeLines(sub("^kind: table", "kind: Table", readLines(f)), f)
  e <- tryCatch(tfl_read_output(f), error = function(e) conditionMessage(e))
  expect_type(e, "character")
  expect_match(e, "kind", fixed = TRUE)
  expect_match(e, "Table", fixed = TRUE)
  expect_match(e, "X-t_dm_baseline.yml", fixed = TRUE)
})

test_that("a report is read alone: another report's broken file stops nothing, and its error names it", {
  skip_if_not_installed("haven")
  d <- ep_study(withr::local_tempdir())
  out <- file.path(d, "spec", "outputs")
  writeLines(c("id: X-broken", "kind: table", "label: [unclosed"), file.path(out, "X-broken.yml"))
  o <- tflspec:::.read_one_output("X-t_dm_baseline", d)
  expect_identical(o$id, "X-t_dm_baseline")
  e <- tryCatch(tflspec:::.read_one_output("X-broken", d), error = function(e) conditionMessage(e))
  expect_type(e, "character")
  expect_match(e, "X-broken.yml", fixed = TRUE)
})

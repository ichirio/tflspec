# A list of fixed words (list<enum[...]>) with a word that is none of them:
# the check's message names the word (tflplanner#1415)

test_that("a wrong word in a list of fixed words is named, with the words there are", {
  p <- tfl_schema_check(tfl_item("tfl_km_summary", list(stats = c("n", "mean", "median"))))
  expect_identical(p$level, "error")
  expect_identical(p$arg, "stats")
  expect_identical(p$message, "has \"mean\"; it takes one of n, events, median, median_ci, hr, hr_ci, pvalue")
  # two wrong ones, and a sequence as the YAML reader gives it
  p <- tfl_schema_check(tfl_item("tfl_km_summary", list(stats = list("mean", "n", "sd"))))
  expect_match(p$message, "^has \"mean\", \"sd\"; it takes one of n, ")
  # the words there are, in any order: no problem
  expect_identical(nrow(tfl_schema_check(tfl_item("tfl_km_summary", list(stats = c("hr", "n"))))), 0L)
})

test_that("any list of fixed words, alone or beside another type; other wrong values keep their message", {
  ty <- .schema_type("list<enum[a|b]>")
  expect_identical(.schema_fits(c("a", "x"), ty), "has \"x\"; it takes one of a, b")
  expect_identical(.schema_fits("x", .schema_type("list<enum[a|b]>|r")), "has \"x\"; it takes one of a, b")
  expect_identical(.schema_fits(c(a = "x"), ty), "is character x; it takes list<one of a, b>")
  expect_identical(.schema_fits(list("a", 1), ty), "is a sequence; it takes list<one of a, b>")
  # one of the words, no list: as before
  expect_identical(.schema_fits("x", .schema_type("enum[a|b]")), "is character x; it takes one of a, b")
})

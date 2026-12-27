# `!unset` for template parameters (migration batch 0c): a template's default
# or a report's value that leaves the argument out of the inner call

us_study <- function() tfl_read_study_spec(system.file("extdata", "spec-yaml", package = "tflspec"))

us_item <- function(x, fn) {
  it <- Filter(function(i) identical(i$fn, fn), x$content)
  it[[length(it)]]
}

# ---- `!unset` and the checks of a parameter's value ----------------------------

us_lcols <- list(list(vars = "USUBJID", label = "Subject"), list(vars = "AEDECOD", label = "Event"))
us_sbc <- list(list(label = "n", template = "{n}"))

# ---- tfl_item_own() with `!unset` arguments --------------------------------------

test_that("tfl_item_own() keeps an `!unset` argument of a fixed-argument verb as the report's own", {
  expect_false(tflspec:::.dots_named("plan_blanks"))
  below <- tfl_item("plan_blanks", list(where = "between_groups", first = TRUE))
  un <- function(...) tfl_item("plan_blanks", list(...))
  # an unset argument over a value: own, unset
  o <- tfl_item_own(un(where = "between_groups", first = tfl_unset()), below)
  expect_identical(names(o$args), "first")
  expect_s3_class(o$args$first, "tfl_unset")
  expect_identical(o$from, "own")
  # the rest is compared as before: an argument that differs is own too
  o2 <- tfl_item_own(un(where = "after_group", first = tfl_unset()), below)
  expect_identical(o2$args$where, "after_group")
  expect_s3_class(o2$args$first, "tfl_unset")
  # an argument the same as below is not own
  expect_false("where" %in% names(o$args))
  # nothing below: the item as it is
  o3 <- tfl_item_own(un(first = tfl_unset()), NULL)
  expect_s3_class(o3$args$first, "tfl_unset")
  # an unset argument below does not matter to the comparison
  o4 <- tfl_item_own(un(where = "between_groups", first = tfl_unset()),
                     tfl_item("plan_blanks", list(where = "between_groups")))
  expect_identical(names(o4$args), "first")
  # no unset: as before (NULL when it is the same)
  expect_null(tfl_item_own(un(where = "between_groups", first = TRUE), below))
})

test_that("tfl_item_own() keeps an `!unset` argument of a named-arguments verb", {
  expect_true(tflspec:::.dots_named("plan_cells"))
  below <- tfl_item("plan_cells", list(default = "{n}", continuous = "{mean}"))
  o <- tfl_item_own(tfl_item("plan_cells", list(default = "{n}", continuous = tfl_unset())), below)
  expect_identical(names(o$args), "continuous")
  expect_s3_class(o$args$continuous, "tfl_unset")
  # unset where nothing is below it: still the report's own
  o2 <- tfl_item_own(tfl_item("plan_cells", list(default = "{n}", categorical = tfl_unset())), below)
  expect_identical(names(o2$args), c("categorical", "continuous"))
  expect_s3_class(o2$args$categorical, "tfl_unset")
  # an argument below the item does not have is unset, as before
  o3 <- tfl_item_own(tfl_item("plan_cells", list(default = "{n}")), below)
  expect_identical(names(o3$args), "continuous")
  expect_s3_class(o3$args$continuous, "tfl_unset")
})

# ---- the program writes `!unset` readably; inner calls leave it out ----------

us_unset_output <- function() {
  tfl_set_report_set(tfl_output("T-9", "table", template = list(name = "summary",
    by = "TRT01A", continuous = "AGE", cells = tfl_unset(), sd_missing = tfl_unset(),
                total = tfl_unset())), "SAF")
}

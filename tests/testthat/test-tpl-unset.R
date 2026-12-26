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

# ---- `!unset` on a key of a template's data row or analysis ------------------

# T-9, a t_summary of ADSL by treatment, its rows `data` / `analysis` over the
# template's: resolved, and its ARD program
us_rows <- function(data = NULL, analysis = NULL) {
  root <- tempfile("us-rows")
  dir.create(root)
  d <- as_study(root)
  st <- tfl_read_study_spec(d)
  o <- tfl_output("T-9", "table", template = list(name = "tflspec_v1/t_summary", from = "ADSL",
    by = "TRT01A", categorical = "SEX", continuous = "AGE", population = "SAF"),
    ard = list(analysis_data = data, analyses = analysis))
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-9.yml"))
  r <- tfl_resolve_output(tfl_read_output(file.path(d, "spec", "outputs", "T-9.yml")), st)
  list(out = r, code = paste(suppressMessages(tfl_ard_code(st, output_id = "T-9", save = FALSE)), collapse = "\n"))
}
us_row <- function(rows, id) Filter(function(e) identical(e$id, id), rows)[[1L]]

test_that("a report's `!unset` takes the template's key away, in the program too", {
  skip_on_cran()
  un <- tfl_unset()
  t0 <- us_rows()
  expect_match(t0$code, "SAFFL == \"Y\"", fixed = TRUE)
  expect_match(t0$code, "statistic = ~ c(\"n\", \"N\", \"p\")", fixed = TRUE)
  expect_match(t0$code, "denominator = adsl_sub", fixed = TRUE)
  # a data row's population; an analysis's statistics and denominator
  t1 <- us_rows(data = list(list(id = "adsl_sub", population = un)))
  expect_null(us_row(t1$out$ard$analysis_data, "adsl_sub")$population)
  expect_no_match(t1$code, "SAFFL", fixed = TRUE)
  t2 <- us_rows(analysis = list(list(id = "CAT", statistics = un, denominator = un)))
  expect_null(us_row(t2$out$ard$analyses, "SEX")$statistics)
  expect_no_match(t2$code, "statistic = ~ c(\"n\", \"N\", \"p\")", fixed = TRUE)
  expect_no_match(t2$code, "denominator = adsl_sub", fixed = TRUE)
  # a key the template's row has not: as if it were not written
  expect_identical(us_rows(data = list(list(id = "adsl_sub", arrange = un, derive = un)))$code, t0$code)
  expect_no_match(paste(t1$code, t2$code), "(none)", fixed = TRUE)
})

test_that("a key the template's row cannot do without is said, by name", {
  skip_on_cran()
  un <- tfl_unset()
  for (k in c("method", "data", "variables")) {
    expect_error(us_rows(analysis = list(stats::setNames(list("CAT", un), c("id", k)))),
                 sprintf("T-9: analysis: `%s: !unset` in row CAT takes away the `%s`", k, k), fixed = TRUE)
  }
  expect_error(us_rows(data = list(list(id = "adsl_sub", from = un))),
               "T-9: data: `from: !unset` in row adsl_sub takes away the `from`", fixed = TRUE)
  # (not when the row says how it is made instead)
  expect_no_error(us_rows(analysis = list(list(id = "BIGN", method = "total_n", variables = un))))
  # an id the template has no row of (SEX is what CAT makes)
  expect_error(us_rows(analysis = list(list(id = "SEX", statistics = un))),
               "row SEX takes away `statistics`, and there is no row of this id above it (the ids: BIGN, CONT, CAT)",
               fixed = TRUE)
})

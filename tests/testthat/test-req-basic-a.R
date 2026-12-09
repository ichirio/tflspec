# Basic normal-path tests of requirements SR0029, SR0091, SR0093, SR0095,
# SR0214 (spec 2-1-4, 2-5-11-1, 2-5-12, 2-5-12-2, 3-3-5).  Fictional data only.

rb_study <- function() list(settings = list(output_path = "output/tfl"))

# a demog report of the test series, its template named `name`
rb_report <- function(name = "tflspec_test/demog", ...) {
  list(id = "T-14-1-1", kind = "table", label = "Demographic characteristics",
       template = c(list(name = name, by = "TRT01A", continuous = list("AGE")), list(...)))
}

# the test series (local_test_series()) plus demog_fx: demog with its total
# argument `!fixed true` (the series' total is false) -- a report may not change it
rb_fixed_series <- function(env = parent.frame()) {
  root <- local_test_series(env)
  tdir <- file.path(root, "tflspec_test", "templates")
  x <- readLines(file.path(tdir, "demog.yml"), encoding = "UTF-8", warn = FALSE)
  stopifnot(sum(x == "name: demog") == 1L, sum(x == "    default: !series total") == 1L)
  x[x == "name: demog"] <- "name: demog_fx"
  x[x == "    default: !series total"] <- "    default: !fixed true"
  writeLines(x, file.path(tdir, "demog_fx.yml"), useBytes = TRUE)
  invisible(root)
}

test_that("2-1-4 a template's arguments are in the order data, analysis, content, page", {
  local_test_series()
  st <- tfl_arg_defs(template = "tflspec_test/demog")$step
  expect_true(all(st %in% c("data", "analysis", "content", "page")))
  expect_false(is.unsorted(match(st, c("data", "analysis", "content", "page"))))
  out <- tfl_template_resolve(rb_report(), study = rb_study())
  expect_lt(match("data", names(out)), match("content", names(out)))
  expect_lt(match("content", names(out)), match("page", names(out)))
})

test_that("2-5-11-1 a series value is read only where default: !series is written", {
  local_test_series()
  out <- tfl_template_resolve(rb_report(), study = rb_study())
  args <- attr(out, "args")
  o <- attr(out, "origins")
  # total: default: !series total -> the series' value (false)
  expect_false(args$total)
  expect_identical(o[["total"]], "series")
  # missing_row: default: true is written, so it is the template's
  expect_true(args$missing_row)
  expect_identical(o[["missing_row"]], "template")
  # a series key that no default names is not applied
  root <- withr::local_tempdir()
  dir.create(file.path(root, "demo_v1", "templates"), recursive = TRUE)
  writeLines(c("name: demo_v1", "label: Demo templates", "released: 2026-11-16",
               "needs: tflspec (>= 0.0)", "fixes: []", "values:",
               "  total: true", "  unused: 99"),
             file.path(root, "demo_v1", "series.yml"))
  s <- tfl_series_read("demo_v1", dir = root)
  x <- yaml::yaml.load("a: !series total\nunused: 1\nb: 2", handlers = tflspec:::.series_handlers())
  r <- tflspec:::.series_resolve(x, s)
  expect_true(r$a)
  expect_identical(r$unused, 1L)
  expect_identical(r$b, 2L)
})

test_that("2-5-12 a !fixed default is the value resolved", {
  rb_fixed_series()
  out <- tfl_template_resolve(rb_report("tflspec_test/demog_fx"), study = rb_study())
  expect_true(attr(out, "args")$total)
  expect_identical(attr(out, "origins")[["total"]], "fixed")
})

test_that("2-5-12-2 changing a !fixed value in a report is an error", {
  rb_fixed_series()
  expect_error(
    tfl_template_resolve(rb_report("tflspec_test/demog_fx", total = FALSE), study = rb_study()),
    "total is fixed (!fixed); a report cannot change it", fixed = TRUE)
})

test_that("3-3-5 resolving a report does not write the template's content into the report SPEC", {
  local_test_series()
  rep <- rb_report()
  before <- rep
  out <- tfl_template_resolve(rep, study = rb_study())
  # the report SPEC itself keeps its template: reference and has no cards
  expect_identical(rep, before)
  expect_identical(rep$template$name, "tflspec_test/demog")
  expect_null(rep$content)
  # the template's cards are in the resolved copy only
  expect_gt(length(out$content), 0L)
})

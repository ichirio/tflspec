# `!unset` for template parameters (migration batch 0c): a template's default
# or a report's value that leaves the argument out of the inner call

us_study <- function() tfl_read_study_spec(system.file("extdata", "spec-yaml", package = "tflspec"))

# a test-only template: `ind` goes straight into an inner call, `lab` has an
# `!unset` default, `mr` a value
us_register <- function(name) {
  tflspec:::.tfl_template(name, "table", "summary", ai = TRUE,
    params = list(tfl_param("population", "SAF", type = "text"),
                  tfl_param("ind", 2, type = "number", doc = "plan_stub(indent = )"),
                  tfl_param("lab", tfl_unset(), type = "text", doc = "plan_stub(label = )"),
                  tfl_param("mr", 30, type = "number", doc = "plan_paginate_rows(max_rows = )")),
    body = function(a, ctx) {
      x <- tfl_template_expand("summary", list(by = "TRT01A", population = a$population, continuous = "AGE"),
                               codelists = ctx$codelists, population = ctx$population)
      x$content <- c(x$content, list(
        tfl_item("plan_stub", list(indent = a$ind, label = a$lab)),
        tfl_item("plan_paginate_rows", list(max_rows = a$mr))))
      x$given <- ctx$given
      x
    },
    example = list(population = "SAF"))
}
us_item <- function(x, fn) {
  it <- Filter(function(i) identical(i$fn, fn), x$content)
  it[[length(it)]]
}

test_that("a SPEC's `!unset` (a flat argument) reaches the body as absent", {
  us_register("us_t")
  withr::defer(rm("us_t", envir = tflspec:::.tpl_registry))
  s <- us_study()
  # (the arguments are flat under `template:`: the step sections are an old form)
  for (template in list(list(name = "us_t", mr = tfl_unset()))) {
    o <- tfl_output("T-9", "table", template = template)
    r <- tfl_resolve_output(o, s)
    expect_s3_class(attr(r, "template")$args$mr, "tfl_unset")
    expect_identical(Filter(function(i) identical(i$fn, "plan_paginate_rows"), r$content)[[1L]]$args$max_rows, 30L)
  }
})

test_that("tfl_check_spec() accepts `!unset` on a template argument", {
  d <- withr::local_tempdir()
  file.copy(list.files(system.file("extdata", "spec-yaml", package = "tflspec"), full.names = TRUE),
            d, recursive = TRUE)
  # (the spec-yaml study's layout: its reports beside defaults.yml)
  yml <- file.path(d, "outputs")
  tfl_write_output(tfl_set_report_set(tfl_output("T-US", "table", label = "Summary",
    template = list(name = "summary", by = "TRT01A", continuous = "AGE", cells = tfl_unset(),
                                                  sd_missing = tfl_unset())), "SAF"),
    file.path(yml, "T-US.yml"))
  expect_match(paste(readLines(file.path(yml, "T-US.yml")), collapse = "\n"), "cells: !unset",
               fixed = TRUE)
  p <- suppressMessages(tfl_check_spec(d))
  # (the report written here: the fixture's own report reads data the
  # fixture has no data.yml for)
  expect_identical(nrow(p[p$level == "error" & p$output_id %in% "T-US", ]), 0L)
})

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

test_that("a template's call writes `!unset` as tflspec::tfl_unset(), tfl_unset() when attached", {
  s <- us_study()
  r <- tfl_resolve_output(us_unset_output(), s)
  code <- paste(tfl_content_code(r), collapse = "\n")
  expect_match(code, "cells = tflspec::tfl_unset()", fixed = TRUE)
  expect_match(code, "sd_missing = tflspec::tfl_unset()", fixed = TRUE)
  expect_no_match(code, "structure(", fixed = TRUE)
  expect_no_match(code, "class = ", fixed = TRUE)
  withr::local_options(tflspec.attached = "tflspec")
  att <- paste(tfl_content_code(r), collapse = "\n")
  expect_match(att, "cells = tfl_unset()", fixed = TRUE)
  expect_no_match(att, "tflspec::", fixed = TRUE)
  # the written program is R that makes the same value
  e <- str2lang("tfl_unset()")
  expect_s3_class(eval(e), "tfl_unset")
})

test_that("a figure template's call writes `!unset` the same way", {
  o <- tfl_output("F-9", "figure", data = list(steps = list(
    list(step = "read", dataset = "ADTTE"), list(step = "param", value = "OS"))),
    template = c(list(name = "km"), km_survival_args(by = "TRT01A", title = tfl_unset())))
  r <- tfl_resolve_output(o, us_study())
  code <- paste(tfl_content_code(r), collapse = "\n")
  expect_match(code, "title = tflspec::tfl_unset()", fixed = TRUE)
  expect_no_match(code, "structure(", fixed = TRUE)
})

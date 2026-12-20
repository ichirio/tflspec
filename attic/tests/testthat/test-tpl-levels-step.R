# Moved out of tests/testthat/test-tpl-levels-step.R (attic).

test_that("shift: the template gives the post-baseline categories as .label in plan_levels, no code list", {
  x <- tfl_template_expand("shift", list(population = "SAF", missing_label = "Missing"))
  expect_null(x$codelists$ANRIND)
  a <- Filter(function(it) it$fn == "plan_levels", x$content)[[1L]]$args
  expect_identical(a$.label, c("LOW", "NORMAL", "HIGH"))
  expect_false(".drop_empty" %in% names(a))
})

test_that("orr: by_levels are the arms' code list of the template; the report's list wins", {
  x <- tfl_template_expand("orr", list(by_levels = c("B", "A")))
  expect_identical(vapply(x$codelists$TRT01P, `[[`, "", "value"), c("B", "A"))
  expect_false("TRT01P" %in% names(Filter(function(it) it$fn == "plan_levels", x$content)[[1L]]$args))
  cl <- list(list(value = "A", label = "A"), list(value = "B", label = "B"))
  y <- tfl_template_expand("orr", list(by_levels = c("B", "A")), codelists = list(TRT01P = cl))
  expect_null(y$codelists)
  # none given: nothing added
  expect_null(tfl_template_expand("orr", list())$codelists)
  lvs_skip()
  skip_if_not_installed("cardx")
  arms <- rev(sort(as.character(unique(tflspec::adsl$TRT01P))))
  r <- lvs_report(lvs_study(withr::local_tempdir(), c("adsl", "adrs")), "orr",
                  list(population = "ITT", by_levels = arms), population = "ITT")
  expect_true(any(grepl("cl_trt01p <- c(", r$code, fixed = TRUE)))
  nm <- names(lvs_table(r))
  at <- vapply(arms, function(a) grep(a, nm, fixed = TRUE)[1L], 0L)
  expect_false(anyNA(at))
  expect_false(is.unsorted(at))
})

test_that("ae_max_grade: the grades are shown in grade_levels' order (the data step's factor does not reach cards' hierarchical rows)", {
  x <- tfl_template_expand("ae_max_grade", list(population = "SAF", grade_levels = c("MILD", "SEVERE")))
  expect_null(x$codelists)
  a <- Filter(function(it) it$fn == "plan_levels", x$content)[[1L]]$args
  expect_identical(a$label, c("MILD", "SEVERE"))
  keys <- Filter(function(it) it$fn == "plan_sort", x$content)[[1L]]$args$keys
  expect_identical(keys[length(keys)], "levels(label)")
  # as columns: the any-grade column stays first
  y <- tfl_template_expand("ae_max_grade", list(population = "SAF", grade_levels = c("MILD", "SEVERE"),
                                                grade_in = "cols"))
  expect_identical(Filter(function(it) it$fn == "plan_levels", y$content)[[1L]]$args$AESEV,
                   c("Any grade", "MILD", "SEVERE"))
  # the report's code list gives the order of the codes, and the labels by plan_labels()
  cl <- list(list(value = "SEVERE", label = "Severe"), list(value = "MILD", label = "Mild"))
  z <- tfl_template_expand("ae_max_grade", list(population = "SAF"), codelists = list(AESEV = cl))
  expect_identical(Filter(function(it) it$fn == "plan_levels", z$content)[[1L]]$args$label,
                   c("SEVERE", "MILD"))
  expect_identical(Filter(function(it) it$fn == "plan_labels", z$content)[[1L]]$args$AESEV,
                   c(SEVERE = "Severe", MILD = "Mild"))
  # no list: the plan says no order
  n <- tfl_template_expand("ae_max_grade", list(population = "SAF"))
  expect_identical(names(Filter(function(it) it$fn == "plan_levels", n$content)[[1L]]$args), "AEBODSYS")
})

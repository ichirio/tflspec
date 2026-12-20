# Moved out of tests/testthat/test-tpl-split.R (attic).

# split (how a page break is placed), page_by and page_heading: the template's
# params (PAGE-PART PP-3).  The demographics family fixes `split`; the others
# have it in their set; page_by / page_heading replace param_page / param_heading

sp_args <- function(name, args = list(), fn = "plan_paginate_rows") {
  x <- tfl_template_expand(name, args)
  Filter(function(it) identical(it$fn, fn), x$content)
}
sp_dm <- list(population = "SAF", by = "TRT01A", continuous = "AGE", categorical = "SEX")

test_that("split: the template's default is today's behaviour, in the set", {
  expect_identical(sp_args("demog", sp_dm)[[1L]]$args, list(max_rows = 30L, split = "group_safe"))
  expect_identical(sp_args("hierarchical", ae_soc_args(population = "SAF"))[[1L]]$args,
                   list(max_rows = 22L, split = "group_force"))
  expect_identical(sp_args("ae_pt_freq", list(population = "SAF"))[[1L]]$args,
                   list(max_rows = 22L, split = "group_safe"))
  expect_identical(sp_args("ae_max_grade", list(population = "SAF"))[[1L]]$args,
                   list(max_rows = 22L, split = "group_force"))
  for (k in c("demog", "stf_t02_demog", "summary", "disposition", "hierarchical", "ae_pt_freq",
              "ae_max_grade", "ae_eair", "lab_abnormal", "shift", "lab_shift", "pk_conc",
              "param_change", "ae_overview")) {
    p <- tfl_template_params(k)$split
    expect_false(is.null(p), info = k)
    expect_identical(p$type, "choice", info = k)
    expect_true(all(c("none", "group_safe", "group_force") %in% p$choices), info = k)
  }
})

test_that("split: the demographics family fixes it", {
  for (k in c("demog", "summary", "disposition", "stf_t02_demog")) {
    a <- switch(k, disposition = list(population = "SAF", by = "TRT01A", categorical = "EOSSTT"),
                stf_t02_demog = list(population = "SAF", by = "TRT01A", continuous = "AGE"),
                sp_dm)
    expect_true(isTRUE(tfl_template_params(k)$split$fixed_value), info = k)
    expect_error(tfl_template_expand(k, c(a, list(split = "group_force"))),
                 "no `split` parameter", fixed = TRUE, info = k)
    expect_error(tfl_template_expand(k, c(a, list(split = tfl_unset()))),
                 "split", info = k)
    # the fixed value itself goes through
    expect_no_error(tfl_template_expand(k, c(a, list(split = "group_safe"))))
  }
})

test_that("split: another template's choice, validated", {
  x <- sp_args("hierarchical", ae_soc_args(population = "SAF", split = "group_safe"))[[1L]]
  expect_identical(x$args, list(max_rows = 22L, split = "group_safe"))
  expect_identical(sp_args("ae_eair", list(population = "SAF", split = "none"))[[1L]]$args$split, "none")
  expect_error(tfl_template_expand("hierarchical", ae_soc_args(population = "SAF", split = "pages")), "split|arg")
  expect_error(tfl_template_expand("hierarchical", ae_soc_args(population = "SAF", split = tfl_unset())), "split")
})

test_that("page_by and page_heading replace param_page and param_heading", {
  a <- list(population = "SAF", data = "ADLB", by = "TRT01A")
  # the default: a page a parameter
  x <- tfl_template_expand("param_change", c(a, list()))
  pg <- Filter(function(it) identical(it$fn, "plan_paginate_rows"), x$content)[[1L]]$args
  expect_identical(pg$page_by, "group1")
  expect_identical(pg$heading, "Parameter: {value}")
  y <- tfl_template_expand("param_change", c(a, list(page_heading = "Test: {value}")))
  pg <- Filter(function(it) identical(it$fn, "plan_paginate_rows"), y$content)[[1L]]$args
  expect_identical(pg$heading, "Test: {value}")
  # !unset: no page a value (the step is not made), the split stays
  z <- tfl_template_expand("param_change", c(a, list(page_by = tfl_unset())))
  pz <- Filter(function(it) identical(it$fn, "plan_paginate_rows"), z$content)[[1L]]$args
  expect_null(pz$page_by)
  expect_null(pz$heading)
  expect_identical(pz$split, "group_safe")
  expect_false("plan_hide" %in% vapply(z$content, `[[`, "", "fn"))
  # shift
  s <- list(population = "SAF")
  e <- tfl_template_expand("shift", s)
  fn <- vapply(e$content, `[[`, "", "fn")
  expect_true(all(c("plan_paginate_rows", "plan_hide") %in% fn))
  expect_identical(e$content[[match("plan_paginate_rows", fn)]]$args$page_by, "group")
  u <- tfl_template_expand("shift", c(s, list(page_by = tfl_unset())))
  expect_false(any(c("plan_paginate_rows", "plan_hide") %in% vapply(u$content, `[[`, "", "fn")))
  # a variable that is not the parameter's stops
  expect_error(tfl_template_expand("shift", c(s, list(page_by = "AVISIT"))), "page_by")
  # the old names are unknown parameters
  for (k in c("param_page", "param_heading")) {
    expect_error(tfl_template_expand("shift", c(s, stats::setNames(list(TRUE), k))),
                 sprintf("has no parameter '%s'", k), info = k)
    expect_error(tfl_template_expand("param_change", c(a, stats::setNames(list(TRUE), k))),
                 sprintf("has no parameter '%s'", k), info = k)
    expect_error(tfl_template_expand("lab_shift", list(population = "SAF", visit = "Week 8",
                                                       params = "ALT",
                                                       param_page = FALSE)),
                 "has no parameter 'param_page'", fixed = TRUE)
  }
  expect_true(all(c("page_by", "page_heading") %in% names(tfl_template_params("lab_shift"))))
  expect_false(any(c("param_page", "param_heading") %in% names(tfl_template_params("lab_shift"))))
})

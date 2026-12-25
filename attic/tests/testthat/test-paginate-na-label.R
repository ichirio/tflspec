# Moved out of tests/testthat/test-paginate-na-label.R (attic).

test_that("listing template by_na_label: passed to plan_paginate_rows, for 'page' only", {
  x <- tfl_template_expand("listing", list(
    data = "ADAE", columns = list(list(vars = "USUBJID", label = "Subject")),
    by = "AESEV", by_na_label = "(Missing)"))
  a <- Filter(function(it) identical(it$fn, "plan_paginate_rows"), x$content)[[1L]]$args
  expect_identical(a$na_label, "(Missing)")
  expect_identical(a$page_by, "AESEV")
  expect_identical(tfl_template_params("listing")$by_na_label$type, "text")
  cols <- list(list(vars = "USUBJID", label = "Subject"))
  expect_error(tfl_template_expand("listing", list(data = "ADAE", columns = cols, by = "AESEV",
                                                   by_break = "block", by_na_label = "x")),
               "by_na_label")
  expect_error(tfl_template_expand("listing", list(data = "ADAE", columns = cols, by_na_label = "x")),
               "about `by`")
  expect_error(tfl_template_expand("listing", list(data = "ADAE", columns = cols, by = "AESEV",
                                                   by_na_label = c("a", "b"))), "one text")
})

test_that("listing template by_na_label: a blank AESEV builds a page named with it", {
  skip_on_cran()
  skip_if_not_installed("rtfreporter")
  skip_if_not("na_label" %in% names(formals(rtfreporter::plan_paginate_rows)),
              "rtfreporter has no plan_paginate_rows(na_label = ) yet (rtfreporter #937)")
  dat <- data.frame(USUBJID = sprintf("S-%02d", 1:6), AEDECOD = sprintf("Event %02d", 1:6),
                    AESEV = c("MILD", "MILD", "", "SEVERE", "", "SEVERE"), stringsAsFactors = FALSE)
  pages <- function(...) {
    p <- rtfreporter::plan_apply(suppressMessages(tpl_listing(
      dat, data = "ADAE", columns = list(list(vars = "USUBJID", label = "Subject"),
                                         list(vars = "AEDECOD", label = "Event")),
      by = "AESEV", ...)))
    names(p)
  }
  expect_true(any(grepl("(Missing)", pages(by_na_label = "(Missing)"), fixed = TRUE)))
  expect_false(any(grepl("(Missing)", pages(), fixed = TRUE)))
})

# Moved out of tests/testthat/test-listing-page-default.R (attic).

test_that("the listing template has one page size item, 22 rows", {
  skip_lp()
  d <- .lp_study(.lp_cols)
  on.exit(unlink(d, recursive = TRUE))
  writeLines(c("id: L-1", "kind: listing", "label: AEs",
               "template:",
               "  name: listing",
               "  data: ADAE", "  columns: [{vars: [USUBJID], label: Subject}]",
               # (no running header or footer: the page breaks are the plain ones)
               "page:", "  titles: {'1': {center: Listing 1}}",
               "  header: !unset", "  footer: !unset"),
             file.path(d, "spec", "outputs", "L-1.yml"))
  ro <- .lp_resolved(d)
  expect_identical(sum(.lp_fns(ro) == "plan_paginate_rows"), 1L)
  expect_identical(ro$content[[which(.lp_fns(ro) == "plan_paginate_rows")]]$args$max_rows, 22L)
  # (as a spec: the template's items, one page size, none added a second time)
  copy_series_templates(d, series = "tflspec_v1")
  sp <- tfl_template_to_spec(tfl_read_outputs(d)[["L-1"]], tfl_read_study_spec(d))
  expect_identical(sum(vapply(sp$content, function(it) identical(it$fn, "plan_paginate_rows"), NA)), 1L)
})

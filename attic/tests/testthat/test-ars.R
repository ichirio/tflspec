# Moved out of tests/testthat/test-ars.R (attic).

test_that("demog: the denominator is the fixed adsl_sub, so BIGN and nothing said", {
  x <- tpl_ars("demog")
  expect_identical(x$spec$analyses$denominator[x$spec$analyses$analysis_id == "CAT"],
                   "adsl_sub")
  ids <- vapply(x$ars$analyses, `[[`, "", "id")
  expect_false(any(grepl("NONMISS", ids)))
  for (id in grep("^An_T-DD_CAT_", ids, value = TRUE)) {
    expect_identical(den_op(x$ars, id)$den_an, "An_T-DD_BIGN")
  }
  expect_false(any(tfl_ars_unmapped(x$ars)$item == "denominator"))
})

test_that("summary on ADSL: the explicit adsl_sub denominator is BIGN (after #774)", {
  skip_if_not_installed("haven")
  x <- tpl_ars("summary", list(data = "ADSL"))
  cat_row <- x$spec$analyses[x$spec$analyses$analysis_id == "CAT", ]
  skip_if_not(!is.na(cat_row$denominator),
              "the summary expansion carries no explicit denominator yet (#774)")
  expect_identical(cat_row$denominator, "adsl_sub")
  ids <- vapply(x$ars$analyses, `[[`, "", "id")
  expect_false(any(grepl("NONMISS", ids)))
  for (id in grep("^An_T-DD_CAT_", ids, value = TRUE)) {
    expect_identical(den_op(x$ars, id)$den_an, "An_T-DD_BIGN")
  }
  expect_false(any(tfl_ars_unmapped(x$ars)$item == "denominator"))
})

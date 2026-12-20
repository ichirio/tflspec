# Moved out of tests/testthat/test-tpl-adsl-den.R (attic).

test_that("missing_row on summary and disposition: TRUE (default), FALSE, !unset", {
  for (tn in c("summary", "disposition")) {
    args <- if (identical(tn, "summary")) list(categorical = "SEX") else list()
    id <- if (identical(tn, "summary")) "CAT" else "DISP"
    on <- do.call(ad_expand, c(list(tn), args))
    expect_true("adsl_miss" %in% ad_sets(on), info = tn)
    expect_identical(ad_an(on, id)$data, "adsl_miss", info = tn)
    expect_identical(ad_an(on, id)$denominator, "adsl_sub", info = tn)
    expect_identical(do.call(ad_expand, c(list(tn), args, list(missing_row = TRUE))), on)
    for (v in list(FALSE, tfl_unset())) {
      off <- do.call(ad_expand, c(list(tn), args, list(missing_row = v)))
      expect_false("adsl_miss" %in% ad_sets(off), info = tn)
      expect_identical(ad_an(off, id)$data, "adsl_sub", info = tn)
      # (still over the analysis set: missing values are only left out of the counts)
      expect_identical(ad_an(off, id)$denominator, "adsl_sub", info = tn)
    }
    a <- tfl_tpl_args(tn)
    expect_identical(a$effective[a$param == "missing_row"], "TRUE", info = tn)
    expect_false(grepl("percentages stay over", a$doc[a$param == "missing_row"]), info = tn)
  }
  # demog keeps its own text
  a <- tfl_tpl_args("demog")
  expect_match(a$doc[a$param == "missing_row"], "percentages stay over the analysis set.", fixed = TRUE)
})

test_that("stf_t02_demog still rejects missing_row", {
  expect_false("missing_row" %in% tfl_tpl_args("stf_t02_demog")$param)
  # (its required arguments given, so that the missing_row check is reached)
  expect_error(ad_expand("stf_t02_demog", by = "TRT01A", continuous = "AGE", categorical = "SEX",
                         missing_row = FALSE),
               "there is no `missing_row` parameter")
})

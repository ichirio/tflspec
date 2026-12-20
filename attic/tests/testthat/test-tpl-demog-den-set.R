# Moved out of tests/testthat/test-tpl-demog-den-set.R (attic).

test_that("demog family: denominator is no parameter; summary and disposition keep it, the set by default", {
  expect_false("denominator" %in% tfl_tpl_args("demog")$param)
  expect_false("denominator" %in% tfl_tpl_args("stf_t02_demog")$param)
  expect_true("denominator" %in% tfl_tpl_args("summary")$param)
  expect_true("denominator" %in% tfl_tpl_args("disposition")$param)
  # (canon 1.38: the analysis set, passed explicitly; a Missing level made on it, row 361)
  s <- dd_expand("summary", categorical = "SEX")
  expect_identical(dd_an(s, "CAT")$denominator, "adsl_sub")
  expect_identical(dd_an(s, "CAT")$data, "adsl_miss")
  d <- dd_expand("disposition", categorical = "EOSSTT")
  expect_identical(dd_an(d, "DISP")$denominator, "adsl_sub")
  expect_identical(dd_an(d, "DISP")$data, "adsl_miss")
})

test_that("missing_row: TRUE (default) is the Missing step; FALSE and !unset turn it off", {
  on <- dd_expand("demog")
  expect_identical(dd_expand("demog", missing_row = TRUE), on)
  expect_true("adsl_miss" %in% vapply(on$ard$analysis_data, `[[`, "", "id"))
  for (v in list(FALSE, tfl_unset())) {
    off <- dd_expand("demog", missing_row = v)
    expect_false("adsl_miss" %in% vapply(off$ard$analysis_data, `[[`, "", "id"))
    cat <- dd_an(off, "CAT")
    expect_identical(cat$data, "adsl_sub")
    # (the percentages stay over the analysis set)
    expect_identical(cat$denominator, "adsl_sub")
    expect_identical(dd_an(off, "BIGN")$data, "adsl_sub")
  }
  a <- tfl_tpl_args("demog")
  expect_identical(a$effective[a$param == "missing_row"], "TRUE")
  expect_match(a$doc[a$param == "missing_row"], "^TRUE \\(default\\): a Missing row, last")
})

test_that("missing_row is no parameter of stf_t02_demog; summary and disposition have it (row 361)", {
  expect_false("missing_row" %in% tfl_tpl_args("stf_t02_demog")$param)
  expect_true("missing_row" %in% tfl_tpl_args("summary")$param)
  expect_true("missing_row" %in% tfl_tpl_args("disposition")$param)
  expect_error(dd_expand("stf_t02_demog", missing_row = FALSE), "there is no `missing_row` parameter")
  for (v in list(FALSE, tfl_unset())) {
    off <- dd_expand("summary", categorical = "SEX", missing_row = v)
    expect_identical(dd_an(off, "CAT")$data, "adsl_sub")
    expect_identical(dd_an(off, "CAT")$denominator, "adsl_sub")
  }
  # (stf_t02_demog keeps the Missing step)
  expect_true("adsl_miss" %in% vapply(dd_expand("stf_t02_demog")$ard$analysis_data, `[[`, "", "id"))
})
dd_cl <- function(values, labels = values) {
  Map(function(v, l) list(value = v, label = l), values, labels, USE.NAMES = FALSE)
}

test_that("demog family: the report's code lists get a Missing row only with missing values", {
  skip_on_cran()
  cl <- list(SEX = dd_cl(c("F", "M"), c("Female", "Male")), RACE = dd_cl(dd_race))
  for (tpl in c("demog", "stf_t02_demog")) {
    x <- tfl_template_expand(tpl, list(population = "SAF", by = "TRT01A", categorical = c("SEX", "RACE")),
                             codelists = cl, population = dd_pops)
    expect_null(x$codelists$SEX, info = tpl)
    expect_false("Missing" %in% unlist(x$codelists), info = tpl)
    txt <- dd_text(dd_study(template = tpl, codelists = cl))
    expect_true(any(grepl("^[^A-Za-z]*Female", txt)), info = tpl)
    expect_identical(sum(grepl("^[^A-Za-z]*Missing", txt)), 1L, info = tpl)
    expect_true(any(grepl("^[^A-Za-z]*Missing.*3 \\(3\\.8\\)", txt)), info = tpl)
    expect_false(any(grepl("Missing", dd_text(dd_study(blank_race = FALSE, template = tpl, codelists = cl)))),
                 info = tpl)
  }
  # (no code list: as before, RACE's Missing row alone, last)
  txt <- dd_text(dd_study())
  expect_identical(sum(grepl("^[^A-Za-z]*Missing", txt)), 1L)
})

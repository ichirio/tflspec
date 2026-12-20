# Moved out of tests/testthat/test-tpl-adsl-den.R (attic).

# Canon 1.38: every ARD analysis that takes a denominator passes it
# explicitly, and the default is the report's ADSL population (adsl_<pop>,
# the object BIGN counts).  summary, disposition and ae_overview; the
# Missing row of summary and disposition.  Fictional data only.

ad_pops <- list(list(id = "SAF", label = "Safety Analysis Set"))
ad_codelists <- list(TRT01A = c("Drug X", "Control"))
ad_expand <- function(name, ...) {
  # (batch 2: `by` required, no default; disposition's status variable too)
  a <- list(...)
  if (name %in% c("summary", "disposition", "ae_overview") && is.null(a$by)) a$by <- "TRT01A"
  if (name == "disposition" && is.null(a$categorical)) a$categorical <- "EOSSTT"
  tfl_template_expand(name, c(list(population = "SAF"), a),
                      codelists = ad_codelists, population = ad_pops)
}
ad_an <- function(x, id) Filter(function(a) identical(a$id, id), x$ard$analyses)[[1L]]
ad_sets <- function(x) vapply(x$ard$analysis_data, `[[`, "", "id")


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

test_that("summary (data ADSL), disposition and ae_overview carry denominator = adsl_sub", {
  s <- ad_expand("summary", categorical = "SEX", missing_row = FALSE)
  expect_identical(ad_an(s, "CAT")$denominator, "adsl_sub")
  expect_identical(ad_an(s, "CAT")$denominator, ad_an(s, "BIGN")$data)
  d <- ad_expand("disposition")
  expect_identical(ad_an(d, "DISP")$denominator, "adsl_sub")
  ae <- ad_expand("ae_overview")
  fl <- Filter(function(a) identical(a$method, "subjects"), ae$ard$analyses)
  expect_length(fl, 6L)
  for (a in fl) expect_identical(a$denominator, "adsl_sub", info = a$id)
  expect_identical(ad_an(ae, "BIGN")$data, "adsl_sub")
  # header_n "denominator" with no denominator is still "set"
  h <- ad_expand("ae_overview", header_n = "denominator")
  expect_identical(ad_an(h, "BIGN")$data, "adsl_sub")
})

test_that("summary on records keeps the records set as the denominator", {
  x <- ad_expand("summary", data = "ADAE", categorical = "AEBODSYS")
  cat <- ad_an(x, "CAT")
  expect_identical(cat$data, "adae_sub")
  expect_identical(cat$denominator, "adae_sub")
  expect_false(any(grepl("_m$", ad_sets(x))))
  # a given denominator keeps working
  y <- ad_expand("summary", categorical = "SEX", denominator = 50)
  expect_identical(ad_an(y, "CAT")$denominator, 50L)
})

test_that("missing_row = TRUE given with a data other than ADSL stops; the default has no effect", {
  expect_error(ad_expand("summary", data = "ADAE", categorical = "AEBODSYS", missing_row = TRUE),
               "summary: missing_row is for data ADSL")
  x <- ad_expand("summary", data = "ADAE", categorical = "AEBODSYS", missing_row = FALSE)
  expect_false(any(grepl("_m$", ad_sets(x))))
})

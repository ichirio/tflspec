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

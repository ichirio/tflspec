# tfl_review_spec() (R/review.R): the branches no other test reaches -- the
# definitions it cannot read, the analysis data whose source it cannot
# follow.  On the clean study of helper-review.R; fictional data only.

.cov_rv_rows <- function(r, rule) r[r$rule == rule, , drop = FALSE]

# ---- the definitions it cannot read ----------------------------------------

test_that("a table definition whose sheet is not a frame is one S01 row", {
  r <- tfl_review_spec(spec = list(tables = list(a = function() 1)))
  expect_identical(r$rule, "S01")
  expect_identical(r$level, "error")
  expect_match(r$message, "coerce")
})

test_that("a table definition its reader stops on is one S01 row", {
  local_mocked_bindings(.table_spec_problems = function(x) stop("a fictional stop"))
  r <- tfl_review_spec(spec = list(tables = data.frame(output_id = "T-1")))
  expect_identical(r$rule, "S01")
  expect_identical(r$message, "a fictional stop")
})

test_that("an ARD definition whose sheet is not a frame is one S01 row", {
  r <- tfl_review_spec(ard = list(analyses = list(function() 1)))
  expect_identical(r$rule, "S01")
  expect_identical(r$area, "spec")
})

test_that("a listing definition that cannot be built is one S01 row", {
  r <- tfl_review_spec(listings = list(listings = list(function() 1)))
  expect_identical(r$rule, "S01")
  expect_identical(r$area, "spec")
})

test_that("print() lists each row after the counts", {
  s <- .rv_study()
  s$ard$analyses$by[2] <- "context"
  r <- .rv_review(s)
  out <- capture.output(res <- print(r))
  expect_identical(res, r)
  expect_match(out[1L], "^<tfl_review> 1 error, ")
  expect_true(any(grepl("A15", out[-1L], fixed = TRUE)))
})

test_that("print() of an empty review says the counts only", {
  r <- .rv_review(.rv_study())
  out <- capture.output(print(r))
  expect_identical(out, "<tfl_review> 0 errors, 0 to check, 0 to set by hand")
})

test_that("a listing problem L01 does not know by its words is kept as it stands", {
  local_mocked_bindings(.listing_problems = function(x) {
    data.frame(message = "something odd: no `vars`", sheet = "listing_cols",
               output_id = "L-9", row = "1", field = "vars",
               stringsAsFactors = FALSE)
  })
  out <- tflspec:::.rv_listing_problems(list())
  expect_length(out, 1L)
  expect_identical(out[[1L]]$rule, "L01")
  expect_identical(out[[1L]]$message, "something odd: no `vars`")
})

# ---- what the analyses read ------------------------------------------------

test_that("an analysis inside a parent takes the parent's data", {
  a <- data.frame(output_id = "T-1", analysis_id = c("P", "C"),
                  method = c("cards::ard_stack", "categorical"),
                  data = c("adsl_sub", NA), parent = c(NA, "P"),
                  by = c("TRT01A", NA), variables = c(NA, "SEX"),
                  stringsAsFactors = FALSE)
  f <- tflspec:::.review_flat(a)
  expect_identical(f$analysis_id, "C")
  expect_identical(f$data, "adsl_sub")
})

test_that("an analysis whose data chain is broken has no source", {
  x <- tflspec:::.review_ard_sheets(.rv_study()$ard)
  a <- tflspec:::.review_flat(x$analyses)
  a$data[2] <- "no_such_data"
  expect_null(tflspec:::.review_source(x, a, 2L))
})

test_that("an analysis whose data is made by code has no source", {
  x <- tflspec:::.review_ard_sheets(.rv_study()$ard)
  x$analysis_data$code <- c(NA, NA, "adae_sub <- my_data()")
  a <- tflspec:::.review_flat(x$analyses)
  expect_null(tflspec:::.review_source(x, a, 5L))
})

test_that("an analysis with no data takes its dataset from its analysis set", {
  x <- tflspec:::.review_ard_sheets(.rv_study()$ard)
  a <- tflspec:::.review_flat(x$analyses)
  a$data <- NA_character_
  a$dataset <- NA_character_
  a$population_id <- "SAF"
  a$where <- c(NA, "AGE > 50", NA, NA, NA)
  s <- tflspec:::.review_source(x, a, 2L)
  expect_identical(s$dataset, "ADSL")
  expect_identical(s$population_id, "SAF")
  expect_identical(s$where, "AGE > 50")
})

# ---- rules on the ARD definition -------------------------------------------

test_that("A06: a strata variable also analysed is named by `strata`", {
  s <- .rv_study()
  s$ard$analyses$strata <- c(NA, NA, "SEX", NA, NA)
  r <- .cov_rv_rows(.rv_review(s), "A06")
  expect_identical(r$field, "strata")
  expect_identical(r$row, "SEX")
})

test_that("A15: a derived column named as an R reserved word", {
  s <- .rv_study()
  s$ard$populations$derive[1] <- "TRUE = AGE > 50"
  r <- .cov_rv_rows(.rv_review(s), "A15")
  expect_identical(r$sheet, "populations")
  expect_identical(r$row, s$ard$populations$population_id[1])
  expect_identical(r$field, "derive")
})

test_that("A15: an analysis data deriving a column named as one of the ARD's own", {
  s <- .rv_study()
  s$ard$analysis_data$derive <- c(NA, NA, "stat = 1")
  r <- .cov_rv_rows(.rv_review(s), "A15")
  expect_identical(r$sheet, "analysis_data")
  expect_identical(r$output_id, "T-2")
})

# ---- rules on the table definition -----------------------------------------

test_that("a sheet with no rows gives a report no rows of its own", {
  d <- data.frame(output_id = character(), cols = character())
  expect_identical(tflspec:::.review_rows(d, "T-1"), d)
  expect_null(tflspec:::.review_rows(NULL, "T-1"))
})

test_that("T03 skips a cells row for no variable when the report has two kinds", {
  s <- .rv_study()
  s$spec$cells <- rbind(s$spec$cells,
    data.frame(output_id = "T-1", variable = NA, row = "x",
               template = "{n} {mean}"))
  r <- .rv_review(s)
  expect_identical(nrow(.cov_rv_rows(r, "T03")), 0L)
})

test_that("T03: a cells row for no variable in a report of one kind names the report", {
  s <- .rv_study()
  s$ard$analyses <- s$ard$analyses[-c(1, 3), ]
  s$spec$cells <- rbind(s$spec$cells,
    data.frame(output_id = "T-1", variable = NA, row = "x", template = "{p}"))
  r <- .cov_rv_rows(.rv_review(s), "T03")
  expect_identical(r$output_id, "T-1")
  expect_match(r$message, "T-1")
})

test_that("C01 has nothing to say when no code list is written", {
  x <- tflspec:::.review_ard_sheets(.rv_study()$ard)
  sp <- list(codelists = data.frame(output_id = character(), variable = character()))
  expect_identical(tflspec:::.rule_c01(sp, x), list())
})

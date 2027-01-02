# The study's code lists note which of them are asked for (tflplanner#933)

la_lists <- function() .lists_noting(list(SEX = c(F = "Female"), RACE = c(W = "White")))

test_that("a list asked for by name is noted, found or not; lists read whole are all of them", {
  cl <- la_lists()
  asked <- function(f) .lists_asked(f)$asked
  expect_identical(asked(function() cl$SEX), "SEX")
  expect_identical(asked(function() cl[["RACE"]]), "RACE")
  expect_identical(asked(function() cl[c("SEX", "AGE")]), c("AGE", "SEX"))
  expect_identical(asked(function() cl$AGE), "AGE")
  for (f in list(names, length, as.list, function(x) lapply(x, length), function(x) x[[1L]])) {
    expect_true("*" %in% asked(function() f(cl)))
  }
  # (the values are the plain list's)
  expect_identical(cl$SEX, c(F = "Female"))
  expect_null(cl$AGE)
  expect_identical(cl["SEX"], list(SEX = c(F = "Female")))
  expect_identical(names(cl), c("SEX", "RACE"))
})

test_that("one inside another gives its names to both, unless it says not", {
  cl <- la_lists()
  out <- .lists_asked(function() {
    cl$SEX
    inner <- .lists_asked(function() cl$RACE)
    .lists_asked(function() cl$AGE, outer = FALSE)
    inner$asked
  })
  expect_identical(out, list(value = "RACE", asked = c("RACE", "SEX")))
  # (one that stops leaves the outer one noting)
  out <- .lists_asked(function() {
    try(.lists_asked(function() stop("no")), silent = TRUE)
    cl$SEX
  })
  expect_identical(out$asked, "SEX")
  # nobody notes outside
  cl$SEX
  expect_null(.lists_note$names)
})

test_that("a kept answer gives its names again each time it is taken", {
  cl <- la_lists()
  get <- function() .lists_asked(function() .keep_pure("lists-asked-test", "k", function() cl$SEX))$asked
  expect_identical(get(), "SEX")
  expect_identical(get(), "SEX")
  twice <- function() .lists_asked(function() .once("lists-asked-test", "k", function() cl$RACE))$asked
  .call_once_open()
  on.exit(.call_once_close())
  expect_identical(twice(), "RACE")
  expect_identical(twice(), "RACE")
})

test_that("a study with no list at all: the first one added is asked for", {
  d <- system.file("extdata", "spec-yaml", package = "tflspec")
  s <- tfl_read_study_spec(d)
  o <- tfl_read_outputs(d)[["T-14-1-1"]]
  o$codelists <- NULL
  s$codelists <- .lists_noting(list())
  expect_true("*" %in% .lists_asked(function() .fold_open_codelists(o, s))$asked)
  spec <- list(analyses = data.frame(output_id = "T-14-1-1", variables = "SEX"))
  expect_true("*" %in% .lists_asked(function() .report_open_rows(s, spec, o, data.frame()))$asked)
})

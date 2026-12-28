# The risky ways of writing in R/ are counted per file by what the code
# parses to (helper-risky-writing.R), against the numbers kept in
# risky-writing.csv (file, kind, n).  More than kept: red, with the file, the
# line and the rule's words.  Fewer: red too -- lower the number (the numbers
# only go down; none is raised by hand).  A place that is right carries
# `# safe: <reason>` on its line or the line above, and is not counted.

test_that("risky writing in R/ is no more and no fewer than the kept numbers", {
  src <- testthat::test_path("..", "..", "R")
  skip_if_not(dir.exists(src), "the package's R/ sources are not here (an installed check)")
  r <- rw_check(src, testthat::test_path("risky-writing.csv"))
  expect_length(r$unknown_kind, 0L)
  expect(length(r$more) == 0L, paste(r$more, collapse = "\n"))
  expect(length(r$fewer) == 0L, paste(r$fewer, collapse = "\n"))
})

test_that("the counting finds what it says, by the parsed code", {
  d <- withr::local_tempdir()
  writeLines(c(
    "f <- function(x) {",
    "  a <- tryCatch(g(x), error = function(e) NULL)",
    "  b <- tryCatch(g(x), error = function(e) { stop(e) })",
    "  # safe: a missing file is the normal case here",
    "  c <- tryCatch(g(x), error = function(e) NA)",
    "  d <- tryCatch(g(x), error = function(e) character(0)) # safe:",
    "  try(g(x), silent = TRUE)",
    "  k <- try(g(x), silent = TRUE)",
    "  suppressWarnings(as.numeric(x))",
    "  suppressMessages(library(utils))",
    "  tryCatch(g(x), warning = function(w) NULL)",
    "  y <- paste0('f(', x, ')')",
    "  eval(parse(text = y))",
    "  eval(parse(text = 'f(1)'))",
    "  yaml::yaml.load(sprintf('a: %s', x))",
    "  writeLines(paste0('a: ', x), 'out.yml')",
    "  writeLines(paste0('a: ', x), file.path(d, 'out.yml'))",
    "  # tryCatch(g(x), error = function(e) NULL) in a comment, 'suppressWarnings(1)' in a string",
    "}"), file.path(d, "a.R"))
  s <- rw_scan(d)
  got <- function(kind, counted = TRUE) sort(s$line[s$kind == kind & s$counted == counted])
  expect_equal(got("swallowed"), c(2L, 6L, 7L))          # line 6's `# safe:` has no reason
  expect_equal(got("swallowed", FALSE), 5L)
  expect_equal(got("suppressed"), c(9L, 10L))
  expect_equal(got("pasted_code"), c(13L, 15L, 16L))
  expect_false(any(s$line %in% c(3L, 8L, 11L, 14L, 17L, 18L)))
})

test_that("the check says file, line and rule when there are more, and asks to lower when fewer", {
  d <- withr::local_tempdir()
  writeLines(c("f <- function() {", "  tryCatch(g(), error = function(e) NULL)", "}"), file.path(d, "a.R"))
  k <- file.path(d, "kept.csv")
  writeLines(c("file,kind,n", "a.R,swallowed,0"), k)
  r <- rw_check(d, k)
  expect_match(r$more, "a.R :: swallowed.*line 2.*error is thrown away", all = FALSE)
  writeLines(c("file,kind,n", "a.R,swallowed,2"), k)
  r <- rw_check(d, k)
  expect_length(r$more, 0L)
  expect_match(r$fewer, "lower the number in the csv to 1")
})

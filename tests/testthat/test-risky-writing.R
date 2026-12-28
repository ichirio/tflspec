# The risky ways of writing in R/ are counted per file by what the code
# parses to (helper-risky-writing.R), against the numbers kept in
# risky-writing.csv (file, kind, n).  More than kept: red, with the file, the
# line and the rule's words.  Fewer: red on a developer's PC (lower the
# numbers with rw_lower(); none is raised by hand), only said on CI, where
# several PRs that each take some away would make next red by their order.  A place that is right carries
# `# safe: <reason>` on its line or the line above, and is not counted.

test_that("risky writing in R/ is no more than the kept numbers (and no fewer off CI)", {
  src <- testthat::test_path("..", "..", "R")
  skip_if_not(dir.exists(src), "the package's R/ sources are not here (an installed check)")
  r <- rw_check(src, testthat::test_path("risky-writing.csv"))
  expect_length(r$unknown_kind, 0L)
  expect(length(r$more) == 0L, paste(r$more, collapse = "\n"))
  # fewer than kept: red on a developer's PC; on CI it is said and passes (several
  # PRs that each take some away would else make next red by their order)
  if (nzchar(Sys.getenv("CI")) && !identical(Sys.getenv("RW_FEWER_RED"), "true")) {
    if (length(r$fewer)) message("risky-writing: fewer than kept (run rw_lower() to lower the numbers):\n", paste(r$fewer, collapse = "\n"))
    succeed()
  } else {
    expect(length(r$fewer) == 0L, paste(r$fewer, collapse = "\n"))
  }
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

test_that("rw_lower writes the csv downwards only", {
  d <- withr::local_tempdir()
  writeLines(c("f <- function() {", "  tryCatch(g(), error = function(e) NULL)", "}"), file.path(d, "a.R"))
  k <- file.path(d, "kept.csv")
  writeLines(c("file,kind,n", "a.R,swallowed,3", "a.R,suppressed,2", "b.R,swallowed,1"), k)
  rw_lower(d, k)
  got <- utils::read.csv(k)
  expect_equal(got$n[got$file == "a.R" & got$kind == "swallowed"], 1L)
  expect_equal(nrow(got), 1L)                            # the rows that fell to 0 went
  writeLines(c("file,kind,n", "a.R,swallowed,0"), k)
  rw_lower(d, k)                                          # a place beyond kept is not added
  expect_equal(nrow(utils::read.csv(k)), 0L)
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

test_that("a kind asked once a file counts the rows of the parse data it gives", {
  d <- withr::local_tempdir()
  writeLines(c("f <- function(p) {", "  a <- p$sheets", "  # safe: a name of the schema", "  b <- p$sheets", "  c <- p$other", "}"), file.path(d, "a.R"))
  dollar <- structure(function(pd) which(pd$token == "SYMBOL" & pd$text == "sheets"), whole = TRUE)
  s <- rw_scan(d, c(rw_kinds, list(sheets = dollar)), c(rw_words, sheets = "a $sheets"))
  s <- s[s$kind == "sheets", ]
  expect_equal(s$line[s$counted], 2L)
  expect_equal(s$line[!s$counted], 4L)
  expect_equal(s$rule, rep("a $sheets", 2L))
})

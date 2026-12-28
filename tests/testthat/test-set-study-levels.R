# set_study_levels(): the study's own lists on a data where the report did not
# define the variable (spec 2-3-11-4 to 2-3-11-6).  Fictional values only.

ssl_env <- function() {
  e <- new.env()
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = e)
  e
}

test_that("set_study_levels(): the listed codes first, in the list's order; a code with no record stays a level", {
  e <- ssl_env()
  cl <- c(B = "Beta", A = "Alpha", C = "Gamma")
  d <- data.frame(G = c("A", "B", "A", NA), stringsAsFactors = FALSE)
  r <- e$set_study_levels(d, G = cl)
  expect_identical(levels(r$G), c("B", "A", "C"))
  expect_identical(as.character(r$G), c("A", "B", "A", NA))
  expect_true(isTRUE(attr(r$G, "codelist")))
  # a list without names: its values are the codes
  expect_identical(levels(e$set_study_levels(d, G = c("B", "A"))$G), c("B", "A"))
})

test_that("set_study_levels(): a value the list lacks does not stop; it comes after, in the factor's order, else alphabetical", {
  e <- ssl_env()
  cl <- c(B = "Beta", A = "Alpha")
  d <- data.frame(G = c("Z", "A", "Y", "B"), stringsAsFactors = FALSE)
  expect_identical(levels(e$set_study_levels(d, G = cl)$G), c("B", "A", "Y", "Z"))
  # a factor (order_levels() put it in its numeric pair's order): the extras keep that order
  d$G <- factor(d$G, levels = c("Z", "Y", "A", "B"))
  expect_identical(levels(e$set_study_levels(d, G = cl)$G), c("B", "A", "Z", "Y"))
})

test_that("set_study_levels(): a blank is missing; a numeric column and a column with none of the codes are left alone", {
  e <- ssl_env()
  d <- data.frame(G = c("A", " ", "B"), N = c(2, 1, 3), H = c("p", "q", "r"), stringsAsFactors = FALSE)
  r <- e$set_study_levels(d, G = c("B", "A"), N = c("1", "2"), H = c("x", "y"))
  expect_identical(as.character(r$G), c("A", NA, "B"))
  expect_identical(levels(r$G), c("B", "A"))
  expect_identical(r$N, d$N)
  expect_identical(r$H, d$H)
  # a name the data do not have is no step
  expect_identical(e$set_study_levels(d, NOPE = "a"), d)
})

test_that("drop_study_levels(): after the rows are kept, a listed value with no record is no level for that variable", {
  e <- ssl_env()
  cl <- c(ALT = "ALT", AST = "AST", BILI = "Bilirubin")
  d <- data.frame(P = c("AST", "ALT", "XYZ"), Q = c("x", "x", "x"), stringsAsFactors = FALSE)
  # (a step after the list's takes a test's records: its level goes too)
  r <- dplyr::filter(e$set_study_levels(d, P = cl), P != "ALT")
  expect_identical(levels(r$P), c("ALT", "AST", "BILI", "XYZ"))
  r <- e$drop_study_levels(r, "P", "Q", "NOPE")
  expect_identical(levels(r$P), c("AST", "XYZ"))
  # (a column with no list is left as it is)
  expect_identical(r$Q, c("x", "x"))
})

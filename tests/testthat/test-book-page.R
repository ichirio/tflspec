# tflspec#1369: the standard page has the book's page slot ({BOOK_PAGE}) as its own centred footer line, below the
# program path and time; `book_page: false` in a template's or report's `page:` takes it out

std_page <- function() {
  f <- file.path(tfl_series_dir("tflspec_v1"), "templates", "page_standard.yml")
  yaml::read_yaml(f, handlers = list(r = function(x) x))$page
}
footer_texts <- function(pg) vapply(pg$footer, function(l) paste(unlist(l), collapse = "|"), "")

test_that("the standard page ends its footer with the book page's slot, in the middle", {
  pg <- std_page()
  last <- pg$footer$last
  expect_length(last, 2L)
  expect_match(last[[1L]]$left, "{PROGRAM_FULL}", fixed = TRUE)
  expect_identical(last[[2L]], list(center = "{BOOK_PAGE}"))
  r <- .page_resolve(pg, NULL, NULL)
  expect_identical(unname(footer_texts(r))[length(r$footer)], "{BOOK_PAGE}")
  expect_identical(length(r$footer), 2L)
})

test_that("the small page has the same slot line", {
  f <- file.path(tfl_series_dir("tflspec_v1"), "templates", "page_small.yml")
  last <- yaml::read_yaml(f, handlers = list(r = function(x) x))$page$footer$last
  expect_identical(last[[2L]], list(center = "{BOOK_PAGE}"))
})

test_that("book_page: false takes the slot's line out; true or absent leaves it; the key is not passed on", {
  pg <- std_page()
  expect_identical(length(.page_resolve(pg, NULL, list(book_page = FALSE))$footer), 1L)
  expect_null(.page_resolve(pg, NULL, list(book_page = FALSE))$book_page)
  expect_identical(length(.page_resolve(pg, NULL, list(book_page = TRUE))$footer), 2L)
  expect_null(.page_resolve(pg, NULL, list(book_page = TRUE))$book_page)
  expect_identical(length(.page_resolve(c(pg, list(book_page = FALSE)), NULL, NULL)$footer), 1L)
  # a page of another look with no slot: unchanged
  small <- list(footer = list(last = list(list(left = "{PROGRAM_FULL}"))))
  expect_identical(length(.page_resolve(small, NULL, list(book_page = FALSE))$footer), 1L)
})

test_that("book_page is a key of `page:` and takes true or false only", {
  expect_identical(nrow(.page_key_problems(list(book_page = FALSE), "t.yml")), 0L)
  p <- .page_key_problems(list(book_page = "no"), "t.yml")
  expect_identical(nrow(p), 1L)
  expect_match(p$text, "true or false", fixed = TRUE)
})

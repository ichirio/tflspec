# The words of a check's row stand in its call, or in .check_sentences: there
# they can be read, tested and shown in another language.  A row that hands
# over a text made elsewhere (a variable, another error's words) is counted.

# The .check_rows() calls of the package: their function and their message
row_calls <- function() {
  out <- list()
  ns <- asNamespace("tflspec")
  for (n in setdiff(ls(ns, all.names = TRUE), c(".check_rows", ".check_say"))) {
    walk <- function(e) {
      if (is.call(e) && identical(e[[1L]], quote(.check_rows))) {
        # (a row's `...` handed on: its message is with the caller)
        e2 <- as.call(Filter(function(x) !identical(x, quote(...)), as.list(e)))
        out[[length(out) + 1L]] <<- list(f = n, message = as.list(match.call(ns$.check_rows, e2))$message)
      }
      if (is.call(e) || is.pairlist(e)) {
        for (i in seq_along(e)) if (!identical(e[[i]], quote(expr = ))) walk(e[[i]])
      }
    }
    if (is.function(ns[[n]])) walk(body(ns[[n]]))
  }
  out
}

# Whether an expression says words of its own: a text with a space in it
# (a variable's name, a pattern or a separator has none between letters)
says_words <- function(e) {
  if (is.character(e)) return(any(grepl("[[:alpha:]]{2}.* .*[[:alpha:]]", e)))
  if (is.call(e)) return(any(vapply(as.list(e)[-1L], function(x) !identical(x, quote(expr = )) && says_words(x), NA)))
  FALSE
}

test_that("no more of the check's rows hand over a text made elsewhere", {
  calls <- row_calls()
  calls <- Filter(function(x) !is.null(x$message), calls)
  expect_gt(length(calls), 50L)
  other <- Filter(function(x) !says_words(x$message), calls)
  # A new one: write its words in the call, or as a sentence of
  # .check_sentences said by .check_say().  The number may only fall.
  expect_lte(length(other), 22L,
             label = paste0("rows with no words of their own (", length(other), ": ",
                            toString(sort(vapply(other, `[[`, "", "f"))), ")"))
})

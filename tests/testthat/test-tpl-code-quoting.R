# A value with a quote or a backslash in a template's argument is written
# into the generated code escaped: the code parses and holds the value as it
# was given (tflspec#1179, E1)

# The R code a template expanded to: its `where`, `derive`, `code`, `post`
# and `steps` fields and every `!r` value
qc_code <- function(x, nm = "") {
  if (is.list(x)) {
    return(unlist(Map(function(el, n) qc_code(el, n), unclass(x), names(x) %||% rep("", length(x))),
                  use.names = FALSE))
  }
  if (is.character(x) && (inherits(x, "tfl_r") || nm %in% c("where", "derive", "code", "post", "steps"))) {
    return(as.character(x))
  }
  character()
}

# The string constants of some R code
qc_strings <- function(e) {
  if (is.character(e)) return(e)
  if (is.call(e) || is.expression(e)) return(unlist(lapply(as.list(e), qc_strings)))
  character()
}

qc_values <- c("A\"B", "A\\B", "A\"\\\\B\\")

test_that("the quoting helper escapes a quote and a backslash", {
  for (v in qc_values) {
    expect_identical(eval(parse(text = q(v))), v)
  }
  expect_identical(q(c("a", NA)), c("\"a\"", "NA"))
  expect_identical(q("A\tB\nC"), "\"A\\tB\\nC\"")
  expect_identical(q(1.5), "\"1.5\"")
})

test_that("the quoting helper writes a letter beyond ASCII so that R reads it back", {
  v <- c("\u30c6\u30b9\u30c8 \"a\"", "caf\u00e9\\", "\U0001F600", "plain")
  # (where R runs in UTF-8 the letter stays as it is: the code stays readable)
  if (isTRUE(l10n_info()[["UTF-8"]])) expect_identical(q(v[1L]), "\"\u30c6\u30b9\u30c8 \\\"a\\\"\"")
  for (s in v) expect_identical(eval(parse(text = q(s), encoding = "UTF-8")), s)
  # (elsewhere it is \u escaped, never base R's <U+30C6>)
  a <- vapply(v, .q_ascii, "", USE.NAMES = FALSE)
  expect_identical(a[1:3], c("\"\\u30c6\\u30b9\\u30c8 \\\"a\\\"\"", "\"caf\\u00e9\\\\\"",
                             "\"\\U0001f600\""))
  expect_false(any(grepl("<U+", a, fixed = TRUE)))
  for (i in seq_along(v)) expect_identical(eval(parse(text = a[i])), v[i])
})

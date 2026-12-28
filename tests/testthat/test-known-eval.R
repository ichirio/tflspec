# What a check runs of a condition: only known functions, in an environment
# that does not reach the global one.  A condition with another function is
# not counted: no value, no error.  Fictional data.

test_that(".known_eval(): known functions are counted, on the data and as a constant", {
  df <- data.frame(A = c("x", "y", NA), N = c(1, 5, 9), stringsAsFactors = FALSE)
  expect_identical(.known_eval(quote(A == "x"), df), c(TRUE, FALSE, NA))
  expect_identical(.known_eval(quote(!is.na(A) & N > 2 | A %in% c("x")), df), c(TRUE, TRUE, FALSE))
  expect_identical(.known_eval(quote(c("a", "b"))), c("a", "b"))
  expect_identical(.known_eval("png"), "png")
  expect_identical(.known_eval(10), 10)
  expect_identical(.known_eval(quote(dplyr::between(N, 2, 6)), df), c(FALSE, TRUE, FALSE))
  expect_identical(.known_eval(quote(toupper(substr(A, 1, 1))), df), c("X", "Y", NA))
  # (case_when() with its formulas, as the samples' derived columns have)
  expect_identical(.known_eval(quote(dplyr::case_when(A == "x" ~ "one", N > 4 ~ "big", .default = "other")), df),
                   c("one", "big", "big"))
  # (the formula's environment is the closed one: a function of the global environment on either side is not reached)
  assign("tf_global_fn", function(x) { file.create(file.path(tempdir(), "TRACE_known")); x }, envir = globalenv())
  withr::defer(rm("tf_global_fn", envir = globalenv()))
  expect_null(.known_eval(quote(dplyr::case_when(A == "x" ~ tf_global_fn("one"), .default = "o")), df))
  expect_null(.known_eval(quote(dplyr::case_when(tf_global_fn(A) == "x" ~ "one", .default = "o")), df))
  expect_false(file.exists(file.path(tempdir(), "TRACE_known")))
})

test_that(".known_eval(): another function is not counted -- no value, no error, nothing run", {
  f <- file.path(withr::local_tempdir(), "TRACE")
  assign("study_flag", function(x) { file.create(f); x == "x" }, globalenv())
  makeActiveBinding("MARKER_B", function() { file.create(f); 1 }, globalenv())
  withr::defer(rm(list = c("study_flag", "MARKER_B"), envir = globalenv()))
  df <- data.frame(A = c("x", "y"), stringsAsFactors = FALSE)
  for (e in list(quote(study_flag(A)), quote(A == "x" & study_flag(A)), quote(file.create(f)),
                 quote(Sys.setenv(X = "1")), quote(utils::head(A)), quote(base::system("true")),
                 quote(local(A)), quote(eval(quote(A))), quote(A == "x" & MARKER_B > 0),
                 quote(get("study_flag")("x")), quote(stats::setNames(A, A)))) {
    expect_no_error(r <- .known_eval(e, df))
    expect_null(r, info = paste(deparse(e), collapse = ""))
    expect_false(file.exists(f), info = paste(deparse(e), collapse = ""))
  }
  # (a name of the global environment is not a variable here)
  expect_null(.known_eval(quote(MARKER_B > 0), df))
  expect_false(file.exists(f))
})

test_that(".known_eval(): the environment is the known functions and nothing above it", {
  env <- .known_env()
  expect_identical(parent.env(env), emptyenv())
  expect_false(exists("study_flag", envir = env))
  expect_false(exists("file.create", envir = env))
  expect_true(exists("is.na", envir = env, inherits = FALSE))
})

test_that(".known_eval(): a column cannot hide a function, and a method defined in the global environment is not found", {
  f <- file.path(withr::local_tempdir(), "TRACE")
  assign("==.trace_cls", function(e1, e2) { file.create(f); rep(TRUE, length(unclass(e1))) }, globalenv())
  assign("is.na.trace_cls", function(x) { file.create(f); rep(FALSE, length(unclass(x))) }, globalenv())
  withr::defer(rm(list = c("==.trace_cls", "is.na.trace_cls"), envir = globalenv()))
  df <- data.frame(c = c("a", "b"), is.na = 1:2, T_ = c("x", "y"), stringsAsFactors = FALSE)
  df$K <- structure(c("x", "y"), class = "trace_cls")
  # (a column named like a function: the function is called, as in any R)
  expect_identical(.known_eval(quote(c %in% c("a")), df), c(TRUE, FALSE))
  expect_identical(.known_eval(quote(is.na(c)), df), c(FALSE, FALSE))
  # (a column of a class with a method in the global environment: not dispatched to it)
  r <- .known_eval(quote(K == "x"), df)
  r2 <- .known_eval(quote(is.na(K)), df)
  expect_false(file.exists(f))
})

test_that("a condition with a function not on the list is said once as a note's text", {
  .not_checked_open()
  withr::defer(.not_checked_close())
  expect_null(.known_eval(quote(my_company_fn(AGE) > 3 & toupper(SEX) == "M")))
  expect_null(.known_eval(quote(other::fn(AGE))))
  expect_null(.known_eval(quote(my_company_fn(AGE))))
  expect_equal(.not_checked_take(), c(
    "arguments of my_company_fn not checked: the function isn't known here",
    "arguments of other::fn not checked: the function isn't known here"))
  expect_equal(.known_eval(quote(nchar("abc") > 2 & toupper("a") == "A")), TRUE)
  expect_length(.not_checked_take(), 0L)
})

test_that("the functions people write in a condition are counted: dates, formats, nulls, constants", {
  df <- data.frame(D = as.Date(c("2020-01-01", "2021-06-01")), S = c("a", ""), N = c(1, 2),
                   stringsAsFactors = FALSE)
  expect_equal(.known_eval(quote(D >= as.Date("2021-01-01")), df), c(FALSE, TRUE))
  expect_equal(.known_eval(quote(nzchar(S) & !is.null(N)), df), c(TRUE, FALSE))
  expect_equal(.known_eval(quote(sprintf("%s-%s", S, N) %in% c("a-1")), df), c(TRUE, FALSE))
  expect_equal(.known_eval(quote(format(N) == "1"), df), c(TRUE, FALSE))
  expect_equal(.known_eval(quote(!duplicated(S)), df), c(TRUE, TRUE))
  expect_equal(.known_eval(quote({ N > pi - 2 }), df), c(FALSE, TRUE))
  expect_true(.known_eval(quote(T & !F)))
  expect_equal(.known_eval(quote(S %in% LETTERS), df), c(FALSE, FALSE))
})

test_that("a method of the global environment for a column's class is not reached", {
  trace <- file.path(tempdir(), "TRACE_s3")
  unlink(trace)
  assign("sort.zzcls", function(x, decreasing = FALSE, ...) { file.create(trace); x }, envir = globalenv())
  assign("==.zzcls", function(e1, e2) { file.create(trace); TRUE }, envir = globalenv())
  withr::defer(rm(list = c("sort.zzcls", "==.zzcls"), envir = globalenv()))
  df <- data.frame(N = 1:2)
  df$X <- structure(c(2, 1), class = "zzcls")
  expect_equal(.known_eval(quote(sort(X)[1L] == 1), df), TRUE)
  expect_false(file.exists(trace))
})

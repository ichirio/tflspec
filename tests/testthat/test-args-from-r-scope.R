# A card's field text read back as R (tfl_args_from_r()) is code unless it is a
# constant on its own.  What is on the user's R session is not part of that:
# `toupper(x)` with an `x` in the global environment stays the code.

test_that("SR0512 SR1477 tfl_args_from_r: a call that names an object or function of the user's session stays R", {
  assign("x", "mine", envir = globalenv())
  assign("n", 5L, envir = globalenv())
  assign("sq", function(v) v^2, envir = globalenv())
  on.exit(rm(list = c("x", "n", "sq"), envir = globalenv()), add = TRUE)
  r <- function(fn, txt, k) {
    v <- tfl_args_from_r(fn, txt)[[k]]
    expect_s3_class(v, "tfl_r")
    as.character(unclass(v))
  }
  expect_identical(r("plan_titles", "toupper(x)", "titles"), "toupper(x)")
  expect_identical(r("plan_titles", "paste(\"T\", n)", "titles"), "paste(\"T\", n)")
  expect_identical(r("plan_paginate_rows", "max_rows = sq(3)", "max_rows"), "sq(3)")
  expect_identical(r("plan_style", "table_width_pct = n * 10", "table_width_pct"), "n * 10")
  expect_identical(r("forest_hr", "heading = toupper(x)", "heading"), "toupper(x)")
})

test_that("SR1477 tfl_args_from_r: a call is never run to decide how to store it; a constant written out is its value", {
  # (code of R's own stays code too: the user wrote code)
  expect_s3_class(tfl_args_from_r("plan_titles", "toupper(\"a\")")$titles, "tfl_r")
  expect_s3_class(tfl_args_from_r("plan_titles", "paste(\"T\", 1:3)")$titles, "tfl_r")
  expect_s3_class(tfl_args_from_r("plan_paginate_rows", "max_rows = 2 + 3")$max_rows, "tfl_r")
  # (a constant: c(), list(), cell_rows(), a sign)
  expect_identical(tfl_args_from_r("plan_titles", "c(\"a\", \"b\")")$titles, c("a", "b"))
  expect_identical(tfl_args_from_r("table_plan", "cols = \"TRT\", rows = c(group = \"variable\")")$rows,
                   list(group = "variable"))
  h <- tfl_args_from_r("plan_col_header", "header = data.frame(line = c(\"1\", \"2\"), text = c(\"a\", \"b\"))")$header
  expect_false(inherits(h, "tfl_r"))
  p <- tfl_args_from_r("plan_cells", "prob = list(is.na(estimate) ~ \"NE\", \"{estimate}\")")$prob
  expect_length(p, 2L)
  # (a range of two numbers; the constructor with its package's name)
  expect_identical(tfl_args_from_r("plan_titles", "c(1:3, 5)")$titles, c(1, 2, 3, 5))
  own <- tfl_args_from_r("plan_cells", "prob = list(rtfreporter::cell_rows(\"{n}\"))")$prob
  expect_identical(own, tfl_args_from_r("plan_cells", "prob = list(cell_rows(\"{n}\"))")$prob)
  expect_s3_class(own[[1L]], "cell_rows")
  expect_s3_class(tfl_args_from_r("plan_titles", "1:n")$titles, "tfl_r")
  # (a data.frame or list that holds a call of the user's stays code)
  assign("n", 5L, envir = globalenv())
  on.exit(rm("n", envir = globalenv()), add = TRUE)
  expect_s3_class(tfl_args_from_r("plan_col_header", "header = data.frame(line = n)")$header, "tfl_r")
})

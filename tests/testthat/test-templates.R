# ---- listing: `by` divides the listing (a page or a block a value) ----------------

test_that("the templates sheet: the population column (or the args cell's) is the template's set argument (A2-T)", {
  t <- data.frame(output_id = c("A", "B", "C", "D", "E"), kind = "table", label = "x",
                  population = c("ITT", NA, "SAF", "SAF", "ITT"),
                  template = c("demog", "demog", "demog", "demog", "hierarchical"), by = "TRT01A", where = NA,
                  args = c(NA, "population=ITT", "population=SAF", "population=ITT", NA))
  rows <- data.frame(output_id = c("A", "B", "C", "D", "E"), param = "continuous", value = "AGE", label = NA)
  # (D: two different ones stop; the others read)
  expect_error(tflspec:::.tpl_sheets_decode(t, rows), "the set is written twice", fixed = TRUE)
  t <- t[t$output_id != "D", ]
  r <- tflspec:::.tpl_sheets_decode(t, rows)
  # (the column, else the cell's: the set argument; never `common:`)
  expect_identical(vapply(r[c("A", "B", "C")], function(x) x$template$args$population, ""),
                   c(A = "ITT", B = "ITT", C = "SAF"))
  expect_true(all(vapply(r, function(x) is.null(x$common), NA)))
  expect_identical(r$E$template$args$population, "ITT")
})

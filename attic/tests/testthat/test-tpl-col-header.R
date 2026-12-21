# Moved out of tests/testthat/test-tpl-col-header.R (attic).

# bug (a): a template's header and a report card's lines left in one call
test_that("a later plan_col_header(lines) put together with a header keeps lines only", {
  items <- list(tfl_item("plan_col_header", list(header = list(ch_cell("1", ".values", text = "{col}")))),
                tfl_item("plan_col_header", list(lines = list(c(row_label = "", .values = "{col}")))))
  m <- suppressMessages(tflspec:::.plan_merge_repeats(items, "T"))
  expect_length(m, 1L)
  expect_identical(names(m[[1L]]$args), "lines")
  # and the other way round; an argument of neither stays
  items <- list(tfl_item("plan_col_header", list(lines = list(c(.values = "{col}")), values = list(n = TRUE))),
                tfl_item("plan_col_header", list(header = list(ch_cell("1", ".values")))))
  m <- suppressMessages(tflspec:::.plan_merge_repeats(items, "T"))
  expect_setequal(names(m[[1L]]$args), c("values", "header"))
  # a study's items by verb (tfl_tpl(study = ))
  s <- tflspec:::.tpl_study_items(list(plan_col_header = list(header = list(ch_cell("1", ".values"))),
                                       plan_col_header = list(lines = list(c(.values = "{col}")))))
  expect_identical(names(s[[1L]]$args), "lines")
})

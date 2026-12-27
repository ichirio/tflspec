# Moved out of tests/testthat/test-types.R (attic).

test_that("codelists are literal with ADaM data", {
  adam <- tfl_example_adam()
  expect_match(tfl_fig_forest(adam), 'levels = c("Drug A", "Drug B")', fixed = TRUE)
})

test_that("forest marks non-estimable subgroups as NE", {
  adam <- tfl_example_adam()
  env <- run_code(tfl_fig_forest(adam, style = "or"))
  expect_true("NE" %in% env$est_df$txt)
  expect_true(all(is.na(env$est_df$est[env$est_df$txt == "NE"])))
})

test_that("swimmer subtype: bars from a start variable", {
  adam <- tfl_example_adam()
  code <- tfl_fig_swimmer(adam, start = "TRTSDY", end = "TRTEDY", x_max = 24)
  expect_match(code, "geom_segment(aes(x = TRTSDY, xend = TRTEDY", fixed = TRUE)
  expect_match(code, "mutate(across(c(TRTSDY, TRTEDY", fixed = TRUE)
  expect_no_error(run_code(code))
  expect_error(tfl_fig_swimmer(start = "TRTSDY"), "needs `end`")
})

test_that("unknown columns are reported when ADaM data is given", {
  adam <- tfl_example_adam()
  expect_error(tfl_fig_forest(adam, subgroups = "NOPE"), "no column")
})

test_that("new types work through the Excel plot list", {
  adam <- tfl_example_adam()
  rows <- data.frame(plot_id = c("F1", "F2", "F3"), type = c("forest", "ae_dot", "individual"),
                     style = c("hr", "incidence", "spaghetti"), param = c("PFS", NA, "AST"),
                     group = NA, args = c(NA, "top = 5", NA))
  code <- tfl_fig_list_code(rows, adam)
  expect_match(code[["F1"]], 'PARAMCD == "PFS"', fixed = TRUE)
  expect_match(code[["F2"]], "n = 5", fixed = TRUE)
  expect_match(code[["F3"]], 'PARAMCD == "AST"', fixed = TRUE)
})

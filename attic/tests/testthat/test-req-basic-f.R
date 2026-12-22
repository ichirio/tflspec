# Moved out of tests/testthat/test-req-basic-f.R (attic).

test_that("SR0904 tfl_fig_list_template() makes the figure list's Excel scaffold", {
  path <- withr::local_tempfile(fileext = ".xlsx")
  tfl_fig_list_template(tfl_example_adam(), path)
  expect_true(all(c("plots", "styles", "args") %in% openxlsx::getSheetNames(path)))
})

test_that("SR0909 tfl_fig_list_code() makes the code of every row of the figure list", {
  skip_if_not_installed("patchwork")
  adam <- tfl_example_adam()
  path <- withr::local_tempfile(fileext = ".xlsx")
  tfl_fig_list_template(adam, path)
  code <- tfl_fig_list_code(path, adam)
  expect_named(code, c("F-14.2.1", "F-14.2.2", "F-14.2.3"))
})

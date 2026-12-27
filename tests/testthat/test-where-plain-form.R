# `where: {VAR: value}` -- a condition as variable and value (SR1531 ff.).
# The tests are named by their SR rows; this file grows with the build.

# a small real ARD, as plan_filter() reads it (the normalized frame: the
# list columns of cards are text there)
wpf_plan <- function() {
  ad <- as.data.frame(tflspec::adsl)
  a <- cards::ard_stack(ad, .by = ARM, cards::ard_tabulate(variables = c(SEX, RACE)),
                        .overall = FALSE, .missing = FALSE)
  rtfreporter::table_plan(rtfreporter::normalize_ard(a), cols = "ARM", rows = c(group = "variable"))
}
wpf_rows <- function(p) suppressMessages(nrow(rtfreporter::plan_apply(p, "table")))

test_that("SR1531 plan_filter: one value, several values and a variable with them keep the rows plain R keeps, on the ARD's key columns", {
  skip_if_not_installed("cards")
  p <- wpf_plan()
  expect_identical(wpf_rows(p), 6L)
  # (SEX has two levels, RACE four: a row a level of the key variable)
  expect_identical(wpf_rows(rtfreporter::plan_filter(p, variable_level == "F")), 1L)
  expect_identical(wpf_rows(rtfreporter::plan_filter(p, variable_level %in% c("F", "M"))), 2L)
  expect_identical(wpf_rows(rtfreporter::plan_filter(p, variable == "RACE" & variable_level %in% c("ASIAN", "WHITE"))), 2L)
  expect_identical(wpf_rows(rtfreporter::plan_filter(p, group1_level %in% c("Placebo", "Drug X"))), 6L)
})

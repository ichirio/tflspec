# The old quick KM (tfl_fig_km(), the plot list sheets): AVAL's unit from
# AVALU by tte_time(), "as_is" AVAL as it is, and the number at risk from the
# KM table's ARD converted from the data's own unit as the curve is

km_code_text <- function(code) paste(unlist(code), collapse = "\n")

# the script of a quick KM spec with its time_unit option set to `unit`
km_code_unit <- function(unit, ...) {
  spec <- attr(tfl_fig_km(...), "spec")
  o <- spec$options
  o$value[o$key == "time_unit"] <- unit
  spec$options <- o
  km_code_text(tfl_fig_code(spec))
}

test_that("as_is keeps AVAL as it is: no tte_time() step", {
  code <- km_code_unit("as_is")
  expect_false(grepl("tte_time(", code, fixed = TRUE))
  expect_match(code, "km_fit <- survfit2(", fixed = TRUE)
  expect_match(code, 'labs(x = "Time", ', fixed = TRUE)
  # with the table's ARD: its times are used as they are, no unit kept
  code <- km_code_unit("as_is", ard = "km_table_ard")
  expect_false(grepl("tte_time(", code, fixed = TRUE))
  expect_false(grepl("km_unit", code, fixed = TRUE))
  expect_match(code, "  time   = as.numeric(unlist(km_ard$variable_level)),\n", fixed = TRUE)
  expect_no_error(parse(text = code))
})

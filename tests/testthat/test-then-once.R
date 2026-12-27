# #1614: a step of the template that a report has written out is done once.

then_of <- function(d, id, row = "adtte_sub") {
  st <- tfl_read_study_spec(d)
  o <- tfl_resolve_output(tfl_read_output(file.path(d, "spec", "outputs", paste0(id, ".yml"))), st)
  for (r in o$ard$analysis_data) if (identical(r$id, row)) return(as.character(unclass(r$then)))
  NULL
}
then_report <- function(d, id, then, block = FALSE) {
  base <- c("param: OS", "by: TRT01P", "population: ITT", "ref_group: Control")
  more <- if (block) c("data:", "  - id: adtte_sub", "    then: !r |", paste0("      ", strsplit(then, "\n")[[1]]))
          else c("data:", "  - id: adtte_sub", paste0("    then: !r '", gsub("'", "''", then), "'"))
  ts_report(d, id, base, more = more)
}

test_that("a step written out as the template's own stands once", {
  d <- ts_study()
  ts_report(d, "S-0", c("param: OS", "by: TRT01P", "population: ITT", "ref_group: Control"))
  own <- then_of(d, "S-0")
  then_report(d, "S-1", own)
  got <- then_of(d, "S-1")
  expect_equal(lengths(regmatches(got, gregexpr("tte_time", got))), 1L)
  expect_false(grepl("step of the template", got))
  expect_true(grepl("^# the report's step", got))
  # with a comment line of the person's
  then_report(d, "S-2", paste0("# mine\n", own), block = TRUE)
  got <- then_of(d, "S-2")
  expect_equal(lengths(regmatches(got, gregexpr("tte_time", got))), 1L)
  expect_true(grepl("# mine", got, fixed = TRUE))
})

test_that("a step that is not the same stays, the report's first", {
  d <- ts_study()
  then_report(d, "S-3", "dplyr::mutate(AVAL = AVAL / 7)")
  got <- then_of(d, "S-3")
  expect_true(grepl("AVAL / 7", got, fixed = TRUE))
  expect_true(grepl("step of the template", got))
  expect_lt(regexpr("AVAL / 7", got, fixed = TRUE)[1], regexpr("tte_time", got)[1])
})

test_that("a step written twice inside one piece stays", {
  th <- "# the report's step\nx |> y() |> y()\n# step of the template t\nz()"
  expect_equal(tflspec:::.then_once_one(th), th)
  th2 <- "# the report's step\nx() |>\n# step of the template t\nx()"
  expect_equal(tflspec:::.then_once_one(th2), "# the report's step\nx()")
})

test_that("two templates' steps written out in one report step are dropped, one only is not guessed", {
  both <- "# the report's step\na() |> b()\n# step of the template u\na() |>\n# step of the template t\nb()"
  expect_equal(tflspec:::.then_once_one(both), "# the report's step\na() |> b()")
  part <- "# the report's step\na() |> c()\n# step of the template u\na() |>\n# step of the template t\nb()"
  expect_equal(tflspec:::.then_once_one(part), part)
  other <- "# the report's step\nb() |> a()\n# step of the template u\na() |>\n# step of the template t\nb()"
  expect_equal(tflspec:::.then_once_one(other), other)
})

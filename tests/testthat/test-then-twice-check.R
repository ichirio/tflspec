# SR1553: a step of the report's data `then:` that is the template's own step
# (after the `{...}` are filled) runs twice: a warning, the program as written.

tt_report <- function(d, id, then, block = FALSE, row = "adtte_sub") {
  base <- c("param: OS", "by: TRT01P", "population: ITT", "ref_group: Control")
  more <- if (block) c("data:", paste0("  - id: ", row), "    then: !r |", paste0("      ", strsplit(then, "\n")[[1]]))
          else c("data:", paste0("  - id: ", row), paste0("    then: !r '", gsub("'", "''", then), "'"))
  ts_report(d, id, base, more = more)
}
tt_own <- function(d) {
  ts_report(d, "S-0", c("param: OS", "by: TRT01P", "population: ITT", "ref_group: Control"))
  st <- tfl_read_study_spec(d)
  o <- tfl_resolve_output(tfl_read_output(file.path(d, "spec", "outputs", "S-0.yml")), st)
  for (r in o$ard$analysis_data) if (identical(r$id, "adtte_sub")) return(as.character(unclass(r$then)))
}
tt_warn <- function(d, id) {
  chk <- suppressMessages(tfl_check_spec(tfl_read_study_spec(d), output_id = id))
  chk[grepl("runs twice", chk$message), , drop = FALSE]
}

test_that("SR1553: the template's step written out in the report's then: is a warning, once for each", {
  d <- ts_study()
  own <- tt_own(d)
  tt_report(d, "S-1", own)
  w <- tt_warn(d, "S-1")
  expect_equal(nrow(w), 1L)
  expect_equal(w$level, "warning")
  expect_match(w$message, "runs twice")
  expect_match(w$message, "adtte_sub")
  expect_match(w$message, "t_survival")
  expect_match(w$message, "tte_time", fixed = TRUE)
  # a comment line of the person's: still the same R
  tt_report(d, "S-2", paste0("# mine\n", own), block = TRUE)
  expect_equal(nrow(tt_warn(d, "S-2")), 1L)
})

test_that("SR1553: a different step, or no step of the report's, gives no warning", {
  d <- ts_study()
  tt_report(d, "S-3", "dplyr::mutate(AVAL = AVAL / 7)")
  expect_equal(nrow(tt_warn(d, "S-3")), 0L)
  ts_report(d, "S-4", c("param: OS", "by: TRT01P", "population: ITT", "ref_group: Control"))
  expect_equal(nrow(tt_warn(d, "S-4")), 0L)
})

test_that("SR1553: a step the report repeats inside its own then: gives no warning", {
  d <- ts_study()
  tt_report(d, "S-5", "dplyr::mutate(AVAL = AVAL / 7) |> dplyr::mutate(AVAL = AVAL / 7)")
  expect_equal(nrow(tt_warn(d, "S-5")), 0L)
})

test_that("SR1553: a step equal before the filling counts once and runs once, no warning", {
  d <- ts_study()
  ts_report(d, "S-6", c("param: OS", "by: TRT01P", "population: ITT", "ref_group: Control"),
            more = c("data:", "  - id: adtte_sub", "    then: !r '{rec_then}'"))
  o <- tfl_resolve_output(tfl_read_output(file.path(d, "spec", "outputs", "S-6.yml")), tfl_read_study_spec(d))
  th <- unlist(lapply(o$ard$analysis_data, function(r) if (identical(r$id, "adtte_sub")) as.character(unclass(r$then))))
  expect_false(grepl("step of the template", th, fixed = TRUE))
  chk <- tt_warn(d, "S-6")
  expect_equal(nrow(chk), 0L)
})

test_that("SR1553: two owners, the report's one step holds both steps written out: one warning for each", {
  th <- "# the report's step\na() |> b()\n# step of the template u\na() |>\n# step of the template t\nb()"
  res <- list(ard = list(analysis_data = list(list(id = "r1", then = th))))
  w <- tflspec:::.then_twice_rows(res, "X")
  expect_equal(nrow(w), 2L)
  expect_match(w$message[1], "template u")
  expect_match(w$message[2], "template t")
  # only one of them written out: the one is named
  th2 <- "# the report's step\na() |> c()\n# step of the template u\na() |>\n# step of the template t\nb()"
  expect_equal(nrow(tflspec:::.then_twice_rows(list(ard = list(analysis_data = list(list(id = "r1", then = th2)))), "X")), 0L)
})

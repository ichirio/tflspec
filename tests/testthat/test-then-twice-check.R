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

test_that("SR1553: two owners, the report's pipe holds the steps written out: each template's step is named, by the single steps", {
  chk <- function(th) tflspec:::.then_twice_rows(list(ard = list(analysis_data = list(list(id = "r1", then = th)))), "X")
  # both templates' steps in one pipe of the report's: one warning for each
  both <- "# the report's step\na() |> b()\n# step of the template u\na() |>\n# step of the template t\nb()"
  w <- chk(both)
  expect_equal(nrow(w), 2L)
  expect_match(w$message[1], "template u")
  expect_match(w$message[2], "template t")
  # only one of them in the report's pipe, beside a step of its own: that one is named
  part <- "# the report's step\na() |> c()\n# step of the template u\na() |>\n# step of the template t\nb()"
  w <- chk(part)
  expect_equal(nrow(w), 1L)
  expect_match(w$message, "template u")
  # in the middle of a longer pipe, and the order of the report's own
  mid <- "# the report's step\nc() |> a() |> d()\n# step of the template u\na()"
  expect_equal(nrow(chk(mid)), 1L)
  # a template's steps are named when they stand in order next to each other, not apart or turned
  two <- "# the report's step\n%s\n# step of the template u\na() |> b()"
  expect_equal(nrow(chk(sprintf(two, "x() |> a() |> b() |> y()"))), 1L)
  expect_equal(nrow(chk(sprintf(two, "a() |> x() |> b()"))), 0L)
  expect_equal(nrow(chk(sprintf(two, "b() |> a()"))), 0L)
  # the same function with another argument is no match; the same one with other layout is
  expect_equal(nrow(chk("# the report's step\ndplyr::filter(X == 1)\n# step of the template u\ndplyr::filter(Y == 1)")), 0L)
  expect_equal(nrow(chk("# the report's step\ndplyr::filter(X   ==  1) |> c()\n# step of the template u\ndplyr::filter(X == 1)")), 1L)
  # a pipe inside a call's brackets is not a step of the outer pipe
  expect_equal(nrow(chk("# the report's step\nf(a() |> b())\n# step of the template u\nb()")), 0L)
  # a step the report repeats inside its own piece, no template step: no warning
  expect_equal(nrow(chk("# the report's step\na() |> a()\n# step of the template u\nz()")), 0L)
})

test_that("SR1553: a report's own step over the template's, saved with a changed label and read again, is named once", {
  d <- ts_study()
  own <- tt_own(d)
  # the file such a save writes: the report's own step, then the template's, each under its comment, in one then:
  both <- paste0("# the report's step\ndplyr::mutate(AVAL = AVAL / 7) |>\n", "# step of the template t_survival\n", sub("^# the report's step\n", "", own))
  tt_report(d, "S-7", both, block = TRUE)
  expect_equal(nrow(tt_warn(d, "S-7")), 1L)
})

test_that("SR1553: a template step that only checks the data written out again is no warning", {
  th <- "# the report's step\ntfl_check_values(\"AVALC\", c(\"CR\", \"PR\")) |> set_levels(AVALC = c(\"CR\", \"PR\"))\n# step of the template u\ntfl_check_values(\"AVALC\", c(\"CR\", \"PR\"))"
  expect_equal(nrow(tflspec:::.then_twice_rows(list(ard = list(analysis_data = list(list(id = "r1", then = th)))), "X")), 0L)
})

test_that("SR1553: a step with `[[ ]]` does not hide the pipe behind it", {
  ps <- tflspec:::.pipe_steps
  expect_length(ps("mutate(A = x[[1]]) |> filter(B == y[[\"k\"]][1]) |> c()"), 3L)
  expect_length(ps("x[[1]] |> f(a() |> b()) |>"), 2L)
})

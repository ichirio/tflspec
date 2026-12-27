# A text a report gives a template reaches R only where the template puts it.
# A made-up company template with a param used (a) only in a `when:`, (b) in a
# `derive:` of R, (c) in a card its `when:` leaves out, (d) in a card placed only
# for another param's value, (e) through two templates that rename it; and one
# with no declared kind.  Each: the text is a row where it lands (or the value
# is refused), and nothing runs when the report is resolved and checked.

tp_study <- function(root) {
  d <- ep_study(root)
  tp <- file.path(d, "spec", "series", "tflspec_v1", "templates")
  file.copy(file.path(testthat::test_path("fixtures", "trace-tpl"), c("x_trace.yml", "x_outer.yml")), tp)
  d
}

tp_rows <- function(d, tname, args) {
  trace <- file.path(tempdir(), "TRACE_tpl_param")
  unlink(trace)
  pl <- sprintf("file.create(\"%s\")", trace)
  f <- file.path(d, "spec", "outputs", "X-xt.yml")
  writeLines(c("id: X-xt", "label: xt", "kind: table", "template:", paste0("  name: tflspec_v1/", tname),
               "  population: SAF", "  by: [TRT01A]", "  continuous: [AGE]",
               unlist(lapply(names(args), function(k) sprintf("  %s: %s", k,
                 if (identical(args[[k]], "PAYLOAD")) sprintf("'%s'", pl) else args[[k]])))), f)
  st <- tfl_read_study_spec(d)
  rows <- suppressMessages(suppressWarnings(tfl_spec_r_exprs(f, study = st, resolved = TRUE)))
  o <- tfl_read_output(f)
  suppressMessages(try(tfl_resolve_output(o, st), silent = TRUE))
  suppressMessages(suppressWarnings(try(tfl_check_spec(st, output_id = "X-xt", adam = TRUE), silent = TRUE)))
  list(rows = rows[grepl("file.create", paste(rows$text, rows$error), fixed = TRUE), ], ran = file.exists(trace))
}

test_that("a made-up company template: the text a report gives it is seen where it lands, and nothing runs", {
  skip_on_cran()
  d <- tp_study(withr::local_tempdir())
  # (a) a `when:` takes yes/no: another value is refused with its kind
  r <- tp_rows(d, "x_trace", list(p_when = "PAYLOAD"))
  expect_true(any(r$rows$kind == "param")); expect_false(r$ran)
  # (b) a derived value of R, placed in a card: the card's R holds it
  r <- tp_rows(d, "x_trace", list(p_derive = "PAYLOAD"))
  expect_true(any(r$rows$kind == "r")); expect_false(r$ran)
  # (c) a card its `when:` leaves out: not in the report, so nowhere to run
  for (a in c("p_off", "p_ca")) {
    r <- tp_rows(d, "x_trace", setNames(list("PAYLOAD"), a))
    expect_true(nrow(r$rows) > 0L); expect_false(any(r$rows$kind == "r")); expect_false(r$ran)
  }
  # (d) a card placed for another param's value: seen when that value is given
  r <- tp_rows(d, "x_trace", list(p_other = "PAYLOAD", p_flag = "b"))
  expect_true(any(r$rows$kind == "r")); expect_false(r$ran)
  # (e) through two templates, each renaming the param: left out, plain; placed, R
  r <- tp_rows(d, "x_outer", list(q_in = "PAYLOAD"))
  expect_false(any(r$rows$kind == "r")); expect_false(r$ran)
  r <- tp_rows(d, "x_outer", list(q_in = "PAYLOAD", p_when = "true"))
  expect_true(any(r$rows$kind == "r")); expect_false(r$ran)
  # no declared kind: placed, it is R; the template's `when:` is yes/no
  r <- tp_rows(d, "x_trace", list(p_free = "PAYLOAD"))
  expect_true(any(r$rows$kind == "r")); expect_false(r$ran)
})

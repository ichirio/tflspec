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
  # (c) a card its `when:` leaves out: not in the report today, but the param's name
  # stands in the template's `!r` text, so the draft's value is judged as R always
  # (adopted, the switch turned on, it would run)
  for (a in c("p_off", "p_ca")) {
    r <- tp_rows(d, "x_trace", setNames(list("PAYLOAD"), a))
    expect_true(any(r$rows$kind == "field")); expect_false(r$ran)
  }
  # (d) a card placed for another param's value: judged as R whichever value is given
  r <- tp_rows(d, "x_trace", list(p_other = "PAYLOAD"))
  expect_true(any(r$rows$kind == "field")); expect_false(r$ran)
  r <- tp_rows(d, "x_trace", list(p_other = "PAYLOAD", p_flag = "b"))
  expect_true(any(r$rows$kind %in% c("r", "field"))); expect_false(r$ran)
  # (e) through two templates, each renaming the param: R, left out or placed
  r <- tp_rows(d, "x_outer", list(q_in = "PAYLOAD"))
  expect_true(any(r$rows$kind == "field")); expect_false(r$ran)
  # a text that stands in no `!r` text of the template stays plain
  r <- tp_rows(d, "x_trace", list(p_flag = "PAYLOAD"))
  expect_false(any(r$rows$kind %in% c("r", "field"))); expect_false(r$ran)
  r <- tp_rows(d, "x_outer", list(q_in = "PAYLOAD", p_when = "true"))
  expect_true(any(r$rows$kind == "r")); expect_false(r$ran)
  # no declared kind: placed, it is R; the template's `when:` is yes/no
  r <- tp_rows(d, "x_trace", list(p_free = "PAYLOAD"))
  expect_true(any(r$rows$kind == "r")); expect_false(r$ran)
})

test_that("the arguments of f_forest_hr that land in a row's R field are R, written plain or not", {
  skip_on_cran()
  d <- ep_study(withr::local_tempdir())
  st <- tfl_read_study_spec(d)
  f <- file.path(d, "spec", "outputs", "X-f_forest_hr.yml")
  base <- readLines(f, encoding = "UTF-8")
  for (pl in c("zz_fn()", "x | zz_fn()", "x = zz_fn()", "~ zz_fn()")) {
    y <- sub("subgroup_vars: \\[SEX\\]", sprintf("subgroup_vars: ['%s']", pl), base)
    writeLines(y, f, useBytes = TRUE)
    r <- suppressMessages(suppressWarnings(tfl_spec_r_exprs(f, study = st)))
    hit <- r[grepl("zz_fn", paste(r$text, r$error), fixed = TRUE) & r$kind %in% c("field", "r", "column"), ]
    expect_true(nrow(hit) > 0L, info = paste("subgroup_vars", pl))
    y <- sub("where: !r SEX == \"F\"", sprintf("where: '%s'", pl), base)
    writeLines(y, f, useBytes = TRUE)
    r <- suppressMessages(suppressWarnings(tfl_spec_r_exprs(f, study = st)))
    hit <- r[grepl("zz_fn", paste(r$text, r$error), fixed = TRUE) & r$kind %in% c("field", "r"), ]
    expect_true(nrow(hit) > 0L, info = paste("conditions", pl))
  }
})

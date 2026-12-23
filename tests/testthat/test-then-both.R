# A report's `then:` on a data row its template has too runs before the
# template's step, not replacing it (SR1380; SR1334 names it as its exception).  Fictional data only.

tb_resolve <- function(nm, extra_args = character(), own = character(), id = "X-1") {
  lines <- c(paste0("id: ", id), paste0("label: ", nm), ep_reports[[nm]], extra_args,
             if (length(own)) c("data:", own))
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(lines, f)
  tfl_template_resolve(tfl_read_output(f), study = NULL)
}
tb_row <- function(o, id) o$data[[match(id, vapply(o$data, function(r) as.character(unlist(r$id))[1L], ""))]]

test_that("SR1380: a report's then runs first, then the template's; the comments say whose", {
  o <- tb_resolve("f_km", extra_args = "  time_unit: months",
                  own = c("  - id: adtte_sub", "    then: !r 'dplyr::mutate(WEEKS = AVAL / 7)'"))
  th <- as.character(tb_row(o, "adtte_sub")$then)
  expect_true(regexpr("WEEKS", th, fixed = TRUE) < regexpr("tte_time", th, fixed = TRUE))
  expect_match(th, "# the report's step", fixed = TRUE)
  expect_match(th, "# step of the template f_km", fixed = TRUE)
  # the pieces of the program: both steps, in the order they run
  steps <- .then_steps(th)
  expect_length(steps, 2L)
  expect_match(steps[[1L]], "WEEKS", fixed = TRUE)
  expect_match(steps[[2L]], "tte_time", fixed = TRUE)
  # no change where the report writes none, or the same step
  o0 <- tb_resolve("f_km", extra_args = "  time_unit: months")
  expect_identical(as.character(tb_row(o0, "adtte_sub")$then), "tte_time(\"months\")")
  # `then: !unset` takes the template's step away: the row has none
  un <- tb_resolve("f_km", own = c("  - id: adtte_sub", "    then: !unset"))
  expect_null(tb_row(un, "adtte_sub")$then)
})

test_that("SR1380: f_km in months with a report's then: the times are months, as survfit gives them by hand", {
  skip_if_not_installed("survival")
  skip_if_not_installed("dplyr")
  o <- tb_resolve("f_km", extra_args = c("  time_unit: months"),
                  own = c("  - id: adtte_sub", "    then: !r 'dplyr::mutate(WEEKS = AVAL / 7)'"))
  th <- as.character(tb_row(o, "adtte_sub")$then)
  d <- tflspec::adtte
  d <- d[d$PARAMCD == "TTSKIN", ]
  d$AVALU <- "DAYS"
  env <- new.env(parent = .fig_pkg_env("dplyr"))
  eval(parse(text = tfl_helpers_code()), env)
  env$df <- d
  out <- eval(parse(text = paste0("df |>\n", th)), env)
  # the report's step saw the days (weeks = days / 7), the template's made months
  expect_equal(out$WEEKS, d$AVAL / 7)
  expect_equal(out$AVAL, d$AVAL / 30.4375)
  f1 <- survival::survfit(survival::Surv(out$AVAL, out$CNSR == 0) ~ 1)
  f2 <- survival::survfit(survival::Surv(d$AVAL / 30.4375, d$CNSR == 0) ~ 1)
  expect_equal(unname(summary(f1)$table["median"]), unname(summary(f2)$table["median"]))
})

test_that("SR1380: a report's then that removes a column the template's step needs stops, naming column, row and report", {
  expect_error(
    tb_resolve("f_forest_hr", own = c("  - id: adtte_sub", "    then: !r 'dplyr::select(-TRT01A)'"), id = "F-77"),
    "F-77: data.*adtte_sub.*`TRT01A`")
})

test_that("SR1380: the owner of a step through a template chain: the nearest to the report first", {
  mk <- function(then) list(list(id = "r", then = tfl_r(then)))
  a <- .rows_over(NULL, mk("dplyr::mutate(a = 1)"), "base_tpl")
  b <- .rows_over(a$rows, mk("dplyr::mutate(b = 2)"), "child_tpl", a$from)
  r <- .rows_over(b$rows, mk("dplyr::mutate(c = 3)"), "report", b$from)
  th <- as.character(r$rows[[1L]]$then)
  expect_true(regexpr("c = 3", th, fixed = TRUE) < regexpr("b = 2", th, fixed = TRUE))
  expect_true(regexpr("b = 2", th, fixed = TRUE) < regexpr("a = 1", th, fixed = TRUE))
  expect_match(th, "step of the template child_tpl", fixed = TRUE)
  expect_match(th, "step of the template base_tpl", fixed = TRUE)
})

test_that("SR1380: the report's step may end with a newline (YAML block), a comment, CRLF or tabs; the pipe stays after its last code and the program text parses", {
  both <- function(report_then, tpl_then = "tte_time(\"days\")") {
    base <- list(list(id = "r", then = tfl_r(tpl_then)))
    .rows_over(base, list(list(id = "r", then = tfl_r(report_then))), "report")$rows[[1L]]$then
  }
  texts <- c("dplyr::filter(AVAL > 12)\n",                                  # a YAML block `|`
             "dplyr::filter(AVAL > 12) # long only",                        # a trailing comment
             "dplyr::filter(AVAL > 12)\n# the last line is a comment\n",
             "# a comment first\ndplyr::filter(AVAL > 12) |>\n  dplyr::mutate(a = 1)",   # several steps
             "dplyr::filter(AVAL > 12)\r\n",                                # CRLF
             "\tdplyr::filter(\tAVAL > 12)\t")
  for (tx in texts) {
    th <- as.character(unclass(both(tx)))
    expect_false(grepl("(^|\n)\\s*\\|>", th), info = tx)
    expect_silent(parse(text = th))
    expect_length(tflspec:::.then_steps(th), if (grepl("several|mutate", tx)) 3L else 2L)
  }
  # the report's own text is not changed by the pipe: its comment stays on its line
  expect_match(as.character(unclass(both("dplyr::filter(AVAL > 12) # long only"))), "|> # long only", fixed = TRUE)
})

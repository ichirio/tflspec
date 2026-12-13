# A template's check: list (tflspec#851) and the derive operation given:

chk_run <- function(check, env = list(), params = names(env), origins = character()) {
  env <- tflspec:::.tr_derive(NULL, env, params, "t/x", origins)
  tflspec:::.tr_check(check, env, params, origins, "t/x", "who()")
}

test_that("SR0109: check: a fail that is something stops with the filled message", {
  chk <- list(list(fail = list("if" = "{x}", then = "{y}"), message = "x with {y} is wrong."))
  expect_error(chk_run(chk, list(x = TRUE, y = "Q")), "^who\\(\\): t/x: x with Q is wrong\\.$")
  expect_null(chk_run(chk, list(x = FALSE, y = "Q")))
  expect_null(chk_run(chk, list(x = TRUE, y = NULL)))
  expect_null(chk_run(NULL))
})

test_that("check: items are worked out in order; the first that fails stops", {
  chk <- list(list(fail = list(value = "{a}"), message = "first"),
              list(fail = list(value = "{b}"), message = "second"))
  expect_error(chk_run(chk, list(a = TRUE, b = TRUE)), "first")
  expect_error(chk_run(chk, list(a = FALSE, b = TRUE)), "second")
})

test_that("check: an unknown key, a missing fail or message, a check that is not a list stop", {
  env <- list(a = TRUE)
  expect_error(chk_run(list(list(fail = list(value = "{a}"), message = "m", why = "x")), env),
               "template t/x: check: item 1: why is not a key")
  expect_error(chk_run(list(list(fail = list(value = "{a}"))), env), "item 1 needs message")
  expect_error(chk_run(list(list(message = "m")), env), "item 1 needs fail")
  expect_error(chk_run("a", env), "template t/x: check: is a list")
  expect_error(chk_run(list(a = list(fail = list(value = "{a}"), message = "m")), env),
               "is a list of items")
  expect_error(chk_run(list("a"), env), "item 1 is a map")
  expect_error(chk_run(list(list(fail = list(nth = "{a}"), message = "m")), env),
               "item 1 fail: write one operation")
})

test_that("check: args names the params the rule asks for: the required-argument error", {
  chk <- list(list(fail = list("if" = "{a}", "else" = TRUE), message = "Give a or b.", args = list("a", "b")))
  e <- tryCatch(chk_run(chk, list(a = NULL, b = NULL)), error = identity)
  expect_s3_class(e, "tflspec_template_args_missing")
  expect_identical(conditionMessage(e), "who(): t/x: Give a or b.")
  expect_identical(e$args, c("a", "b"))
  expect_true(e$any)
  expect_null(chk_run(chk, list(a = TRUE, b = NULL)))
  expect_error(chk_run(list(list(fail = list(value = "{a}"), message = "m", args = list(1))),
                       list(a = TRUE)), "item 1: args lists the template's params")
  # (a param a template below unset: the rule asks for the others; none
  # left, the plain error)
  e <- tryCatch(chk_run(list(list(fail = list(value = "{a}"), message = "m", args = list("z", "a"))),
                        list(a = TRUE)), error = identity)
  expect_identical(e$args, "a")
  e <- tryCatch(chk_run(list(list(fail = list(value = "{a}"), message = "m", args = list("z"))),
                        list(a = TRUE)), error = identity)
  expect_false(inherits(e, "tflspec_template_args_missing"))
  expect_identical(conditionMessage(e), "who(): t/x: m")
  # tflspec_summary: neither continuous nor categorical, the screen's note
  e <- tryCatch(tfl_template_resolve(list(id = "T-1", kind = "table",
                                          template = list(name = "tflspec_v1/tflspec_summary",
                                                          by = "TRT01A"))),
                error = identity)
  expect_s3_class(e, "tflspec_template_args_missing")
  expect_setequal(e$args, c("continuous", "categorical"))
})

test_that("given: true only for an argument the report set; unknown names stop", {
  env <- list(p = "page", q = NULL, r = 1)
  org <- c(p = "template", q = "report", r = "series")
  e <- tflspec:::.tr_derive(list(
    one = list(given = "q"), two = list(given = list("p", "q")),
    none = list(given = list("p", "r"))), env, names(env), "t/x", org)
  expect_true(e$one)
  expect_true(e$two)
  expect_null(e$none)
  expect_error(tflspec:::.tr_derive(list(a = list(given = "zz")), env, names(env), "t/x", org),
               "given: zz is not a param of the template")
  expect_error(tflspec:::.tr_derive(list(a = list(given = "p", sep = ",")), env, names(env), "t/x", org),
               "given takes no sep")
})

lck_resolve <- function(...) {
  tfl_template_resolve(list(id = "X", kind = "listing", template = c(
    list(name = "tflspec_v1/tflspec_listing", from = "ADAE",
         columns = list(list(vars = "USUBJID"))), list(...))))
}

test_that("tflspec_listing: by_break block needs exactly one by variable", {
  expect_error(lck_resolve(by = c("TRT01A", "AESEV"), by_break = "block"),
               "tflspec_v1/tflspec_listing: by_break: block needs exactly one `by` variable; got TRT01A, AESEV\\.")
  expect_no_error(lck_resolve(by = "TRT01A", by_break = "block"))
  expect_no_error(lck_resolve(by = c("TRT01A", "AESEV"), by_break = "page"))
})

test_that("tflspec_listing: by_heading is not used with by_break block", {
  expect_error(lck_resolve(by = "TRT01A", by_break = "block", by_heading = "Arm: {value}"),
               "by_heading is not used with by_break: block")
  expect_no_error(lck_resolve(by = "TRT01A", by_break = "page", by_heading = "Arm: {value}"))
  expect_no_error(lck_resolve(by = "TRT01A", by_heading = "Arm: {value}"))
})

test_that("tflspec_listing: by_break and by_heading need by", {
  expect_error(lck_resolve(by_break = "block"), "by_break and by_heading need `by`\\.")
  expect_error(lck_resolve(by_break = "page"), "by_break and by_heading need `by`\\.")
  expect_error(lck_resolve(by_heading = "Arm: {value}"), "by_break and by_heading need `by`\\.")
  # nothing set (the default by_break page) and no by passes
  expect_no_error(lck_resolve())
})

tpl_resolve_args <- function(name, ...) {
  tfl_template_resolve(list(id = "X", kind = "table",
                            template = c(list(name = paste0("tflspec_v1/", name)), list(...))))
}

test_that("SR0745: tflspec_summary with neither continuous nor categorical stops", {
  expect_error(tpl_resolve_args("tflspec_summary", by = "TRT01A"),
               "Give continuous or categorical")
  expect_no_error(tpl_resolve_args("tflspec_summary", by = "TRT01A", continuous = "AGE"))
})

test_that("SR0744, SR0781: tflspec_summary and tflspec_shift without by stop, naming template and argument", {
  expect_error(tpl_resolve_args("tflspec_summary", continuous = "AGE"),
               "tflspec_v1/tflspec_summary needs by")
  expect_error(tpl_resolve_args("tflspec_shift", from = "ADLB"),
               "tflspec_v1/tflspec_shift needs by")
})

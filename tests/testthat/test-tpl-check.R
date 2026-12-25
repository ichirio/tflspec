# A template's check: list (tflspec#851) and the derive operation given:

chk_run <- function(check, env = list(), params = names(env), origins = character(),
                    unset = character()) {
  env <- tflspec:::.tr_derive(NULL, env, params, "t/x", origins)
  tflspec:::.tr_check(check, env, params, origins, "t/x", "who()", unset = unset)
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
  e <- tryCatch(chk_run(list(list(fail = list("if" = "{a}", "else" = TRUE), message = "m", args = list("z", "a"))),
                        list(a = NULL), unset = "z"), error = identity)
  expect_identical(e$args, "a")
  e <- tryCatch(chk_run(list(list(fail = list(value = "{a}"), message = "m", args = list("z"))),
                        list(a = TRUE), unset = "z"), error = identity)
  expect_false(inherits(e, "tflspec_template_args_missing"))
  expect_identical(conditionMessage(e), "who(): t/x: m")
  # t_summary: neither continuous nor categorical, the screen's note
  e <- tryCatch(tfl_template_resolve(list(id = "T-1", kind = "table",
                                          template = list(name = "tflspec_v1/t_summary",
                                                          population = "SAF", by = "TRT01A"))),
                error = identity)
  expect_s3_class(e, "tflspec_template_args_missing")
  expect_setequal(e$args, c("continuous", "categorical"))
})

test_that("check: args with one of them filled in: a plain stop with the message, the arguments are not missing", {
  # (rule: `a` and `b` don't go together, or `a` needs `b`)
  chk <- list(list(fail = list(value = "{bad}"), message = "a with b: {a}.", args = list("a", "b")))
  run <- function(...) tryCatch(chk_run(chk, c(list(bad = TRUE), list(...))), error = identity)
  for (e in list(run(a = c("X", "Y"), b = "Z"), run(a = "X", b = NULL), run(a = NULL, b = "Z"), run(a = "", b = TRUE))) {
    expect_s3_class(e, "simpleError")
    expect_false(inherits(e, "tflspec_template_args_missing"))
    expect_match(conditionMessage(e), "^who\\(\\): t/x: a with b: ")
  }
  # all empty, an emptied text and an option that is off among them
  for (e in list(run(a = NULL, b = NULL), run(a = "", b = NULL), run(a = character(), b = FALSE))) {
    expect_s3_class(e, "tflspec_template_args_missing")
    expect_identical(e$args, c("a", "b"))
  }
})

test_that("check: t_hierarchy's and f_km's rules on filled arguments say what is wrong, not that they are missing", {
  stop_of <- function(name, ...) {
    tryCatch(tfl_template_resolve(list(id = "T-1", kind = if (name == "f_km") "figure" else "table",
                                       template = c(list(name = paste0("tflspec_v1/", name), population = "SAF"), list(...)))),
             error = identity)
  }
  hier <- function(...) stop_of("t_hierarchy", from = "ADAE", hierarchy = c("AEBODSYS", "AEDECOD"), ...)
  refused <- list(
    "event_count and worst_var" = hier(by = "TRT01A", event_count = TRUE, worst_var = "AESEV"),
    "compare needs ref_group" = hier(by = "TRT01A", compare = "Drug X"),
    "ref_group takes one by variable" = hier(by = c("TRT01A", "SEX"), ref_group = "Placebo"),
    "event_count and ref_group" = hier(by = "TRT01A", event_count = TRUE, ref_group = "Placebo"),
    "compare needs ref_group: give" = stop_of("f_km", param = "OS", by = "TRT01A", compare = "Drug X"))
  for (m in names(refused)) {
    e <- refused[[m]]
    expect_false(inherits(e, "tflspec_template_args_missing"), info = m)
    expect_match(conditionMessage(e), m, fixed = TRUE)
    # (for a screen: the rule's own words, and the arguments it is about)
    expect_s3_class(e, "tflspec_template_refused")
    expect_match(e$text, paste0("^", m))
    expect_identical(substring(conditionMessage(e), nchar(conditionMessage(e)) - nchar(e$text) + 1L), e$text)
  }
  # (the fields the rule marks, `marks:`: the one to change first, the missing one after it)
  # (t_hierarchy's rules follow with #1577: marks: there)
  expect_identical(refused[["compare needs ref_group"]]$args, "compare")
  expect_identical(refused[["compare needs ref_group: give"]]$args, c("compare", "ref_group"))
  # an argument that is empty and asked for stays a missing one
  e <- stop_of("f_km", param = "OS", by = "TRT01A", summary_stats = "hr")
  expect_s3_class(e, "tflspec_template_args_missing")
  expect_identical(e$args, "ref_group")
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
    list(name = "tflspec_v1/l_records", from = "ADAE",
         columns = list(list(vars = "USUBJID"))), list(...))))
}

test_that("l_records: by_break block needs exactly one by variable", {
  expect_error(lck_resolve(by = c("TRT01A", "AESEV"), by_break = "block"),
               "tflspec_v1/l_records: by_break: block needs exactly one `by` variable; got TRT01A, AESEV\\.")
  expect_no_error(lck_resolve(by = "TRT01A", by_break = "block"))
  expect_no_error(lck_resolve(by = c("TRT01A", "AESEV"), by_break = "page"))
})

test_that("l_records: by_heading is not used with by_break block", {
  expect_error(lck_resolve(by = "TRT01A", by_break = "block", by_heading = "Arm: {value}"),
               "by_heading is not used with by_break: block")
  expect_no_error(lck_resolve(by = "TRT01A", by_break = "page", by_heading = "Arm: {value}"))
  expect_no_error(lck_resolve(by = "TRT01A", by_heading = "Arm: {value}"))
})

test_that("SR1296 l_records: by_break and by_heading need by", {
  expect_error(lck_resolve(by_break = "block"), "by_break needs by\\. Give by too, or leave by_break out")
  expect_error(lck_resolve(by_heading = "Arm: {value}"), "by_heading needs by\\.")
  # (the default written out is not a value given, SR1297)
  expect_no_error(lck_resolve(by_break = "page"))
  # nothing set (the default by_break page) and no by passes
  expect_no_error(lck_resolve())
})

test_that("a required argument left empty is the error a screen reads as one, each argument needed", {
  e <- tryCatch(tfl_template_resolve(list(id = "T-1", kind = "table",
                                          template = list(name = "tflspec_v1/t_summary", continuous = "AGE"))),
                error = identity)
  expect_s3_class(e, "tflspec_template_args_missing")
  expect_true("population" %in% e$args)
  expect_false(e$any)
  expect_identical(e$template, "tflspec_v1/t_summary")
})

test_that("SR1509 the refused error's args are the rule's marks:, else its args:", {
  fail <- list(value = "{a}")
  run <- function(...) tryCatch(chk_run(list(list(fail = fail, message = "m", ...)), list(a = TRUE, b = "x", c = "y")),
                                error = identity)
  expect_identical(run(marks = list("c", "b"))$args, c("c", "b"))
  expect_identical(run(args = list("b", "c"))$args, c("b", "c"))
  expect_identical(run(args = list("b"), marks = list("c", "b"))$args, c("c", "b"))
  expect_identical(run()$args, character())
  expect_s3_class(run(marks = list("c", "b")), "tflspec_template_refused")
})

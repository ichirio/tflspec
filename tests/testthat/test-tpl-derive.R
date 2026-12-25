# A template's derive: names (tflspec#847): one operation each on the
# arguments' values, worked out in order; not arguments

derive_run <- function(derive, env = list(), params = names(env)) {
  tflspec:::.tr_derive(derive, env, params, "t/x")
}

test_that("derive: the operations on a list", {
  env <- list(h = c("AEBODSYS", "AEHLT", "AEDECOD"), one = "AEDECOD", none = NULL)
  e <- derive_run(list(
    outer = list(but_last = "{h}"),
    rows = list(keys = "{outer}", prefix = "group"),
    lab = list(last = "{h}"),
    text = list(join = "{h}", sep = " / "),
    comma = list(join = "{h}"),
    plain = list(value = list(".overall", "{outer}", "label")),
    one_outer = list(but_last = "{one}"),
    one_rows = list(keys = "{one_outer}", prefix = "group"),
    no_text = list(join = "{none}"),
    no_last = list(last = "{none}")), env)
  expect_identical(e$outer, c("AEBODSYS", "AEHLT"))
  expect_identical(e$rows, list(group1 = "AEBODSYS", group2 = "AEHLT"))
  expect_identical(e$lab, "AEDECOD")
  expect_identical(e$text, "AEBODSYS / AEHLT / AEDECOD")
  expect_identical(e$comma, "AEBODSYS, AEHLT, AEDECOD")
  expect_identical(e$plain, list(".overall", "AEBODSYS", "AEHLT", "label"))
  # nothing: the names are there, their values NULL
  for (k in c("one_outer", "one_rows", "no_text", "no_last")) {
    expect_true(k %in% names(e), info = k)
    expect_null(e[[k]], info = k)
  }
  # not arguments: the arguments' own values are as given
  expect_identical(e[names(env)], env)
})

test_that("derive: if gives then when the value is something, else else or nothing", {
  env <- list(on = TRUE, off = FALSE, txt = "No events.", blank = "", nul = NULL,
              col = "Control")
  e <- derive_run(list(
    a = list("if" = "{on}", then = list(position = "last")),
    b = list("if" = "{off}", then = list(position = "last")),
    c = list("if" = "{txt}", then = list(text = "{txt}")),
    d = list("if" = "{blank}", then = list(text = "{blank}")),
    f = list("if" = "{nul}", then = "x"),
    g = list("if" = "{col}", then = "[{col}]", "else" = ""),
    h = list("if" = "{nul}", then = "[{nul}]", "else" = "")), env)
  expect_identical(e$a, list(position = "last"))
  expect_null(e$b)
  expect_identical(e$c, list(text = "No events."))
  expect_null(e$d)
  expect_null(e$f)
  expect_identical(e$g, "[Control]")
  expect_identical(e$h, "")
})

test_that("derive: an unknown operation, an option an operation has not, an argument's name stop", {
  expect_error(derive_run(list(a = list(nth = "{h}")), list(h = "A")),
               "derive: a: write one operation.*value, if, last, but_last, first, rest, join, keys")
  expect_error(derive_run(list(a = "{h}"), list(h = "A")), "write one operation")
  expect_error(derive_run(list(a = list(last = "{h}", join = "{h}")), list(h = "A")),
               "write one operation")
  expect_error(derive_run(list(a = list(last = "{h}", sep = ", ")), list(h = "A")),
               "last takes no sep")
  expect_error(derive_run(list(a = list(join = "{h}", prefix = "g")), list(h = "A")),
               "join takes no prefix \\(its options: sep\\)")
  expect_error(derive_run(list(h = list(last = "{h}")), list(h = "A")),
               "derive: h is an argument's name")
  expect_error(derive_run(list(list(last = "{h}")), list(h = "A")), "is a map")
})

test_that("derived names are not arguments: no card, not in args, a report cannot give one", {
  rep <- function(...) list(id = "X", kind = "table", template = c(list(
    name = "tflspec_v1/t_hierarchy", from = "ADAE", by = "TRT01A",
    hierarchy = c("AEBODSYS", "AEDECOD")), list(...)))
  r <- tfl_template_resolve(rep())
  expect_false(any(grepl("^hierarchy_", names(attr(r, "args")))))
  expect_false(any(grepl("^hierarchy_", tfl_arg_defs(template = "tflspec_v1/t_hierarchy")$name)))
  expect_error(tfl_template_resolve(rep(hierarchy_sort = "label")),
               "has no argument hierarchy_sort")
  # a step whose derived arguments are nothing is left out
  fns <- function(r) vapply(r$content, function(i) i$fn, "")
  expect_true("plan_total" %in% fns(tfl_template_resolve(rep(total = TRUE))))
  expect_false("plan_total" %in% fns(tfl_template_resolve(rep(total = FALSE))))
})

test_that("derive: if with is compares one value", {
  env <- list(brk = "page", by = c("TRT01A", "AESEV"))
  e <- derive_run(list(
    p = list("if" = "{brk}", is = "page", then = "{by}"),
    b = list("if" = "{brk}", is = "block", then = "{by}", "else" = "none"),
    m = list("if" = "{by}", is = "TRT01A", then = "one")), env)
  expect_identical(e$p, c("TRT01A", "AESEV"))
  expect_identical(e$b, "none")
  expect_null(e$m)
})

test_that("SR0936 derive: if with has asks whether a list holds a value", {
  env <- list(st = list("n", "events", "hr_ci"), none = list(), one = "pvalue")
  e <- derive_run(list(
    hr = list("if" = "{st}", has = "hr_ci", then = TRUE),
    p = list("if" = "{st}", has = "pvalue", then = TRUE, "else" = FALSE),
    e = list("if" = "{none}", has = "n", then = TRUE),
    o = list("if" = "{one}", has = "pvalue", then = "yes")), env)
  expect_true(e$hr)
  expect_false(e$p)
  expect_null(e$e)
  expect_identical(e$o, "yes")
  expect_error(derive_run(list(x = list("if" = "{one}", is = "a", has = "b", then = 1)), env),
               "takes is: or has:, not both")
})

test_that("SR0936 derive: the value of has is filled in, as {name}", {
  env <- list(st = list("a", "b", "15"), w = "b", n = 15)
  e <- derive_run(list(
    y = list("if" = "{st}", has = "{w}", then = "yes", "else" = "no"),
    k = list("if" = "{st}", has = "{n}", then = "num"),
    z = list("if" = "{st}", has = "c", then = "yes", "else" = "no")), env)
  expect_identical(e$y, "yes")
  expect_identical(e$k, "num")
  expect_identical(e$z, "no")
})

test_that("derive: each fills to once an element; a table's column before an argument, item may not shadow one", {
  env <- list(columns = list(list(vars = "USUBJID", width = 14), list(vars = c("AEBODSYS", "AEDECOD"),
                                                                    label = "SOC/PT")),
              by = c("TRT01A", "AESEV"), none = NULL)
  e <- derive_run(list(
    cols = list(each = "{columns}", to = list(fn = "listing_col", args = list(
      vars = "{vars}", label = "{label}", width = "{width}"))),
    names = list(each = "{by}", to = "by_{item}"),
    nothing = list(each = "{none}", to = "x")), env)
  expect_identical(e$cols, list(
    list(fn = "listing_col", args = list(vars = "USUBJID", width = 14)),
    list(fn = "listing_col", args = list(vars = c("AEBODSYS", "AEDECOD"), label = "SOC/PT"))))
  expect_identical(e$names, c("by_TRT01A", "by_AESEV"))
  expect_null(e$nothing)
  # a table's column comes before an argument of its name, in every row
  # (a row without it: nothing, not the argument)
  e <- derive_run(list(x = list(each = "{rows}", to = list(v = "{by}", w = "{w}"))),
                  list(rows = list(list(by = "A", w = "1"), list(w = "2")), by = "B"))
  expect_identical(e$x, list(list(v = "A", w = "1"), list(w = "2")))
  expect_error(derive_run(list(item = list(value = "x"), y = list(each = "{by}", to = "{item}")),
                          list(by = "A")),
               "each: item is an argument's or a derived name")
})

test_that("SR0917 SR0919 SR0920 derive: first and rest of a list; each's {index}, from 1 or from:", {
  env <- list(by = c("TRT01A", "SEX", "AGEGR1"), one = "TRT01A")
  e <- derive_run(list(
    head = list(first = "{by}"),
    tail = list(rest = "{by}"),
    one_tail = list(rest = "{one}"),
    lines = list(each = "{by}", to = "{item}:{index}"),
    from2 = list(each = "{tail}", from = 2, to = "{index}"),
    tok = list(each = "{tail}", from = 2, to = "{{col{index}}}")), env)
  expect_identical(e$head, "TRT01A")
  expect_identical(e$tail, c("SEX", "AGEGR1"))
  expect_null(e$one_tail)
  expect_identical(e$lines, c("TRT01A:1", "SEX:2", "AGEGR1:3"))
  expect_identical(e$from2, c("2", "3"))
  expect_identical(e$tok, c("{col2}", "{col3}"))
})

test_that("SR1255 derive: pick from a map, else a second map, else the name; one plain text holds for every name", {
  env <- list(h = c("A", "B", "C"), m = list(B = "b"), d = list(C = "c"), word = "w", none = NULL)
  e <- derive_run(list(
    maps = list(pick = "{h}", from = "{m}", "else" = "{d}"),
    from_word = list(pick = "{h}", from = "{word}", "else" = "{d}"),
    else_word = list(pick = "{h}", from = "{m}", "else" = "x"),
    no_from = list(pick = "{h}", from = "{none}", "else" = "x"),
    one_name = list(pick = "{word}", from = "{m}", "else" = "x")), env)
  expect_identical(e$maps, c("A", "b", "c"))
  expect_identical(e$from_word, c("w", "w", "w"))
  expect_identical(e$else_word, c("x", "b", "x"))
  expect_identical(e$no_from, c("x", "x", "x"))
  expect_identical(e$one_name, "x")
})

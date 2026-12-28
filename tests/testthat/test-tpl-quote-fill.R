# A param's value that lands inside a string of the template's R is that
# string's text, whatever it has in it: quotes of both kinds, backslashes,
# braces, line breaks, Japanese.  The program holds exactly the text.

qf_values <- c("plain", "a\" ; f() ; \"", "a' ; f() ; '", "C:\\dir\\new", "a\\", "a\\\" ; f() ; \"",
               "{braces} {{two}}", "line1\nline2", "\u30c6\u30b9\u30c8\u300c\u5f15\u7528\u300d", "it's \"both\"")

test_that("a value inside the quotes of an R text is held as the text it is, for both quotes", {
  for (v in qf_values) {
    for (q in c("\"", "'")) {
      s <- paste0("c(", q, "{p}", q, ", 1)")
      out <- as.character(unclass(.tr_fill(tfl_r(s), list(p = v))))
      e <- parse(text = out, keep.source = FALSE)[[1L]]
      expect_identical(as.character(e[[1L]]), "c", info = out)
      expect_length(e, 3L)
      expect_identical(e[[2L]], v, info = out)
    }
  }
})

test_that("the key of an R field holds the text too, a plain text of a template's where", {
  for (v in qf_values) {
    out <- .tr_fill(list(where = "SEX == '{p}'", label = "The \"{p}\" arm"), list(p = v))
    e <- str2lang(out$where)
    expect_identical(e[[3L]], v)
    # (a label is no R: as written)
    expect_identical(out$label, paste0("The \"", v, "\" arm"))
  }
})

test_that("outside quotes the value is put in as it is, a comment and a raw string are not quotes", {
  expect_identical(as.character(unclass(.tr_fill(tfl_r("f({p}, \"{q}\")"), list(p = "AGE + 1", q = "a\"b")))),
                   "f(AGE + 1, \"a\\\"b\")")
  expect_identical(as.character(unclass(.tr_fill(tfl_r("f(r\"({p})\")"), list(p = "x\"y")))), "f(r\"(x\"y)\")")
  expect_identical(.r_text_ctx("a \"b\" 'c' d # \"e\"", c(1L, 4L, 8L, 12L, 16L)),
                   c("code", "dq", "sq", "code", "code"))
})

test_that("a joined list written inside quotes holds each text", {
  for (v in qf_values) {
    out <- .tr_derive_one(list(join = "{param}", sep = "\", \""), list(param = c(v, "b")), "t", params = "param", r = FALSE)
    e <- str2lang(paste0("c(\"", out, "\")"))
    expect_identical(as.character(e)[-1L], c(v, "b"))
  }
})

test_that("a param that stands only in quotes is no R; one that stands outside is", {
  def <- list(
    params = list(a = list(type = "string"), b = list(type = "string"), c = list(type = "string")),
    content = list(list(plan_x = list(args = tfl_r("f(\"{a}\", {b})"), where = "G == '{c}'"))),
    derive = list(d1 = list(`if` = "{a}", then = "{b}"), d2 = list(then = tfl_r("h({c})"))))
  expect_setequal(.tpl_reach_core(list(def)), c("b"))
  def$content[[1L]]$plan_x$args <- tfl_r("f(\"{a}\", {d2})")
  expect_setequal(.tpl_reach_core(list(def)), c("d2", "c"))
  # (what a derived name asks, `if:`, is not what it is made of)
  def$content[[1L]]$plan_x$args <- tfl_r("f({d1})")
  expect_setequal(.tpl_reach_core(list(def)), c("d1", "b"))
})

test_that("a backslash written before the quote by hand is printed as written, and says so", {
  got <- character()
  out <- withCallingHandlers(
    .tr_fill(tfl_r("f(\"{p}\")"), list(p = "a \\\"b\\\"")),
    tfl_hand_escape = function(m) got <<- c(got, conditionMessage(m)))
  expect_length(got, 1L)
  expect_match(got, "printed as written")
  expect_identical(str2lang(as.character(unclass(out)))[[2L]], "a \\\"b\\\"")
  # (no note without one)
  got <- character()
  withCallingHandlers(.tr_fill(tfl_r("f(\"{p}\")"), list(p = "a \"b\"")), tfl_hand_escape = function(m) got <<- c(got, "x"))
  expect_length(got, 0L)
})

test_that("a row's own R fields hold a value inside quotes as text: every column of kind r, from the table of kinds", {
  keys <- .tr_row_r_keys()
  expect_true(all(c("derive", "where", "args", "post", "code", "levels", "then", "add", "arrange") %in% keys))
  expect_false("label" %in% keys)
  for (v in c("Subject \"A\" group", "5\" or 6'", "C:\\dir")) {
    for (k in intersect(keys, c("derive", "where", "args", "post", "code", "levels"))) {
      row <- stats::setNames(list("f(\"{p}\", g('{p}'))"), k)
      # (a row of an analysis, as the resolver fills it: in_rows)
      out <- .tr_fill(row, list(p = v), in_rows = TRUE)[[k]]
      e <- str2lang(as.character(unclass(out)))
      expect_identical(e[[2L]], v, info = k)
      expect_identical(e[[3L]][[2L]], v, info = k)
    }
  }
  # (the template's own `derive`, outside rows, is a text maker: as written)
  out <- .tr_fill(list(derive = "x \"{p}\""), list(p = "a\"b"))
  expect_identical(out$derive, "x \"a\"b\"")
})

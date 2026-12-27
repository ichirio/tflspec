# `where: {VAR: value}` -- a condition as variable and value (SR1531 ff.).
# The tests are named by their SR rows; this file grows with the build.

# a small real ARD, as plan_filter() reads it (the normalized frame: the
# list columns of cards are text there)
wpf_plan <- function() {
  ad <- as.data.frame(tflspec::adsl)
  a <- cards::ard_stack(ad, .by = ARM, cards::ard_tabulate(variables = c(SEX, RACE)),
                        .overall = FALSE, .missing = FALSE)
  rtfreporter::table_plan(rtfreporter::normalize_ard(a), cols = "ARM", rows = c(group = "variable"))
}
wpf_rows <- function(p) suppressMessages(nrow(rtfreporter::plan_apply(p, "table")))

test_that("SR1531 plan_filter: one value, several values and a variable with them keep the rows plain R keeps, on the ARD's key columns", {
  skip_if_not_installed("cards")
  p <- wpf_plan()
  expect_identical(wpf_rows(p), 6L)
  # (SEX has two levels, RACE four: a row a level of the key variable)
  expect_identical(wpf_rows(rtfreporter::plan_filter(p, variable_level == "F")), 1L)
  expect_identical(wpf_rows(rtfreporter::plan_filter(p, variable_level %in% c("F", "M"))), 2L)
  expect_identical(wpf_rows(rtfreporter::plan_filter(p, variable == "RACE" & variable_level %in% c("ASIAN", "WHITE"))), 2L)
  expect_identical(wpf_rows(rtfreporter::plan_filter(p, group1_level %in% c("Placebo", "Drug X"))), 6L)
})

wpf_map <- function(...) tflspec:::.where_map_r(list(...))

test_that("SR1531 a map is the R condition: one value, several values, two variables, a number", {
  expect_identical(unname(wpf_map(AESER = "Y")), 'AESER == "Y"')
  expect_identical(unname(wpf_map(AESEV = c("MODERATE", "SEVERE"))), 'AESEV %in% c("MODERATE", "SEVERE")')
  expect_identical(unname(wpf_map(AESEV = list("MODERATE", "SEVERE"))), 'AESEV %in% c("MODERATE", "SEVERE")')
  expect_identical(unname(wpf_map(AESER = "Y", TRTEMFL = "Y")), c('AESER == "Y"', 'TRTEMFL == "Y"'))
  expect_identical(unname(wpf_map(AVISITN = c(1L, 2L))), "AVISITN %in% c(1, 2)")
  expect_identical(unname(wpf_map(AGE = 65L)), "AGE == 65")
  expect_identical(unname(wpf_map(AGE = 0.5)), "AGE == 0.5")
  expect_identical(unname(wpf_map(`my var` = "a")), '`my var` == "a"')
  expect_identical(unname(wpf_map(AESER = "it's \"x\"")), 'AESER == "it\'s \\"x\\""')
})

test_that("SR1532 a blank is NA or empty: `~` alone, with values", {
  expect_identical(unname(wpf_map(AESER = NULL)), 'AESER %in% c(NA, "")')
  expect_identical(unname(wpf_map(AESER = list("Y", NULL))), 'AESER %in% c("Y", NA, "")')
  expect_identical(unname(wpf_map(AESEV = list("A", "B", NULL))), 'AESEV %in% c("A", "B", NA, "")')
})

test_that("SR1534 what is refused: no value, an empty list or map, true / false, a map as value, a key that is no variable name", {
  e <- function(...) tryCatch(tflspec:::.where_map_r(list(...)), error = function(err) conditionMessage(err))
  expect_match(e(AESER = tflspec:::.tfl_empty()), "`AESER` has no value. Write `~` for a blank, or a value.", fixed = TRUE)
  expect_match(e(AESEV = list()), "`AESEV` has an empty list of values", fixed = TRUE)
  expect_match(tryCatch(tflspec:::.where_map_r(list()), error = function(err) conditionMessage(err)), "the map is empty", fixed = TRUE)
  expect_match(e(AESER = TRUE), "`AESER: true`: YAML reads true / false as a yes / no value", fixed = TRUE)
  expect_match(e(AESER = FALSE), "`!r 'AESER'`", fixed = TRUE)
  expect_match(e(AESER = list(not = "Y")), "a value is a text, a number or `~`", fixed = TRUE)
  expect_match(e(`AGE >= 65` = 1L), "`AGE >= 65` is not a variable name", fixed = TRUE)
  expect_match(e(`AGE>=65` = 1L), "`!r 'AGE>=65'`", fixed = TRUE)
  expect_match(tryCatch(tflspec:::.where_map_r(list(AESER = TRUE), place = "T-14-3-1, data row aes_sub, `where`"),
                        error = function(err) conditionMessage(err)), "^T-14-3-1, data row aes_sub, `where`: ")
})

test_that("SR1533 the reader: Y and N stay text, a leading zero stays as written, other numbers are numbers", {
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("a: {where: {AESER: Y, X: N, F: ON, G: off, H: YES}}",
               "b: {where: {SITEID: 001, AGE: 65, AVISITN: [1, 2], CODE: [001, 002], MIX: [007, 5], D: 2024-01-02}}",
               "c: {where: {AGE: 1.0, Z: 0.50}}",
               "d: {label: 007, other: {n: 007}}"), f)
  y <- tflspec:::.yaml_read_file(f, handlers = tflspec:::.yaml_handlers())
  expect_identical(y$a$where, list(AESER = "Y", X = "N", F = "ON", G = "off", H = "YES"))
  w <- y$b$where
  expect_identical(w$SITEID, "001")
  expect_identical(w$AGE, 65L)
  expect_identical(w$AVISITN, 1:2)
  expect_identical(w$CODE, c("001", "002"))
  expect_identical(w$MIX, list("007", 5L))
  expect_identical(w$D, "2024-01-02")
  expect_identical(y$c$where, list(AGE = 1, Z = 0.5))
  # (outside a condition the reader is as it was: a number is a number)
  expect_identical(y$d$other$n, 7L)
})

test_that("SR1531 the helpers the app calls: map -> R -> map is the same map, 007 and 1 included", {
  maps <- list(
    list(AESER = "Y"), list(AESEV = c("MODERATE", "SEVERE")), list(AESER = "Y", TRTEMFL = "Y"),
    list(SITEID = "007"), list(AVISITN = 1L), list(AVISITN = c(1L, 2L)), list(AGE = 0.5),
    list(SITEID = c("001", "002")), list(AESER = NULL), list(AESER = list("Y", NULL)),
    list(AESEV = list("A", "B", NULL)), list(`my var` = "a"), list(A = "x", B = 2L, C = NULL))
  for (m in maps) {
    r <- tflspec:::.where_to_r(m)
    back <- tflspec:::.where_to_map(r)
    expect_identical(back, m, info = r)
  }
  expect_identical(tflspec:::.where_to_r(list(AESER = list("Y", NULL), X = 1L)), 'AESER %in% c("Y", NA, "") & X == 1')
})

test_that("SR1531 the helpers: what does not fit a map is NULL; older blank forms are read", {
  for (r in c("AGE >= 65", '!(AESER %in% "Y")', "AESER == \"Y\" | SEX == \"F\"", "f(AESER) == 1", "AESER == AESEV",
              'AESER == "Y" & AESER == "N"', "AGE > 1 & SEX == 'F'", "is.na(AESER)", NA_character_, "x ==")) {
    expect_null(tflspec:::.where_to_map(r), info = as.character(r))
  }
  expect_identical(tflspec:::.where_to_map('AESER %in% c("Y", NA, "")'), list(AESER = list("Y", NULL)))
  expect_identical(tflspec:::.where_to_map('(AESER == "Y") & (TRTEMFL %in% c("Y", "N"))'),
                   list(AESER = "Y", TRTEMFL = c("Y", "N")))
})

test_that("SR1531 plan_filter: the same condition as a map and as R keeps the same rows", {
  skip_if_not_installed("cards")
  p <- wpf_plan()
  keep <- function(where) {
    ex <- tflspec:::.schema_to_r("plan_filter", list(where = where))
    txt <- vapply(ex, function(e) e$text, "")
    suppressMessages(wpf_rows(eval(parse(text = sprintf("rtfreporter::plan_filter(p, %s)", paste(txt, collapse = ", "))))))
  }
  expect_identical(keep(list(variable = "RACE", variable_level = c("ASIAN", "WHITE"))),
                   keep(tfl_r('variable == "RACE" & variable_level %in% c("ASIAN", "WHITE")')))
  expect_identical(keep(list(variable = "RACE", variable_level = c("ASIAN", "WHITE"))), 2L)
  expect_identical(keep(list(variable_level = list("F", NULL))), keep(tfl_r('variable_level == "F" | is.na(variable_level) | variable_level == ""')))
  # (a map in a list of conditions: each one on its own, all hold)
  expect_identical(keep(list(list(variable = "RACE"), tfl_r('variable_level == "WHITE"'))), 1L)
})

test_that("SR1531 the check's walk stops at a map in where: a variable called code or expr is a variable, its values are no R", {
  lv <- tflspec:::.r_where_texts(list(code = "a b", expr = c("X Y", "Z")))
  expect_identical(unname(lv), c('code == "a b"', 'expr %in% c("X Y", "Z")'))
  expect_identical(tflspec:::.r_where_texts(list(list(code = "ok"), tfl_r("A == 1"))), c('code == "ok"', "A == 1"))
})

test_that("SR1531 t_event's rows: a row's where as a map is the R condition of that row, as the same R is", {
  ev <- function(w) {
    r <- tfl_template_resolve(list(id = "T-X", kind = "table",
      template = list(name = "tflspec_v1/t_event", from = "ADAE", population = "SAF", by = "TRT01A",
                      events = list(list(id = "ANY", label = "Any", where = w),
                                    list(id = "SER", label = "Serious", where = list(AESER = "Y", AESEV = c("MODERATE", "SEVERE")))))),
      study = list(settings = list()))
    cn <- r$ard$analyses[[which(vapply(r$ard$analyses, function(a) any(grepl("^ANY", as.character(unlist(a$id)))), NA))[1L]]]
    cn
  }
  a <- ev(list(TRTEMFL = "Y"))
  b <- ev(tfl_r('TRTEMFL == "Y"'))
  expect_identical(a$conditions$where, b$conditions$where)
  r <- tfl_template_resolve(list(id = "T-X", kind = "table",
    template = list(name = "tflspec_v1/t_event", from = "ADAE", population = "SAF", by = "TRT01A",
                    events = list(list(id = "SER", label = "Serious", where = list(AESER = "Y", AESEV = c("MODERATE", "SEVERE")))))),
    study = list(settings = list()))
  w <- unlist(lapply(r$ard$analyses, function(a) a$conditions$where))
  expect_true(any(w %in% 'AESER == "Y" & AESEV %in% c("MODERATE", "SEVERE")'))
})

test_that("SR1535 a data row's condition keeps the form it was read in: a map beside its R, written again while the R is the same", {
  row <- function(w) tflspec:::.data_row_in(list(id = "a", from = "ADAE", where = w))
  m <- row(list(AESER = "Y", TRTEMFL = "Y"))
  expect_identical(as.character(unclass(m$where)), 'AESER == "Y" & TRTEMFL == "Y"')
  expect_identical(tflspec:::.data_row_out(m)$where, list(AESER = "Y", TRTEMFL = "Y"))
  # a list of a map and an `!r`: both as written
  l <- row(list(list(SEX = "F"), tfl_r("AGE > 60")))
  expect_identical(tflspec:::.data_row_out(l)$where, list(list(SEX = "F"), tfl_r("AGE > 60")))
  # an `!r` was no map: stays `!r`
  r <- row(tfl_r('AESER == "Y"'))
  expect_identical(tflspec:::.data_row_out(r)$where, tfl_r('AESER == "Y"'))
  # a changed condition is a new value: its R, no map
  m$where <- tfl_r('AESER == "N"')
  expect_identical(tflspec:::.data_row_out(m)$where, tfl_r('AESER == "N"'))
  # the R of the map changed in the object (the attribute copied along): the R is written, not the old map
  m2 <- row(list(SITEID = "007"))
  w <- m2$where
  w[1L] <- 'SITEID == "008"'
  expect_false(is.list(tflspec:::.data_row_out(list(id = "a", where = w))$where))
  # the helper the app calls makes the same
  expect_identical(attr(tflspec::.where_in(list(SEX = "F")), "tfl_where_form")$form, list(SEX = "F"))
})

test_that("a blank runs on every kind of column: text, factor, number, Date, date-time, hms (SR1535)", {
  r <- tflspec:::.where_to_r(list(X = NULL))
  expect_identical(r, 'X %in% c(NA, "")')
  cols <- list(chr = c("a", NA, ""), fct = factor(c("a", NA, "b")), num = c(1, NA, 2), date = as.Date(c("2026-01-01", NA, "2026-02-01")),
               dtm = as.POSIXct(c("2026-01-01 10:00:00", NA, "2026-02-01 10:00:00"), tz = "UTC"),
               hms = as.difftime(c(1, NA, 2), units = "hours"))
  for (k in names(cols)) {
    d <- data.frame(X = cols[[k]])
    expect_identical(sum(eval(parse(text = r), d)), if (k == "chr") 2L else 1L, info = k)
    expect_identical(sum(eval(parse(text = tflspec:::.where_to_r(list(X = list("a", NULL)))), d)), switch(k, chr = 3L, fct = 2L, 1L), info = k)
  }
  # no note about a blank text: nobody wrote one
  expect_identical(tflspec:::.blank_text_found(r), list())
})

test_that("a blank in a neutral condition: a %in% of NA and the empty text is one a reader without R can read", {
  expect_true(isTRUE(tflspec:::.neutral_expr('AESER %in% c("Y", NA, "")')))
  expect_true(isTRUE(tflspec:::.neutral_expr('AESER %in% c(NA, "")')))
  expect_false(isTRUE(tflspec:::.neutral_expr("AESER == NA")))
})

test_that("`where: {}` says the sentence for an empty map, `{X: [~]}` reads as a blank", {
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f))
  rd <- function(t) { writeLines(t, f); tflspec:::.yaml_read_file(f, handlers = tflspec:::.yaml_handlers())$where }
  expect_error(tflspec:::.where_norm(rd("where: {}")), "the map is empty")
  expect_identical(tflspec:::.where_to_r(rd("where: {X: [~]}")), 'X %in% c(NA, "")')
})

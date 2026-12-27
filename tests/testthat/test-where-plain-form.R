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
  expect_identical(unname(wpf_map(AESER = NULL)), 'is.na(AESER) | AESER == ""')
  expect_identical(unname(wpf_map(AESER = list("Y", NULL))), 'AESER == "Y" | is.na(AESER) | AESER == ""')
  expect_identical(unname(wpf_map(AESEV = list("A", "B", NULL))), 'AESEV %in% c("A", "B") | is.na(AESEV) | AESEV == ""')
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
  expect_identical(tflspec:::.where_to_r(list(AESER = list("Y", NULL), X = 1L)), '(AESER == "Y" | is.na(AESER) | AESER == "") & X == 1')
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

test_that("SR1535 an unchanged condition keeps its form: a map stays a map, `!r` stays `!r`, a changed one is its new R", {
  keep <- tflspec:::.where_keep_forms
  old <- list(populations = list(
    list(id = "SAF", where = list(SAFFL = "Y", AGE = 65L)),
    list(id = "ITT", where = tfl_r('ITTFL == "Y"')),
    list(id = "X", where = list(SEX = "F")),
    list(id = "Y", where = list(list(SEX = "F"), tfl_r("AGE > 60")))))
  new <- list(populations = list(
    list(id = "Y", where = list(tfl_r("AGE > 60"), tfl_r('SEX == "F"'))),
    list(id = "SAF", where = list(tfl_r('SAFFL == "Y"'), tfl_r("AGE == 65"))),
    list(id = "ITT", where = tfl_r('ITTFL == "Y"')),
    list(id = "X", where = tfl_r('SEX == "M"')),
    list(id = "NEW", where = tfl_r('SEX == "F"'))))
  r <- keep(new, old)$populations
  by_id <- setNames(r, vapply(r, function(p) p$id, ""))
  expect_identical(by_id$SAF$where, list(SAFFL = "Y", AGE = 65L))
  expect_identical(by_id$ITT$where, tfl_r('ITTFL == "Y"'))
  expect_identical(by_id$X$where, tfl_r('SEX == "M"'))
  expect_identical(by_id$NEW$where, tfl_r('SEX == "F"'))
  expect_identical(by_id$Y$where, list(tfl_r("AGE > 60"), list(SEX = "F")))
  # (one text for a map: the sheets' joined form; a nested report's data row, by its id)
  old2 <- list(id = "T-1", data = list(list(id = "a", where = list(AESER = "Y", TRTEMFL = "Y"))))
  new2 <- list(id = "T-1", data = list(list(id = "a", where = tfl_r('AESER == "Y" & TRTEMFL == "Y"'))))
  expect_identical(keep(new2, old2)$data[[1L]]$where, list(AESER = "Y", TRTEMFL = "Y"))
  # (a value that was written 007 stays the text)
  expect_identical(keep(list(where = tfl_r('SITEID == "007"')), list(where = list(SITEID = "007")))$where, list(SITEID = "007"))
})

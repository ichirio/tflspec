# tfl_template_data_fields(report =): the data card's map with the report's
# arguments put in (spec 1-10-17-2 SR1335): `filled`, `state`, `missing`,
# `note`; `where` and `then` the template's own part (the program runs it
# plus what the report adds, 1-10-17-4 and -5); an argument or a computed
# value that fails marks its own fields only.

tdff_report <- function(args = list(), data = NULL) {
  r <- list(id = "T-X", kind = "table",
            template = utils::modifyList(list(name = "tflspec_v1/t_summary", from = "ADSL", population = "SAF",
                                              by = "TRT01A", continuous = "AGE"), args))
  r$data <- data
  r
}
tdff <- function(...) tfl_template_data_fields("tflspec_v1/t_summary", report = tdff_report(...))
tdff_row <- function(m, field) m[m$field == field, , drop = FALSE]

test_that("SR1335 a map without a report is as it was; with one it has four columns more, in the same rows", {
  plain <- tfl_template_data_fields("tflspec_v1/t_summary")
  expect_false(any(c("filled", "state", "missing", "note") %in% names(plain)))
  m <- tdff()
  expect_identical(names(m), c(names(plain), "filled", "state", "missing", "note"))
  expect_identical(m[names(plain)], plain)
  expect_s3_class(m$missing, "AsIs")
  expect_identical(m$filled[m$field == "id"], "adsl_sub")
})

test_that("SR1335 the values the report gives are put in; one it does not give is the template's default", {
  m <- tdff(list(where = "AGE > 30"))
  expect_identical(tdff_row(m, "from")[c("filled", "state")], data.frame(filled = "ADSL", state = "filled"),
                   ignore_attr = TRUE)
  w <- tdff_row(m, "where")
  expect_identical(w$text, "{where}")
  expect_identical(w$filled, "AGE > 30")
  expect_identical(w$state, "filled")
  # (no `where` given: the template's default, which is nothing)
  d <- tdff_row(tdff(), "where")
  expect_identical(c(d$filled, d$state), c("", "default"))
  # (a field that reads no argument is filled with its own text)
  expect_identical(tdff_row(m, "id")$filled, tdff_row(m, "id")$text)
})

test_that("SR1335 where and then are the template's own part: the program runs them plus the report's own, which the map leaves out", {
  add <- list(list(id = "adsl_sub", where = "SEX == 'F'"))
  m <- tdff(list(where = "AGE > 30"), data = add)
  expect_identical(tdff_row(m, "where")$filled, "AGE > 30")
  # (what the program is made from: both, the template's first, as the rows resolve)
  r <- tfl_template_resolve(tdff_report(list(where = "AGE > 30"), data = add))
  row <- r$ard$analysis_data[[1L]]
  expect_identical(as.character(attr(row$where, "tfl_where_items")), c("AGE > 30", "SEX == 'F'"))
  expect_identical(as.character(attr(row$where, "tfl_where_items"))[1L], tdff_row(m, "where")$filled)
  # (a key the report overwrites, 1-10-17-1: the report's value)
  o <- tdff(list(where = "AGE > 30"), data = list(list(id = "adsl_sub", population = "ITT")))
  expect_identical(tdff_row(o, "population")$filled, "ITT")
  expect_identical(tdff_row(o, "population")$state, "filled")
})

test_that("SR1335 where: !unset and then: !unset are state unset with no value; the program has no such part", {
  u <- tdff(list(where = "AGE > 30"), data = list(list(id = "adsl_sub", where = tfl_unset(), then = tfl_unset())))
  for (f in c("where", "then")) {
    x <- tdff_row(u, f)
    expect_identical(x$state, "unset")
    expect_true(is.na(x$filled))
  }
  r <- tfl_template_resolve(tdff_report(list(where = "AGE > 30"),
                                        data = list(list(id = "adsl_sub", where = tfl_unset()))))
  expect_null(r$ard$analysis_data[[1L]]$where)
})

test_that("SR1335 an argument not given yet is state missing with its name; the other fields are made", {
  r <- tdff_report()
  r$template$population <- NULL
  r$template$from <- NULL
  m <- tfl_template_data_fields("tflspec_v1/t_summary", report = r)
  p <- tdff_row(m, "population")
  expect_identical(p$state, "missing")
  expect_true(is.na(p$filled))
  expect_identical(p$missing[[1L]], "population")
  expect_identical(tdff_row(m, "id")$state, "filled")
  expect_identical(tdff_row(m, "where")$state, "default")
})

test_that("SR1335 an argument that fails marks its own fields only, a report that cannot be read all of them", {
  m <- tdff(list(page_by = c("a", "b")))
  t <- tdff_row(m, "then")
  expect_identical(t$state, "error")
  expect_true(is.na(t$filled))
  expect_match(t$note, "page_by is one value")
  expect_identical(unique(m$state[m$field != "then"]), c("filled", "default"))
  expect_true(all(is.na(m$note[m$field != "then"])))
  # (a value that does not fit its argument: its field only)
  bad <- tdff(list(from = list(1)))
  expect_identical(tdff_row(bad, "from")$state, "error")
  expect_identical(tdff_row(bad, "id")$state, "filled")
  # (a computed value that stops is that value's problem, the next is made)
  e <- tflspec:::.tr_derive(list(a = list(nope = "{b}"), c = list(`if` = "{b}", then = "x")),
                            list(b = 1), "b", "t", soft = TRUE)
  expect_identical(names(attr(e, "bad")), "a")
  expect_identical(e[["c"]], "x")
  # (a report that cannot be read)
  all <- tfl_template_data_fields("tflspec_v1/t_summary", report = list(template = "preset"))
  expect_true(all(all$state == "error"))
  expect_false(anyNA(all$note))
})

test_that("SR1335 every shipped template's map with an empty report is made, fields that read no argument are their own text", {
  skip_on_cran()
  ts <- sub("[.]yml$", "", list.files(file.path(system.file("series", package = "tflspec"), "tflspec_v1", "templates"),
                                      "[.]yml$"))
  for (t in ts) {
    tp <- paste0("tflspec_v1/", t)
    m <- tfl_template_data_fields(tp, report = list(id = "T-X", template = list(name = tp)))
    plain <- tfl_template_data_fields(tp)
    expect_identical(m$order, plain$order, info = t)
    expect_true(all(m$state %in% c("filled", "default", "missing", "error", "unset")), info = t)
    fixed <- m$edit == "fixed"
    expect_identical(m$filled[fixed], m$text[fixed], info = t)
  }
})

# tfl_template_data_fields(): the data card's map of a series template's
# data rows (spec 1-10-17 SR1332; tflplanner 3-6-6 .. 3-6-6-3; #1383 B)

tdf_templates <- function() {
  sub("[.]yml$", "", list.files(file.path(system.file("series", package = "tflspec"),
                                          "tflspec_v1", "templates"), "[.]yml$"))
}

test_that("the map of every tflspec_v1 template is made, each {name} a param or a traced value", {
  # (a row's fields in the card's order: the data row's definitions')
  card_order <- tfl_arg_defs(fn = "data")$name
  for (t in tdf_templates()) {
    tpl <- paste0("tflspec_v1/", t)
    m <- tfl_template_data_fields(tpl)
    expect_s3_class(m, "data.frame")
    expect_identical(names(m), c("order", "row_id", "kind", "field", "item", "input", "tier", "rows", "default",
                                 "default_kind", "label_en", "label_ja", "text", "params", "via", "edit"))
    # (`item` only on a where list's rows, 1 .. k in a row's where)
    expect_true(all(is.na(m$item[m$field != "where"])), info = t)
    expect_identical(m$order, seq_len(nrow(m)), info = t)
    expect_true(all(m$kind %in% c("subject", "records")), info = t)
    expect_true(all(m$edit %in% c("param", "part", "fixed")), info = t)
    def <- tflspec:::.tpl_def(tpl)
    known <- c(names(def$params), names(def$derive))
    for (i in seq_len(nrow(m))) {
      spots <- tflspec:::.tdf_spots(m$text[[i]])
      expect_true(all(spots %in% known), info = paste(t, m$row_id[[i]], m$field[[i]]))
      # (a computed value it names is in via, and every param it reads is a param)
      expect_true(all(intersect(spots, names(def$derive)) %in% m$via[[i]]), info = paste(t, i))
      expect_true(all(m$params[[i]] %in% names(def$params)), info = paste(t, i))
      expect_identical(m$edit[[i]] == "fixed", !length(m$params[[i]]), info = paste(t, i))
    }
    # (a row's fields in the card's order, rows as the template writes them)
    for (r in unique(m$row_id)) {
      f <- m$field[m$row_id == r]
      known_f <- unique(f[f %in% card_order])
      expect_identical(known_f, intersect(card_order, known_f), info = paste(t, r))
      expect_identical(f[[1L]], "id")
    }
    expect_identical(unique(m$row_id), vapply(def$data, function(r) r$id, ""))
  }
})

test_that("f_km's map: its where list a map row each condition, the kinds of its rows", {
  m <- tfl_template_data_fields("tflspec_v1/f_km")
  # (the where list: the parameter's condition, then the where param; no
  # computed value between them, #1383 C)
  w <- m[m$row_id == "adtte_sub" & m$field == "where", ]
  expect_identical(w$item, 1:2)
  expect_identical(w$text, c("PARAMCD == \"{param}\"", "{where}"))
  expect_identical(w$params[[1L]], "param")
  expect_identical(w$params[[2L]], "where")
  expect_identical(lengths(w$via), c(0L, 0L))
  expect_identical(w$edit, c("part", "param"))
  # (one condition: one row, no item)
  s <- m[m$row_id == "adsl_sub" & m$field == "where", ]
  expect_identical(c(s$text, s$edit), c("{subject_where}", "param"))
  expect_identical(s$item, NA_integer_)
  # (a field of a computed value: traced to the params it reads)
  th <- m[m$row_id == "adtte_sub" & m$field == "then", ]
  expect_identical(c(th$text, th$edit), c("{rec_then}", "part"))
  expect_true("rec_then" %in% th$via[[1L]])
  expect_true(length(th$params[[1L]]) > 0L)
  expect_identical(unique(m$kind[m$row_id == "adsl_sub"]), "subject")
  expect_identical(unique(m$kind[m$row_id == "adtte_sub"]), "records")
  pop <- m[m$row_id == "adsl_sub" & m$field == "population", ]
  expect_identical(pop$edit, "param")
  expect_identical(pop$params[[1L]], "population")
  add <- m[m$row_id == "adtte_sub" & m$field == "add", ]
  expect_identical(add$edit, "param")
  expect_identical(add$params[[1L]], "by")
  sub_in <- m[m$row_id == "adtte_sub" & m$field == "subjects_in", ]
  expect_identical(c(sub_in$text, sub_in$edit), c("adsl_sub", "fixed"))
  expect_identical(m$field[m$row_id == "adtte_sub"],
                   c("id", "from", "subjects_in", "where", "where", "add", "then"))
  # (fixed text and params: part)
  l <- tfl_template_data_fields("tflspec_v1/l_records")
  a <- l[l$row_id == "lst_sub" & l$field == "arrange", ]
  expect_identical(c(a$text, a$edit), c("{by}, {sort}", "part"))
})

test_that("a study's copy of the series is read with series_dir", {
  d <- withr::local_tempdir()
  file.copy(file.path(system.file("series", package = "tflspec"), "tflspec_v1"), d, recursive = TRUE)
  sd <- file.path(d, "tflspec_v1")
  expect_identical(tfl_template_data_fields("f_km", series_dir = sd),
                   tfl_template_data_fields("tflspec_v1/f_km"))
  expect_error(tfl_template_data_fields("f_km"), "<series>/<template>")
  expect_error(tfl_template_data_fields("nope", series_dir = sd), "no template nope")
})

test_that("the definition is read once a call (call-count guard)", {
  n <- 0L
  def <- tflspec:::.tpl_def
  local_mocked_bindings(.tpl_def = function(...) {
    n <<- n + 1L
    def(...)
  })
  tfl_template_data_fields("tflspec_v1/f_km")
  expect_identical(n, 1L)
  n <- 0L
  for (t in tdf_templates()) tfl_template_data_fields(paste0("tflspec_v1/", t))
  expect_identical(n, length(tdf_templates()))
  # (a series folder: its chain read and folded once, not from a memo)
  d <- withr::local_tempdir()
  file.copy(file.path(system.file("series", package = "tflspec"), "tflspec_v1"), d, recursive = TRUE)
  k <- 0L
  make <- tflspec:::.tpl_def_make
  local_mocked_bindings(.tpl_def_make = function(...) {
    k <<- k + 1L
    make(...)
  })
  tfl_template_data_fields("f_km", series_dir = file.path(d, "tflspec_v1"))
  expect_identical(k, 1L)
})

test_that("each field carries its input, display attribute, rows and label from the data row's defs", {
  d <- tfl_arg_defs(fn = "data")
  m <- tfl_template_data_fields("tflspec_v1/f_km")
  i <- match(m$field, d$name)
  for (k in c("input", "tier", "rows", "default_kind", "label_en", "label_ja")) expect_identical(m[[k]], d[[k]][i], info = k)
  expect_identical(unclass(m$default), unclass(d$default)[i])
  # (a subject row's own key, a records row's own keys)
  rows <- setNames(d$rows, d$name)
  expect_identical(unname(rows[c("population", "subjects_in", "subjects_by")]), c("subject", "records", "records"))
  expect_true(all(d$rows %in% c("subject", "records", "all")))
  expect_identical(m$tier[m$field == "id"][[1L]], "required")
  expect_identical(unique(m$tier[m$field %in% c("population", "subjects_in", "where", "add")]), "key")
  expect_identical(unique(m$input[m$field == "where"]), "condition")
  # (a key with no definition: NA)
  x <- tflspec:::.tdf_add_defs(data.frame(order = 1L, field = "when", text = "", stringsAsFactors = FALSE))
  expect_identical(names(x), c("order", "field", "input", "tier", "rows", "default", "default_kind", "label_en", "label_ja", "text"))
  expect_true(is.na(x$tier) && is.na(x$input))
})

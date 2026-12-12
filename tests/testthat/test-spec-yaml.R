# The YAML spec, stage 0: the objects, and a report file read and written

yml_fixture <- function(...) system.file("extdata", "spec-yaml", ..., package = "tflspec")

test_that("the objects check their parts", {
  expect_s3_class(tfl_r("p > 0.5"), "tfl_r")
  expect_identical(attr(tfl_r("x"), "tag"), "!r")
  expect_identical(as.character(tfl_r(c("a", "b"))), "a
b")
  expect_s3_class(tfl_unset(), "tfl_unset")
  cl <- tfl_call("rtf_border", list(top = "single"))
  expect_identical(cl$fn, "rtf_border")
  expect_error(tfl_call("f", list("a")), "named list")
  it <- tfl_item("plan_cells", list(continuous = list(n = "{N}")))
  expect_identical(it$from, "own")
  expect_error(tfl_item("plan_cells", from = "elsewhere"), "pattern")
  out <- spec_output("table", "T-1", content = list(it))
  expect_s3_class(out, "tfl_output")
  expect_identical(out$template, list(name = "tflspec_v1/standard_letter+standard_table_style"))
  expect_true(is.na(out$label))
  expect_error(spec_output("table", "T 1"), "letters")
  expect_error(spec_output("table", "T-1", content = list(1)), "tfl_item")
  expect_output(print(out), "plan_cells\\(continuous\\)")
})

test_that("a report file reads: tags, nested calls, content items", {
  out <- tfl_read_output(yml_fixture("outputs", "T-14-1-1.yml"))
  expect_s3_class(out, "tfl_output")
  expect_identical(out$id, "T-14-1-1")
  expect_identical(out$kind, "table")
  expect_identical(out$common$population, "SAF")
  expect_identical(out$template, list(name = "tflspec_v1/standard_letter+standard_table_style"))
  fns <- vapply(out$content, `[[`, "", "fn")
  expect_identical(fns, c("table_plan", "plan_labels", "plan_cells", "plan_digits",
                          "plan_paginate_rows", "plan_cell_style"))
  expect_true(all(vapply(out$content, inherits, NA, "tfl_item")))
  expect_true(all(vapply(out$content, `[[`, "", "from") == "own"))
  # the !r tag
  w <- out$content[[6L]]$args$where
  expect_s3_class(w, "tfl_r")
  expect_identical(as.character(w), "p > 0.5")
  # nested maps kept as they are
  expect_identical(out$content[[3L]]$args$continuous[["Mean (SD)"]], "{mean} ({sd})")
  expect_identical(out$content[[4L]]$args$continuous$sd, 2L)    # plan_digits: by statistic
  # data and page
  expect_identical(out$ard$analysis_data[[1L]]$id, "adsl_sub")
  expect_identical(out$ard$analyses[[2L]]$statistics[[2L]], "mean")
  expect_identical(out$page$titles[["1"]]$center, "Table 14.1.1")
  expect_identical(out$codelists$TRT01A[[2L]]$label, "Control 100 mg")
})

test_that("a key the reader does not know stops, naming the close one", {
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f))
  writeLines(c(
    "id: T-1", "kind: table", "template: {name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]}",
    "data:",
    "  - id: adsl_sub", "    from: ADSL", "    wher: !r SAFFL == \"Y\"",
    "analysis:",
    "  analyses:",
    "    - id: AGE",
    "      method: continuous",
    "      data: adsl_sub",
    "      variables: [AGE]",
    "      sttistics: [N, mean]",
    "      zzzzzz: 1",
    "      args: !r foo = 1"), f)
  e <- tryCatch(tfl_read_output(f), tflspec_spec_keys = function(e) e)
  expect_s3_class(e, "tflspec_spec_keys")
  expect_setequal(e$keys, c("analysis: analyses: AGE: sttistics", "analysis: analyses: AGE: zzzzzz",
                            "data: adsl_sub: wher"))
  m <- conditionMessage(e)
  expect_match(m, "did you mean `analysis: analyses: AGE: statistics:`?", fixed = TRUE)
  expect_match(m, "did you mean `data: adsl_sub: where:`?", fixed = TRUE)
  # the package's report files have none
  for (g in list.files(yml_fixture("outputs"), full.names = TRUE)) {
    expect_s3_class(tfl_read_output(g), "tfl_output")
  }
})

test_that("the study's copy of a style reads with the same reader's pieces: a nested call", {
  # (the cards every report starts from: the copy's standard_table_style, canon 12-01 :515)
  y <- yaml::read_yaml(yml_fixture("series", "tflspec_v1", "templates", "standard_table_style.yml"),
                       handlers = tflspec:::.yaml_handlers())
  items <- lapply(y$content, tflspec:::.item_from_list)
  st <- items[[which(vapply(items, `[[`, "", "fn") == "plan_style")]]
  expect_identical(st$fn, "plan_style")
  expect_s3_class(st$args$border_header, "tfl_call")
  expect_identical(st$args$border_header$fn, "rtf_border")
  expect_identical(st$args$border_header$args$top, TRUE)
})

test_that("!unset reads in flow style, with no space before } , ]", {
  rd <- function(txt) {
    f <- withr::local_tempfile(fileext = ".yml")
    writeLines(txt, f)
    .yaml_read_file(f, handlers = .yaml_handlers())
  }
  y <- rd(c("plan_stub: {before: !unset}", "m: {a: 1, b: !unset}", "s: [x, !unset]",
            "t: {b: !unset, c: 2}", "u: {b: !unset }"))
  expect_s3_class(y$plan_stub$before, "tfl_unset")
  expect_identical(y$m$a, 1L)
  expect_s3_class(y$m$b, "tfl_unset")
  expect_identical(y$s[[1L]], "x")
  expect_s3_class(y$s[[2L]], "tfl_unset")
  expect_s3_class(y$t$b, "tfl_unset")
  expect_identical(y$t$c, 2L)
  expect_s3_class(y$u$b, "tfl_unset")
})

test_that("flow-style !unset fix leaves quotes, comments, !r and blocks alone", {
  txt <- c("a: \"x !unset} y\"", "b: 'p {q: !unset}'", "c: {d: !r \"c(1, 2)\", e: !r \"f(a = {1}, !unset}\", g: !unset}",
           "f: !unset", "g:", "  h: !unset", "i: # {z: !unset}", "j: |", "  {k: !unset}", "l: {m: !unset}")
  fixed <- .yaml_flow_tags(paste(txt, collapse = "\n"))
  out <- strsplit(fixed, "\n", fixed = TRUE)[[1L]]
  expect_identical(out[-c(3L, 10L)], txt[-c(3L, 10L)])
  expect_identical(out[3L], sub("!unset}\"?$", "!unset }", txt[3L]))
  expect_identical(out[10L], "l: {m: !unset }")
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(txt, f)
  y <- .yaml_read_file(f, handlers = .yaml_handlers())
  expect_identical(y$a, "x !unset} y")
  expect_identical(y$b, "p {q: !unset}")
  expect_s3_class(y$c$d, "tfl_r")
  expect_identical(as.character(y$c$d), "c(1, 2)")
  expect_identical(as.character(y$c$e), "f(a = {1}, !unset}")
  expect_s3_class(y$c$g, "tfl_unset")
  expect_s3_class(y$f, "tfl_unset")
  expect_s3_class(y$g$h, "tfl_unset")
  expect_identical(y$j, "{k: !unset}\n")
  expect_s3_class(y$l$m, "tfl_unset")
})

test_that("a report with flow-style !unset is read by tfl_read_output()", {
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("id: T-1", "kind: table", "template: {name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]}", "content:", "  - plan_stub: {before: !unset}"), f)
  out <- tfl_read_output(f)
  expect_s3_class(out$content[[1L]]$args$before, "tfl_unset")
})

test_that("a report written and read again is the same", {
  out <- tfl_read_output(yml_fixture("outputs", "T-14-1-1.yml"))
  out$content[[6L]]$args$bold <- tfl_unset()
  out$page$rtf_tables <- list(border = tfl_call("rtf_border", list(top = "single")))
  f <- withr::local_tempfile(fileext = ".yml")
  tfl_write_output(out, f)
  txt <- readLines(f)
  # (the fixture's one condition, `p > 0.5`, is neutral: written without the tag)
  expect_false(any(grepl("!r", txt, fixed = TRUE)))
  expect_true(any(grepl("!unset", txt, fixed = TRUE)))
  back <- tfl_read_output(f)
  expect_s3_class(back$content[[6L]]$args$bold, "tfl_unset")
  expect_s3_class(back$page$rtf_tables$border, "tfl_call")
  # the parts compared without the unset (its value is nothing)
  back$content[[6L]]$args$bold <- NULL
  out$content[[6L]]$args$bold <- NULL
  expect_equal(back, out, ignore_attr = FALSE)
})

test_that("a file of several reports (outputs:, base:) is an old form: one report a file", {
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c(
    "base:",
    "  kind: table",
    "  common: {population: SAF}",
    "  content:",
    "    - table_plan: {cols: TRT01A}",
    "outputs:",
    "  - id: T-A",
    "    label: A",
    "  - id: T-B",
    "    label: B",
    "    common: {population: ITT}"), f)
  e <- tryCatch(tfl_read_output(f), error = function(e) e)
  expect_s3_class(e, "tflspec_spec_keys")
  expect_setequal(e$keys, c("base", "outputs"))
  expect_true(all(e$problems$form == "report_outputs"))
  expect_match(conditionMessage(e), "one report a file", fixed = TRUE)
})

test_that("n, N, y, yes, no, off stay text as keys and values; only true / false are logical", {
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("id: T-1", "kind: table", "template: {name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]}", "content:",
               "  - plan_cells: {continuous: {n: '{N}', N: '{N}'}}",
               "  - plan_digits: {AGE: {n: 0, N: 0, mean: 1}}",
               "  - plan_sort: {keys: [n, N], stat: n}",
               "  - plan_total: {label: Y, on: yes, off: no, shown: true, hidden: false}"), f)
  o <- tfl_read_output(f)
  expect_identical(names(o$content[[1L]]$args$continuous), c("n", "N"))
  expect_identical(names(o$content[[2L]]$args$AGE), c("n", "N", "mean"))
  expect_identical(o$content[[3L]]$args$keys, c("n", "N"))
  expect_identical(o$content[[3L]]$args$stat, "n")
  a <- o$content[[4L]]$args
  expect_identical(a$label, "Y")
  expect_identical(a[["on"]], "yes")
  expect_identical(a[["off"]], "no")
  expect_identical(a$shown, TRUE)
  expect_identical(a$hidden, FALSE)
  # and back
  g <- withr::local_tempfile(fileext = ".yml")
  tfl_write_output(o, g)
  expect_equal(tfl_read_output(g)$content, o$content)
})

test_that("a sequence holding an !r or a call stays a list; one of scalars is a vector", {
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("id: T-1", "kind: table", "template: {name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]}", "content:",
               "  - plan_cells: {prob: [!r 'is.na(estimate) ~ \"NE\"', '{estimate}'], vars: [AGE, SEX], n: [1, 2]}",
               "  - plan_style: {borders: [{fn: rtf_border, args: {top: true}}, {fn: rtf_border, args: {bottom: true}}]}"), f)
  o <- tfl_read_output(f)
  a <- o$content[[1L]]$args
  expect_type(a$prob, "list")
  expect_s3_class(a$prob[[1L]], "tfl_r")
  expect_identical(a$prob[[2L]], "{estimate}")
  expect_identical(a$vars, c("AGE", "SEX"))
  expect_identical(a$n, c(1L, 2L))
  b <- o$content[[2L]]$args$borders
  expect_type(b, "list")
  expect_s3_class(b[[2L]], "tfl_call")
  # and back
  g <- withr::local_tempfile(fileext = ".yml")
  tfl_write_output(o, g)
  expect_equal(tfl_read_output(g)$content, o$content)
})

test_that("analyses under data: (the old place) stop the read, naming analysis:", {
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("id: T-1", "kind: table", "template: {name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]}", "data:", "  source: ard", "  analyses:",
               "    - id: A", "      method: categorical"), f)
  expect_error(tfl_read_output(f), "analysis: section")
})

test_that("an NA argument (table_plan(label = NA)) is written .na and read back NA", {
  o <- spec_output("table", "T-1", content = list(tfl_item("table_plan",
    list(cols = "TRT", rows = list(group = "variable"), label = NA))))
  f <- withr::local_tempfile(fileext = ".yml")
  tfl_write_output(o, f)
  expect_true(any(grepl("label: .na", readLines(f), fixed = TRUE)))
  r <- tfl_read_output(f)
  expect_identical(r$content[[1L]]$args$label, NA)
  expect_true(any(grepl("label = NA", tfl_content_code(r), fixed = TRUE)))
})

test_that("one-element sequences of analysis: and listing_col vars stay sequences (text round trip)", {
  txt <- c(
    "id: T-1", "kind: table", "template:", "  name: tflspec_v1/standard_letter",
    "data:", "  - id: adsl", "    from: ADSL",
    "    keep:", "      - USUBJID",
    "analysis:", "  analyses:", "    - id: DEM", "      method: categorical", "      data: adsl",
    "      by:", "        - TRT01A", "      variables:", "        - SEX",
    "content:", "  - table_plan:", "      cols: TRT01A",
    "  - plan_listing:", "      cols:", "        - fn: listing_col", "          args:",
    "            vars:", "              - USUBJID", "            label: Subject", "")
  f <- withr::local_tempfile(fileext = ".yml")
  g <- withr::local_tempfile(fileext = ".yml")
  writeLines(txt, f)
  tfl_write_output(tfl_read_output(f), g)
  expect_identical(readLines(g), txt)
})

test_that("plan_digits()'s rounding must be spelled as its value (\"SAS\" stops; see test-spec-strict-values.R)", {
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("id: T-1", "kind: table", "template: {name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]}", "content:",
               "  - table_plan: {cols: TRT01A}",
               "  - plan_digits: {rounding: sas}"), f)
  o <- tfl_read_output(f)
  expect_identical(o$content[[2L]]$args$rounding, "sas")
  expect_match(tfl_content_code(o), 'rounding = "sas"', fixed = TRUE, all = FALSE)
  expect_identical(tflspec:::.ard_spec_study_value(tfl_table_spec(study = c(rounding = "SAS")), "rounding"), "sas")
})

test_that("a data row with `label:` stops, naming the report and the row", {
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f), add = TRUE)
  writeLines(c("id: T-1", "kind: table", "template: {name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]}", "data:",
               "  - id: adsl_sub", "    from: ADSL", "    population: SAF",
               "  - id: adsl_p2", "    label: Safety set, phase 2", "    from: ADSL",
               "content:", "  - table_plan: {cols: TRT01A}"), f)
  e <- tryCatch(tfl_read_output(f), tflspec_spec_keys = function(e) e)
  expect_identical(e$keys, "data: adsl_p2: label")
  expect_match(conditionMessage(e), "Your own memo: write it under `note:` or in a `#` comment", fixed = TRUE)
  writeLines(c("id: T-1", "kind: table", "template: {name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]}", "data:",
               "  - id: adsl_p2", "    # Safety set, phase 2", "    from: ADSL",
               "content:", "  - table_plan: {cols: TRT01A}"), f)
  o <- tfl_read_output(f)
  expect_identical(names(o$ard$analysis_data[[1L]]), c("id", "from"))
})

test_that("a report's several templates are written on one line and read back", {
  o <- tfl_output("T-1", "table", label = "x",
                  template = list(name = c("tflspec_v1/standard_letter", "tflspec_v1/standard_table_style")))
  # (kept as one name, as a report file read keeps it)
  expect_identical(o$template$name, "tflspec_v1/standard_letter+standard_table_style")
  f <- withr::local_tempfile(fileext = ".yml")
  tfl_write_output(o, f)
  x <- readLines(f)
  expect_identical(x[4:5], c("template:", "  name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]"))
  expect_identical(tfl_read_output(f)$template$name, "tflspec_v1/standard_letter+standard_table_style")
  # (one name, and an argument's list, as yaml writes them)
  o$template <- list(name = "tflspec_v1/tflspec_summary", continuous = c("AGE", "BMI"))
  tfl_write_output(o, f)
  expect_identical(readLines(f)[4:8], c("template:", "  name: tflspec_v1/tflspec_summary", "  continuous:",
                                        "    - AGE", "    - BMI"))
})

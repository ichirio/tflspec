# The spec-v3 review of 2026-12-06, part C (dev-rep docs/review/
# spec-v3-review-2026-12-06-tflspec-C.md): the sheets round trip, the page
# merge and the series tags.  Fictional data only (the package's sample study).

rc_study <- function() tfl_read_study_spec(system.file("extdata", "spec-yaml", package = "tflspec"))
rc_report <- function() tfl_read_outputs(system.file("extdata", "spec-yaml", package = "tflspec"))[["T-14-1-1"]]
# the number after the study's standard page's header first: lines (where a
# report's body line on a fixed number goes on the sheets)
rc_after_first <- function() {
  f <- system.file("extdata", "spec-yaml", "series", "tflspec_v1", "templates", "page_standard.yml",
                   package = "tflspec")
  as.character(max(as.integer(names(yaml::read_yaml(f)$page$header$first))) + 1L)
}
rc_summary <- function(...) {
  tfl_set_report_set(tfl_output("T-9", "table", label = "Summary",
             template = list(name = "tflspec_v1/t_summary",
                             args = list(by = "TRT01A", continuous = "AGE")), ...), "SAF")
}

test_that("a report's first: / last: line overrides and their !unset come back from the sheets (M1)", {
  s <- rc_study()
  o <- rc_report()
  o$page <- list(header = list(first = list(`2` = list(right = "Draft"), `3` = tfl_unset()),
                               `1` = list(left = "A body line")),
                 footer = list(last = list(`1` = list(right = "Run {DATETIME}")),
                               `1` = list(left = "A footnote line")))
  sh <- suppressWarnings(suppressMessages(tfl_sheets_from_spec(s, list(`T-14-1-1` = o))))
  hd <- sh$table$header[sh$table$header$output_id %in% "T-14-1-1", ]
  ft <- sh$table$footer[sh$table$footer$output_id %in% "T-14-1-1", ]
  # (the fixed lines by the configuration alone: first from 1, last ending at 99;
  # a body line on a fixed number moved, to the first number after the
  # header's first lines -- counted from the study's standard page)
  body_no <- rc_after_first()
  expect_identical(hd$line, c("2", "3", body_no))
  expect_identical(hd$left[[2L]], "(none)")
  expect_identical(ft$line, c("99", "1"))
  to <- withr::local_tempdir()
  copy_series_templates(to, series = "tflspec_v1")
  suppressWarnings(suppressMessages(tfl_yaml_from_sheets(sh, to, overwrite = TRUE)))
  b <- tfl_read_outputs(to)[["T-14-1-1"]]$page
  expect_identical(b$header$first$`2`, list(right = "Draft"))
  expect_s3_class(b$header$first$`3`, "tfl_unset")
  expect_identical(b$header[[body_no]], list(left = "A body line"))
  expect_identical(b$footer$last$`1`, list(right = "Run {DATETIME}"))
  expect_identical(b$footer$`1`, list(left = "A footnote line"))
  # (and the same report through the sheets once more: as it came)
  o2 <- tfl_read_outputs(to)[["T-14-1-1"]]
  sh2 <- suppressWarnings(suppressMessages(tfl_sheets_from_spec(tfl_read_study_spec(to), list(`T-14-1-1` = o2))))
  expect_identical(sh2$table$header$line[sh2$table$header$output_id %in% "T-14-1-1"], c("2", "3", body_no))
  # the numbers
  expect_identical(tflspec:::.cfg_numbers(list(first = list(`1` = list(left = "a"), `2` = list(left = "b")),
                                               last = list(`1` = list(left = "c"), `2` = list(left = "d")))),
                   list(first = list(`1` = "1", `2` = "2"), last = list(`1` = "98", `2` = "99")))
})

test_that("a block's own !unset is said on the sheets, not dropped in silence (M1)", {
  s <- rc_study()
  o <- rc_report()
  o$page <- list(header = list(first = tfl_unset()))
  sh <- suppressWarnings(suppressMessages(tfl_sheets_from_spec(s, list(`T-14-1-1` = o))))
  expect_true(any(grepl("first: !unset", sh$not_converted$reason, fixed = TRUE)))
})

test_that("the import keeps a template report's own cards, analysis rows and data from its file (M2)", {
  s <- rc_study()
  o <- rc_summary(content = list(tfl_item("plan_paginate_rows", list(max_rows = 24L))))
  sh <- tfl_sheets_from_spec(s, list(`T-9` = o))
  # (sheets made before #1379, which do not carry them: the file's)
  own <- startsWith(sh$template_rows$param, ".")
  expect_true(any(own))
  sh$template_rows <- sh$template_rows[!own, , drop = FALSE]
  sh$template_maps <- sh$template_maps[!startsWith(sh$template_maps$param, "."), , drop = FALSE]
  to <- withr::local_tempdir()
  copy_series_templates(to, series = "tflspec_v1")
  f <- file.path(to, "spec", "outputs", "T-9.yml")
  dir.create(dirname(f), recursive = TRUE)
  tfl_write_output(o, f)
  suppressMessages(tfl_yaml_from_sheets(sh, to, overwrite = TRUE))
  b <- tfl_read_output(f)
  expect_identical(b$template$name, "tflspec_v1/t_summary")
  expect_identical(b$content[[1L]]$fn, "plan_paginate_rows")
  expect_identical(b$content[[1L]]$args$max_rows, 24L)
  # (a file of another template: nothing of it taken)
  o3 <- rc_summary(content = list(tfl_item("plan_paginate_rows", list(max_rows = 9L))))
  o3$template$name <- "tflspec_v1/t_hierarchy"
  tfl_write_output(o3, f)
  suppressMessages(tfl_yaml_from_sheets(sh, to, overwrite = TRUE))
  expect_length(tfl_read_output(f)$content, 0L)
})

test_that("a !series / !study / !fixed marker on a page is one value, not a map, in .page_over() (L1)", {
  sref <- function(k) structure(list(key = k), class = "tfl_series_ref")
  fixed <- function(v) structure(list(value = v), class = "tfl_fixed_ref")
  stref <- function(k, fb) structure(list(key = k, fallback = fb), class = "tfl_study_ref")
  po <- tflspec:::.page_over
  a <- po(list(rtf_style = list(font_size_half_points = sref("font_size"))),
          list(rtf_style = list(font_size_half_points = fixed(14L))))
  expect_identical(a$rtf_style$font_size_half_points, fixed(14L))
  b <- po(list(rtf_style = list(font_size_half_points = stref("settings.fs", 18L))),
          list(rtf_style = list(font_size_half_points = sref("small_font"))))
  expect_identical(b$rtf_style$font_size_half_points, sref("small_font"))
  c3 <- po(list(rtf_page = list(orientation = "landscape")), list(rtf_page = sref("page_args")))
  expect_identical(c3$rtf_page, sref("page_args"))
  # (a band given as a marker replaces the band)
  d <- po(list(header = list(first = list(`1` = list(left = "x")))), list(header = sref("hdr")))
  expect_identical(d$header, sref("hdr"))
  # plain maps still merge by name
  e <- po(list(rtf_style = list(a = 1, b = 2)), list(rtf_style = list(b = 3)))
  expect_identical(e$rtf_style, list(a = 1, b = 3))
})

test_that("a template report needs no series lookup: series = NULL on a folder with no copy (L2)", {
  s <- rc_study()
  sh <- suppressWarnings(suppressMessages(tfl_sheets_from_spec(s, list(`T-9` = rc_summary()))))
  to <- withr::local_tempdir()
  expect_no_error(suppressWarnings(suppressMessages(tfl_yaml_from_sheets(sh, to, overwrite = TRUE))))
  expect_identical(tfl_read_output(file.path(to, "spec", "outputs", "T-9.yml"))$template$name,
                   "tflspec_v1/t_summary")
})

test_that("the @<name> rows stop as an old form before any series lookup (L3)", {
  s <- rc_study()
  sh <- suppressWarnings(suppressMessages(tfl_sheets_from_spec(s, list(`T-14-1-1` = rc_report()))))
  h <- sh$table$header
  h <- rbind(h, h[1L, , drop = FALSE])
  h$output_id[nrow(h)] <- "@small"
  h$line[nrow(h)] <- "1"
  sh$table$header <- h
  to <- withr::local_tempdir()
  expect_error(suppressMessages(tfl_yaml_from_sheets(sh, to, overwrite = TRUE)), "@small")
})

test_that("deleting the last study token on the tokens sheet takes it out of study.yml (L5)", {
  s <- rc_study()
  s$study$tokens <- list(STUDY_NOTE = "x")
  sh <- suppressWarnings(suppressMessages(tfl_sheets_from_spec(s, list(`T-14-1-1` = rc_report()))))
  tk <- sh$table$tokens
  sh$table$tokens <- tk[!(is.na(tk$output_id) & tk$name %in% "STUDY_NOTE"), , drop = FALSE]
  to <- withr::local_tempdir()
  copy_series_templates(to, series = "tflspec_v1")
  suppressWarnings(suppressMessages(tfl_yaml_from_sheets(sh, to, overwrite = TRUE)))
  y <- yaml::read_yaml(file.path(to, "study.yml"))
  expect_null(y$tokens$STUDY_NOTE)
})

test_that("!series with more than one key and !fixed ~ stop with a written message (L6)", {
  ser <- tfl_series_read("tflspec_v1")
  x <- list(a = structure(list(key = c("x", "y")), class = "tfl_series_ref"))
  expect_error(tflspec:::.series_resolve(x, ser, template = "t"), "!series takes one key")
  y <- list(a = structure(list(value = NULL), class = "tfl_fixed_ref"))
  expect_error(tflspec:::.series_resolve(y, ser, template = "t"), "!fixed ~")
})

test_that("a report's page: !unset resolves to no page of its own (missing test 4)", {
  s <- rc_study()
  o <- rc_report()
  o$page <- tfl_unset()
  r <- tfl_resolve_output(o, s)
  expect_true(is.list(r$page))
  expect_no_error(tflspec:::.report_fold_page(tfl_unset()))
  expect_identical(tflspec:::.report_fold_page(tfl_unset()), list())
})

# ---- the review of #1116 (dev-rep docs/review/fix-prs-980-1116-2026-12-06.md) ----

test_that("a study token set back to the company's value on the sheet leaves study.yml (L1)", {
  s <- rc_study()
  s$study$tokens <- list(STUDY_NOTE = "x")
  s$options$tokens <- list(STUDY_NOTE = "y")
  sh <- suppressWarnings(suppressMessages(tfl_sheets_from_spec(s, list(`T-14-1-1` = rc_report()))))
  tk <- sh$table$tokens
  tk$value[is.na(tk$output_id) & tk$name %in% "STUDY_NOTE"] <- "y"
  sh$table$tokens <- tk
  to <- withr::local_tempdir()
  copy_series_templates(to, series = "tflspec_v1")
  suppressWarnings(suppressMessages(tfl_yaml_from_sheets(sh, to, overwrite = TRUE)))
  expect_null(yaml::read_yaml(file.path(to, "study.yml"))$tokens$STUDY_NOTE)
})

test_that("sheets with no tokens sheet keep study.yml's tokens (L2)", {
  s <- rc_study()
  s$study$tokens <- list(STUDY_NOTE = "x")
  sh <- suppressWarnings(suppressMessages(tfl_sheets_from_spec(s, list(`T-14-1-1` = rc_report()))))
  sh$table$tokens <- NULL
  to <- withr::local_tempdir()
  copy_series_templates(to, series = "tflspec_v1")
  suppressWarnings(suppressMessages(tfl_yaml_from_sheets(sh, to, overwrite = TRUE)))
  expect_identical(yaml::read_yaml(file.path(to, "study.yml"))$tokens$STUDY_NOTE, "x")
})

test_that("a body line moved off a fixed number takes a free number below 99 (L3)", {
  s <- rc_study()
  o <- rc_report()
  o$page <- list(footer = list(`99` = list(left = "A footnote line")))
  sh <- suppressWarnings(suppressMessages(tfl_sheets_from_spec(s, list(`T-14-1-1` = o))))
  ft <- sh$table$footer[sh$table$footer$output_id %in% "T-14-1-1", ]
  expect_identical(ft$line, "1")
})

test_that("rows on a style that cannot be read in the folder are said in _not_converted (M1 of the review)", {
  s <- rc_study()
  o <- tfl_set_report_set(tfl_output("T-9", "table", label = "Demographics",
                  template = list(name = "demog", by = "TRT01A", continuous = "AGE")), "SAF")
  o$page <- list(header = list(`7` = list(left = "A body line")))
  sh <- suppressWarnings(suppressMessages(tfl_sheets_from_spec(s, list(`T-9` = o))))
  to <- withr::local_tempdir()
  r <- suppressWarnings(suppressMessages(tfl_yaml_from_sheets(sh, to, overwrite = TRUE)))
  expect_true(any(grepl("style could not be read|no copy of the series", r$not_converted$reason)))
})

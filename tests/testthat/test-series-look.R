# tfl_series_look_from_sheets(): a workbook's study-wide rows (a blank
# output_id: the company standard's page and table cards) written into one
# series (canon 12-05, 3d2b3ca; the converter's old P10 write, #1078)

# a study with its copy of tflspec_v1 (the pristine series); its folder
look_study <- function(env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(d, "spec", "outputs"), recursive = TRUE)
  write_study_yml(d, "study_id: S-1")
  copy_series_templates(d, series = "tflspec_v1")
  d
}
look_series <- function(d) file.path(tflspec:::.study_series_root(d), "tflspec_v1")
# the rows of a folder of sheets, one <sheet>.csv each (every cell text)
look_fixture_rows <- function(dir) {
  f <- list.files(dir, "[.]csv$", full.names = TRUE)
  stats::setNames(lapply(f, utils::read.csv, colClasses = "character", na.strings = "NA",
                         check.names = FALSE, encoding = "UTF-8"),
                  sub("[.]csv$", "", basename(f)))
}
# a sheet's rows with more rows, the columns of both
look_rbind <- function(x, y) {
  if (is.null(x) || !nrow(x)) return(y)
  for (k in setdiff(names(y), names(x))) x[[k]] <- rep(NA_character_, nrow(x))
  for (k in setdiff(names(x), names(y))) y[[k]] <- rep(NA_character_, nrow(y))
  rbind(x, y[names(x)])
}
look_md5 <- function(ser) tools::md5sum(sort(list.files(ser, recursive = TRUE, full.names = TRUE)))

# a company workbook's study-wide rows, as tflplanner passes them (its
# default_<sheet> sheets, the prefix dropped, output_id blank): a 3-line
# header, a footer, font and size 18, a margin, a cells card and a stub card;
# and a report's rows beside them
look_sheets <- function() {
  na <- NA_character_
  list(table = list(
    header = data.frame(output_id = c(na, na, na, "T-1"), line = c("1", "2", "3", "4"),
                        left = c("Example Pharma", "Protocol: {STUDY_ID}", na, "A report's own line"),
                        center = c(na, na, "{OUTPUT_TITLE}", na),
                        right = c("CONFIDENTIAL", "Page {PAGE} of {TOTAL_PAGES}", na, na)),
    footer = data.frame(output_id = na, line = "1", left = "{PROGRAM}", right = "{DATETIME}"),
    page = data.frame(output_id = na, font = "Arial", font_size_half_points = "18",
                      margin_left_in = "1.25"),
    cells = data.frame(output_id = na, template = "{n} ({p:.0f%})"),
    layout = data.frame(output_id = na, stub_name = "Statistic", stub_before = "TRUE"),
    tokens = data.frame(output_id = c(na, na, "T-1"), name = c("COMPANY", "STUDY_NOTE", "OUTPUT_TITLE"),
                        value = c("Example Pharma", "a note", "Demographics"))),
    ard = list(), planner = data.frame(output_id = "T-1"))
}

test_that("SR0302 SR0305 the study-wide rows round-trip: a report on the series' page and table look folds to them", {
  d <- look_study()
  ser <- look_series(d)
  msgs <- testthat::capture_messages(r <- tfl_series_look_from_sheets(look_sheets(), ser))
  expect_match(msgs, "report row", fixed = TRUE)
  expect_setequal(basename(r$paths), c("page_standard.yml", "style_table.yml"))
  # the files as a series holds them: the page complete, the cards with their ids
  pg <- tflspec:::.series_read_yaml(file.path(ser, "templates", "page_standard.yml"))$page
  expect_identical(pg$rtf_style$font_size_half_points, 18L)
  expect_identical(pg$rtf_document$font_table[[1L]]$name, "Arial")
  expect_identical(pg$rtf_page$margin_left_in, 1.25)
  expect_length(pg$header$first, 3L)
  expect_null(pg$header$last)
  expect_null(pg$rtf_tables)          # the series' own page is replaced whole
  st <- tflspec:::.series_read_yaml(file.path(ser, "templates", "style_table.yml"))
  expect_null(st$extends)
  ids <- vapply(st$content, function(it) it$id %||% "", "")
  expect_setequal(ids, c("cells", "stub"))
  # a report of a study that copied this series, on its page and table look
  o <- tfl_output("T-1", "table",
                  content = list(tfl_item("table_plan", list(cols = "TRT01A", rows = list(group = "variable")))),
                  template = list(name = "tflspec_v1/page_standard+style_table"))
  ro <- tfl_resolve_output(o, tfl_read_study_spec(d))
  expect_identical(ro$page$header[["1"]]$left, "Example Pharma")
  expect_identical(ro$page$header[["1"]]$right, "CONFIDENTIAL")
  expect_identical(ro$page$header[["2"]]$right, "Page {PAGE} of {TOTAL_PAGES}")
  expect_identical(ro$page$header[["3"]]$center, "{OUTPUT_TITLE}")
  expect_length(ro$page$header, 3L)
  expect_identical(ro$page$footer[["1"]]$left, "{PROGRAM}")
  expect_identical(ro$page$rtf_style$font_size_half_points, 18L)
  expect_identical(ro$page$rtf_page$margin_left_in, 1.25)
  fns <- vapply(ro$content, function(it) it$fn, "")
  # (the making cards first, canon 12-01: normalize_ard() though the series writes none)
  expect_identical(fns[1:2], c("normalize_ard", "table_plan"))
  cells <- ro$content[[match("plan_cells", fns)]]$args
  expect_true("{n} ({p:.0f%})" %in% unlist(cells))
  expect_identical(ro$content[[match("plan_stub", fns)]]$args$name, "Statistic")
  expect_true(isTRUE(ro$content[[match("plan_stub", fns)]]$args$before))
})

test_that("a workbook's study-wide rows give the program the old path gave", {
  # SAMPLE-01 (inst/extdata/spec-yaml).  fixtures/series-look: its old
  # workbook's study-wide rows (*.csv: tflspec 6a6a3975e's
  # tfl_sheets_from_yaml(), before #1078) and what that version's converter
  # wrote from them into a pristine copy of tflspec_v1 (old-standard*.yml,
  # its P10 write).  The same rows written by this function give T-14-1-1
  # the same program as the old files.
  fx <- testthat::test_path("fixtures", "series-look")
  spec_copy <- function(env = parent.frame()) {
    d <- withr::local_tempdir(.local_envir = env)
    file.copy(system.file("extdata", "spec-yaml", package = "tflspec"), d, recursive = TRUE)
    d <- file.path(d, "spec-yaml")
    ser <- file.path(tflspec:::.study_series_root(d), "tflspec_v1")
    unlink(ser, recursive = TRUE)
    file.copy(tfl_series_dir("tflspec_v1"), dirname(ser), recursive = TRUE)
    d
  }
  old <- spec_copy()
  # (the old files in the new names: standard's page is page_standard's,
  # standard_table's cards style_table's, extending nothing)
  for (k in c("standard", "standard_table")) {
    f <- c(standard = "page_standard", standard_table = "style_table")[[k]]
    l <- readLines(file.path(fx, paste0("old-", k, ".yml")), warn = FALSE)
    l <- sub(paste0("^name: ", k, "$"), paste0("name: ", f), l)
    l <- l[l != "extends: standard"]
    writeLines(l, file.path(tflspec:::.study_series_root(old), "tflspec_v1", "templates", paste0(f, ".yml")))
  }
  new <- spec_copy()
  ser <- file.path(tflspec:::.study_series_root(new), "tflspec_v1")
  rows <- look_fixture_rows(fx)
  sh <- tfl_sheets_from_yaml(new)
  # (the study's own blank rows replaced by the workbook's: one row a token)
  for (s in names(rows)) {
    x <- sh$table[[s]]
    if (!is.null(x) && nrow(x)) x <- x[!is.na(x$output_id) & nzchar(x$output_id), , drop = FALSE]
    sh$table[[s]] <- look_rbind(x, rows[[s]])
  }
  r <- suppressMessages(tfl_series_look_from_sheets(sh, ser))
  expect_setequal(basename(r$paths), c("page_standard.yml", "style_table.yml"))
  # the files the old converter wrote, but its bare normalize_ard() card
  # (every table's content takes one, canon 12-01)
  rd <- function(d, f) tflspec:::.series_read_yaml(file.path(tflspec:::.study_series_root(d), "tflspec_v1",
                                                             "templates", f))
  # (but the label, the series' own)
  rd <- function(d, f) {
    y <- tflspec:::.series_read_yaml(file.path(tflspec:::.study_series_root(d), "tflspec_v1", "templates", f))
    y$label <- NULL
    y$spec_version <- NULL
    y
  }
  expect_identical(rd(new, "page_standard.yml"), rd(old, "page_standard.yml"))
  ot <- rd(old, "style_table.yml")
  expect_identical(names(ot$content[[1L]]), "normalize_ard")
  ot$content <- ot$content[-1L]
  expect_identical(rd(new, "style_table.yml"), ot)
  code <- function(dir) {
    s <- tfl_read_study_spec(dir)
    o <- tfl_read_outputs(dir)[["T-14-1-1"]]
    c(tfl_content_code(tfl_resolve_output(o, s)), tfl_report_code(o, study = s))
  }
  expect_identical(code(new), code(old))
})

test_that("SR0309 a style the series has not got stops, and no built-in style takes its place", {
  ser <- look_series(look_study())
  f <- file.path(ser, "templates", "style_table.yml")
  expect_true(file.exists(f))
  unlink(f)
  expect_error(tfl_series_look_from_sheets(look_sheets(), ser),
               "the series tflspec_v1 has no style_table", fixed = TRUE)
  expect_false(file.exists(f))
})

test_that("no series.yml stops; the report rows are ignored, said in one message", {
  d <- withr::local_tempdir()
  expect_error(tfl_series_look_from_sheets(look_sheets(), d), "has no series.yml")
  ser <- look_series(look_study())
  msgs <- testthat::capture_messages(r <- tfl_series_look_from_sheets(look_sheets(), ser))
  expect_length(msgs, 1L)
  # (the header's T-1 row and the tokens' T-1 row)
  expect_match(msgs, "2 report row(s) ignored", fixed = TRUE)
  expect_match(msgs, "spec/options.yml `tokens:`): COMPANY, STUDY_NOTE", fixed = TRUE)
  nc <- r$not_converted
  expect_named(nc, c("sheet", "item", "reason"))
  expect_setequal(nc$item[nc$sheet == "tokens"], c("COMPANY", "STUDY_NOTE"))
  # a sheet or a column the table spec has not got: said, not read
  sh <- look_sheets()
  sh$table$settings <- data.frame(key = "font", value = "Arial")
  sh$table$footer$colour <- "red"
  nc2 <- suppressMessages(tfl_series_look_from_sheets(sh, ser))$not_converted
  expect_true(all(c("settings", "colour") %in% c(nc2$sheet, nc2$item)))
  # the report's own line went nowhere
  pg <- tflspec:::.series_read_yaml(file.path(ser, "templates", "page_standard.yml"))$page
  expect_false("A report's own line" %in% unlist(pg))
  # (series.yml is not changed)
  expect_identical(unname(tools::md5sum(file.path(ser, "series.yml"))),
                   unname(tools::md5sum(file.path(tfl_series_dir("tflspec_v1"), "series.yml"))))
})

test_that("a second call with the same sheets changes no byte", {
  ser <- look_series(look_study())
  suppressMessages(tfl_series_look_from_sheets(look_sheets(), ser))
  before <- look_md5(ser)
  suppressMessages(r <- tfl_series_look_from_sheets(look_sheets(), ser))
  expect_identical(look_md5(ser), before)
  expect_setequal(basename(r$paths), c("page_standard.yml", "style_table.yml"))
})

test_that("tfl_yaml_from_sheets() still writes into no series copy", {
  # (the look is this function's; the converter's study-wide rows stop, #1078)
  d <- look_study()
  before <- look_md5(look_series(d))
  sh <- list(table = tfl_table_spec(look_sheets()$table))
  err <- tryCatch(tfl_yaml_from_sheets(sh, d, overwrite = TRUE), error = identity)
  expect_s3_class(err, "tflspec_old_form")
  expect_identical(look_md5(look_series(d)), before)
})

test_that(".look_put() replaces a block whose list is not indented, up to the next top-level key", {
  d <- withr::local_tempdir()
  dir.create(file.path(d, "templates"))
  f <- file.path(d, "templates", "standard_table.yml")
  writeLines(c("name: standard_table", "content:", "- id: cells", "  plan_cells: {default: '{n}'}",
               "- id: stub", "  plan_stub: {}", "", "# the page", "page:", "  titles: ~"), f)
  tflspec:::.look_put(d, "standard_table", "content", list(list(plan_total = list(position = "last"))), "fn()")
  y <- yaml::read_yaml(f)
  expect_identical(names(y), c("name", "content", "page"))
  expect_length(y$content, 1L)
  expect_identical(names(y$content[[1L]]), "plan_total")
  expect_false(any(grepl("plan_cells|plan_stub", readLines(f))))
  expect_true("page:" %in% readLines(f))
})

test_that("SR0304 the other page style of the copy (page_small) is not changed", {
  d <- look_study()
  ser <- look_series(d)
  small <- file.path(ser, "templates", "page_small.yml")
  before <- tools::md5sum(small)
  suppressMessages(tfl_series_look_from_sheets(look_sheets(), ser))
  expect_identical(tools::md5sum(small), before)
})

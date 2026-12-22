# An edited flat-view workbook taken back into the YAML spec, by key

test_that("edited rows update their items by key; new rows add; the rest is untouched", {
  skip_if_not_installed("openxlsx")
  src <- system.file("extdata", "spec-yaml", package = "tflspec")
  d <- withr::local_tempdir()
  file.copy(list.files(src, full.names = TRUE), d, recursive = TRUE)
  f <- file.path(d, "view.xlsx")
  tfl_write_spec_xlsx(d, f)
  # edit in "Excel": a token, a title line, an analysis's variables, a new footnote line,
  # a code list's label, a new population row
  wb <- openxlsx::loadWorkbook(f)
  ed <- function(sheet, fun) {
    x <- openxlsx::read.xlsx(wb, sheet)
    x[] <- lapply(x, as.character)
    x <- fun(x)
    openxlsx::removeWorksheet(wb, sheet); openxlsx::addWorksheet(wb, sheet)
    openxlsx::writeData(wb, sheet, x, keepNA = FALSE)
  }
  ed("tokens", function(x) { x$value[x$name == "OUTPUT_POPULATION"] <- "Edited population"; x })
  ed("titles", function(x) { x$center[x$line == "2"] <- "Demographics (edited)"; x })
  ed("analyses", function(x) { x$variables[x$id == "CAT"] <- "AGEGR1 | SEX"; x })
  ed("footnotes", function(x) rbind(x, data.frame(output_id = "T-14-1-1", line = "2", left = "New note.", stringsAsFactors = FALSE)))
  ed("codelists", function(x) { x$label[x$value == "Control"] <- "Ctrl"; x })
  openxlsx::saveWorkbook(wb, f, overwrite = TRUE)

  r <- tflspec:::tfl_import_spec_xlsx(d, f)
  expect_true(any(r$changes$sheet == "tokens" & r$changes$to == "Edited population"))
  expect_true(any(r$changes$sheet == "titles" & r$changes$key == "T-14-1-1 / 2"))
  expect_true(any(r$changes$sheet == "analyses" & r$changes$column == "variables"))
  expect_true(any(grepl("^footnotes: T-14-1-1 / 2", r$added)))
  expect_true(any(r$changes$sheet == "codelists" & r$changes$to == "Ctrl"))
  # the files: the report's token, title, analyses, footnote, code list
  s <- tfl_read_study_spec(d)
  expect_identical(s$study$tokens$STATUS, "DRAFT")   # untouched
  o <- tfl_read_outputs(d)[["T-14-1-1"]]
  expect_identical(o$tokens$OUTPUT_POPULATION, "Edited population")
  expect_identical(o$page$titles[["2"]]$center, "Demographics (edited)")
  expect_identical(o$page$footnotes[["2"]]$left, "New note.")
  expect_identical(o$ard$analyses[[3L]]$variables, c("AGEGR1", "SEX"))
  expect_identical(o$codelists$TRT01A[[2L]]$label, "Ctrl")
  # what the workbook cannot hold is as it was
  expect_identical(vapply(o$content, `[[`, "", "fn")[6L], "plan_cell_style")
  expect_s3_class(o$content[[6L]]$args$where, "tfl_r")
  expect_identical(o$ard$analyses[[2L]]$statistics[[2L]], "mean")
  # the same workbook again: nothing changes
  r2 <- tflspec:::tfl_import_spec_xlsx(d, f)
  expect_identical(nrow(r2$changes), 0L)
  expect_length(r2$added, 0L)
})

xi_edit <- function(f, sheet, fun) {
  wb <- openxlsx::loadWorkbook(f)
  x <- openxlsx::read.xlsx(wb, sheet)
  x[] <- lapply(x, as.character)
  x <- fun(x)
  openxlsx::removeWorksheet(wb, sheet); openxlsx::addWorksheet(wb, sheet)
  openxlsx::writeData(wb, sheet, x, keepNA = FALSE)
  openxlsx::saveWorkbook(wb, f, overwrite = TRUE)
}

test_that("the sample study's workbook imports unchanged; a row with no report on a page sheet stops", {
  skip_if_not_installed("openxlsx")
  # (the sample study: its page, its copied series' standard)
  src <- test_path("fixtures", "programs-family", "study", "sample")
  d <- withr::local_tempdir()
  file.copy(list.files(src, full.names = TRUE), d, recursive = TRUE)
  before <- readLines(file.path(d, "spec", "defaults.yml"))
  f <- file.path(d, "view.xlsx")
  tfl_write_spec_xlsx(d, f)
  r <- tflspec:::tfl_import_spec_xlsx(d, f)
  expect_identical(nrow(r$changes), 0L)
  expect_identical(readLines(file.path(d, "spec", "defaults.yml")), before)
  # (a header row with no output_id: the study's page is its copied series'
  # `standard`, edited there, not in the workbook)
  wb <- openxlsx::loadWorkbook(f)
  openxlsx::addWorksheet(wb, "header")
  openxlsx::writeData(wb, "header", data.frame(output_id = NA_character_, line = "1",
                                               left = "Edited Pharma"), keepNA = FALSE)
  openxlsx::saveWorkbook(wb, f, overwrite = TRUE)
  expect_error(tflspec:::tfl_import_spec_xlsx(d, f, write = FALSE),
               "tfl_series_look_from_sheets(sheets, \"spec/series/<series>\") (it writes spec/series/<series>/templates/page_standard.yml and style_table.yml)",
               fixed = TRUE)
})

test_that("a spec folder's series is not written by an import; a row with no report stops, naming the series edit", {
  skip_if_not_installed("openxlsx")
  # (a spec folder: its series under series/, its page that series' standard)
  src <- system.file("extdata", "spec-yaml", package = "tflspec")
  d <- withr::local_tempdir()
  file.copy(list.files(src, full.names = TRUE), d, recursive = TRUE)
  std <- file.path(.study_series_root(d), "tflspec_v1", "templates", "page_standard.yml")
  before <- readLines(std)
  f <- file.path(d, "view.xlsx")
  tfl_write_spec_xlsx(d, f)
  r <- tflspec:::tfl_import_spec_xlsx(d, f)
  expect_identical(nrow(r$changes), 0L)
  expect_identical(readLines(std), before)
  xi_edit(f, "titles", function(x) {
    x[nrow(x) + 1L, ] <- NA
    x$line[nrow(x)] <- "9"
    x$center[nrow(x)] <- "Edited"
    x
  })
  e <- tryCatch(tflspec:::tfl_import_spec_xlsx(d, f, write = FALSE), error = conditionMessage)
  expect_match(e, "tfl_series_look_from_sheets(sheets, \"spec/series/<series>\") (it writes spec/series/<series>/templates/page_standard.yml and style_table.yml)",
               fixed = TRUE)
  expect_identical(readLines(std), before)
})


# ---- a band's first: / last: blocks: the line is the YAML key ----

# the sample spec with T-14-1-1's page given block lines (`extra`: YAML text
# under page:)
xi_blocks <- function(extra) {
  src <- system.file("extdata", "spec-yaml", package = "tflspec")
  d <- withr::local_tempdir(.local_envir = parent.frame())
  file.copy(list.files(src, full.names = TRUE), d, recursive = TRUE)
  f <- file.path(d, "outputs", "T-14-1-1.yml")
  x <- readLines(f)
  i <- match("page:", x)
  writeLines(append(x, extra, after = i), f)
  d
}

test_that("a report's first: / last: entries and !unset go to the workbook as `first 4` and come back", {
  skip_if_not_installed("openxlsx")
  d <- xi_blocks(c("  header:",
                   "    first:",
                   "      4: {center: Table 14.1.1}",
                   "      5: !unset",
                   "    1: {left: A body line}",
                   "  footer:",
                   "    last: !unset"))
  want <- tfl_read_outputs(d)[["T-14-1-1"]]$page
  f <- file.path(d, "view.xlsx")
  tfl_write_spec_xlsx(d, f)
  hd <- openxlsx::read.xlsx(f, "header")
  hd <- hd[hd$output_id %in% "T-14-1-1", ]
  expect_identical(hd$line, c("first 4", "first 5", "1"))
  expect_identical(hd$center[[1L]], "Table 14.1.1")
  expect_identical(hd$left[[2L]], "(none)")
  ft <- openxlsx::read.xlsx(f, "footer")
  expect_identical(ft$line[ft$output_id %in% "T-14-1-1"], "last")
  # (the same workbook back: nothing changes)
  r <- tflspec:::tfl_import_spec_xlsx(d, f)
  expect_identical(nrow(r$changes), 0L)
  expect_length(r$added, 0L)
  # (into the spec without them: the blocks come back as the YAML had them)
  e <- xi_blocks(character())
  r <- tflspec:::tfl_import_spec_xlsx(e, f)
  got <- tfl_read_outputs(e)[["T-14-1-1"]]$page
  expect_identical(got$header$first$`4`, list(center = "Table 14.1.1"))
  expect_s3_class(got$header$first$`5`, "tfl_unset")
  expect_identical(got$header$`1`, want$header$`1`)
  expect_s3_class(got$footer$last, "tfl_unset")
  expect_true(any(grepl("^header: T-14-1-1 / first 4$", r$added)))
})

# a sheet with one more row for T-14-1-1 (its other cells empty)
xi_row <- function(x, ...) {
  v <- list(output_id = "T-14-1-1", ...)
  x[nrow(x) + 1L, ] <- NA
  for (k in names(v)) x[[k]][nrow(x)] <- v[[k]]
  x
}

test_that("a band line the flat workbook does not know stops, both ways: no hollow row", {
  skip_if_not_installed("openxlsx")
  d <- xi_blocks(c("  header:", "    top: {left: Lost}"))
  expect_error(tfl_write_spec_xlsx(d, file.path(d, "view.xlsx")),
               "report T-14-1-1 page.header: line `top`")
  d <- xi_blocks(c("  header:", "    first: {left: Not a block}"))
  expect_error(tfl_write_spec_xlsx(d, file.path(d, "view.xlsx")),
               "line `first left` is not a line number")
  d <- xi_blocks(character())
  f <- file.path(d, "view.xlsx")
  tfl_write_spec_xlsx(d, f)
  xi_edit(f, "titles", function(x) xi_row(x, line = "top 1", center = "X"))
  expect_error(tflspec:::tfl_import_spec_xlsx(d, f), "line `top 1` is not a line number")
  tfl_write_spec_xlsx(d, f)
  xi_edit(f, "titles", function(x) xi_row(x, line = "first", center = "X"))
  expect_error(tflspec:::tfl_import_spec_xlsx(d, f), "alone is the block's \\(none\\)")
})

# ---- the import runs tfl_check_spec() on the converted result before it writes (SR0610) ----

xic_study <- function(env = parent.frame()) {
  skip_if_not_installed("openxlsx")
  src <- system.file("extdata", "spec-yaml", package = "tflspec")
  d <- tempfile("xic-")
  dir.create(d)
  withr::defer(unlink(d, recursive = TRUE), envir = env)
  file.copy(list.files(src, full.names = TRUE), d, recursive = TRUE)
  d
}
xic_files <- function(d) {
  f <- list.files(d, recursive = TRUE, full.names = TRUE)
  f <- f[basename(f) != "view.xlsx"]
  stats::setNames(unname(tools::md5sum(f)), f)
}

test_that("a clean import is checked with tfl_check_spec() and saved", {
  d <- xic_study()
  f <- file.path(d, "view.xlsx")
  tfl_write_spec_xlsx(d, f)
  xi_edit(f, "titles", function(x) { x$center[x$line == "2"] <- "Demographics (checked)"; x })
  r <- tflspec:::tfl_import_spec_xlsx(d, f)
  expect_true(length(r$files) > 0L)
  expect_identical(tfl_read_outputs(d)[["T-14-1-1"]]$page$titles[["2"]]$center, "Demographics (checked)")
})

test_that("an import that adds an error the check reports writes nothing and says so", {
  d <- xic_study()
  f <- file.path(d, "view.xlsx")
  tfl_write_spec_xlsx(d, f)
  # a code list the study has not got
  xi_edit(f, "codelists", function(x) {
    x$list <- x$list %||% NA_character_
    x$list[x$variable == "TRT01A"] <- "NOPE"
    x
  })
  before <- xic_files(d)
  e <- tryCatch(suppressMessages(tflspec:::tfl_import_spec_xlsx(d, f)), error = conditionMessage)
  expect_match(e, "nothing written: the workbook's changes add errors that tfl_check_spec() reports", fixed = TRUE)
  expect_match(e, "NOPE", fixed = TRUE)
  expect_identical(xic_files(d), before)
})

test_that("an error the files already had does not stop an import with no new error", {
  d <- xic_study()
  # (an old error: a report file that cannot be read, which the workbook
  # does not change)
  f <- file.path(d, "view.xlsx")
  tfl_write_spec_xlsx(d, f)
  old <- function() tfl_check_spec(d, adam = FALSE)
  # make an error exist before the import: a report file that cannot be read
  bad <- file.path(.spec_dir(d), "outputs", "T-OLD.yml")
  writeLines(c("id: T-OLD", "kind: table", "content: [", ""), bad)
  p0 <- suppressWarnings(suppressMessages(old()))
  expect_true(any(p0$level == "error"))
  xi_edit(f, "titles", function(x) { x$center[x$line == "2"] <- "Demographics (old error)"; x })
  # (the messages are kept: the check ran, it was not skipped)
  msgs <- character()
  r <- withCallingHandlers(tflspec:::tfl_import_spec_xlsx(d, f),
                           message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") })
  expect_false(any(grepl("not checked", msgs, fixed = TRUE)))
  expect_true(length(r$files) > 0L)
  o <- tfl_read_output(file.path(.spec_dir(d), "outputs", "T-14-1-1.yml"))
  expect_identical(o$page$titles[["2"]]$center, "Demographics (old error)")
})

test_that("an old error and a different new error at the same place: the new one stops the import", {
  d <- xic_study()
  rf <- file.path(.spec_dir(d), "outputs", "T-14-1-1.yml")
  y <- readLines(rf)
  i <- grep("^codelists:", y)
  # (an old error: TRT01A refers to a study list the study has not got)
  writeLines(c(y[seq_len(i)], "  TRT01A: {list: GENDER}", y[(i + 4L):length(y)]), rf)
  old <- tfl_check_spec(d, adam = FALSE)
  expect_true(any(old$level == "error" & old$output_id %in% "T-14-1-1" & grepl("GENDER", old$message, fixed = TRUE)))
  f <- file.path(d, "view.xlsx")
  tfl_write_spec_xlsx(d, f)
  # (the workbook names another missing list at that place)
  xi_edit(f, "codelists", function(x) {
    x$list <- x$list %||% NA_character_
    x$list[x$variable == "TRT01A"] <- "NOPE"
    x
  })
  before <- xic_files(d)
  e <- tryCatch(suppressMessages(tflspec:::tfl_import_spec_xlsx(d, f)), error = conditionMessage)
  expect_match(e, "nothing written", fixed = TRUE)
  expect_match(e, "NOPE", fixed = TRUE)
  expect_identical(xic_files(d), before)
})

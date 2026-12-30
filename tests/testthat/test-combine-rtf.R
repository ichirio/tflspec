# tfl_combine_rtf(): a study's report RTFs combined into one RTF with a
# table of contents (tflspec#1360, tflplanner spec 5-7-5).  A fictional
# study of three reports, made-up titles only.

crt_study <- function(env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  d <- file.path(root, "study")
  dir.create(file.path(d, "spec", "outputs"), recursive = TRUE)
  writeLines(c("spec_version: 3", "study_id: CRT-1",
               "settings: {file: '{output_id}.rtf'}"), file.path(d, "study.yml"))
  # (the TOC's order is not the files' order)
  writeLines(c("outputs:",
               "  - {id: T-14-2-1, kind: table, sets: [Topline]}",
               "  - {id: T-14-1-1, kind: table}",
               "  - {id: T-14-3-1, kind: table, sets: [Topline]}"),
             file.path(d, "spec", "toc.yml"))
  # (the series' header prints the report's label, title and analysis set:
  # T-14-1-1's set by its own token, T-14-2-1 with a title line of its own)
  copy_series_templates(d, series = "tflspec_v1")
  own <- list("T-14-1-1" = c("label: Demographics", "tokens: {OUTPUT_POPULATION: Safety Population}"),
              "T-14-2-1" = c("label: Disposition", "page:", "  titles:",
                             "    '1': {center: All Randomized Subjects}"),
              "T-14-3-1" = "label: Adverse Events")
  for (id in names(own)) {
    writeLines(c(paste0("id: ", id), "kind: table", "template: {name: tflspec_v1/page_standard}",
                 own[[id]]),
               file.path(d, "spec", "outputs", paste0(id, ".yml")))
  }
  rtf <- file.path(root, "output")
  dir.create(rtf)
  list(dir = d, rtf = rtf, root = root)
}

crt_rtf <- function(dir, ids, slot = TRUE) {
  for (id in ids) {
    doc <- rtfreporter::rtf_titles(
      rtfreporter::rtf_tables(rtfreporter::rtf_document(),
                              data.frame(Parameter = "Age", Value = "51.0")),
      # (a {BOOK_PAGE} slot in the titles, for the book page)
      list(c(id, "Fictional", if (slot) "{BOOK_PAGE}")))
    rtfreporter::generate_rtfreport(doc, file.path(dir, paste0(id, ".rtf")), overwrite = TRUE)
  }
}

test_that("tfl_combine_rtf(): the numbers' order, the TOC lines, the missing one listed (#1360)", {
  s <- crt_study()
  crt_rtf(s$rtf, c("T-14-1-1", "T-14-2-1"))
  out <- file.path(s$root, "combined.rtf")
  expect_message(res <- tfl_combine_rtf(s$dir, s$rtf, output_file = out),
                 "1 report\\(s\\) with no RTF left out: T-14-3-1")
  expect_identical(res$file, out)
  expect_identical(res$included$output_id, c("T-14-1-1", "T-14-2-1"))
  expect_identical(res$included$toc,
                   c("Table 14.1.1 Demographics (Safety Population)",
                     "Table 14.2.1 Disposition All Randomized Subjects"))
  expect_identical(res$missing,
                   data.frame(output_id = "T-14-3-1", number = "Table 14.3.1",
                              title = "Adverse Events", stringsAsFactors = FALSE))
  expect_true(file.exists(out))
  txt <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_match(txt, "Table 14.2.1 Disposition All Randomized Subjects", fixed = TRUE)
  expect_match(txt, "Table 14.1.1 Demographics (Safety Population)", fixed = TRUE)
  expect_true(regexpr("Table 14.1.1 Demographics", txt, fixed = TRUE) <
                regexpr("Table 14.2.1 Disposition", txt, fixed = TRUE))
  # (the files given as a vector: the same)
  res2 <- suppressMessages(tfl_combine_rtf(tfl_read_study_spec(s$dir),
                                           list.files(s$rtf, full.names = TRUE),
                                           output_file = out, overwrite = TRUE))
  expect_identical(res2$included$toc, res$included$toc)
  # (written over only when asked)
  expect_error(suppressMessages(tfl_combine_rtf(s$dir, s$rtf, output_file = out)), "overwrite")
})

test_that("tfl_combine_rtf(): `set` keeps only its reports; one file is copied (#1360)", {
  s <- crt_study()
  crt_rtf(s$rtf, c("T-14-1-1", "T-14-2-1", "T-14-3-1"))
  out <- file.path(s$root, "topline.rtf")
  res <- tfl_combine_rtf(s$dir, s$rtf, set = "Topline", output_file = out)
  expect_identical(res$included$output_id, c("T-14-2-1", "T-14-3-1"))
  expect_identical(nrow(res$missing), 0L)
  txt <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_false(grepl("Demographics", txt, fixed = TRUE))
  expect_error(tfl_combine_rtf(s$dir, s$rtf, set = "Final", output_file = out, overwrite = TRUE),
               "no report of the study is in set Final")
  # one report of the set with an RTF: copied, no TOC
  unlink(file.path(s$rtf, "T-14-3-1.rtf"))
  one <- file.path(s$root, "one.rtf")
  expect_message(expect_message(r1 <- tfl_combine_rtf(s$dir, s$rtf, set = "Topline", output_file = one),
                                "no RTF left out: T-14-3-1"), "copied as it is, with no cover")
  expect_identical(unname(tools::md5sum(one)), unname(tools::md5sum(file.path(s$rtf, "T-14-2-1.rtf"))))
  expect_identical(r1$included$output_id, "T-14-2-1")
})

test_that("tfl_combine_rtf(): no RTF at all is an error (#1360)", {
  s <- crt_study()
  expect_error(tfl_combine_rtf(s$dir, s$rtf, output_file = file.path(s$root, "x.rtf")),
               "none of the 3 report\\(s\\) has an RTF")
  expect_false(file.exists(file.path(s$root, "x.rtf")))
})

test_that("tfl_combine_rtf(): the reports read once, each resolved once (CONTRIBUTING Performance)", {
  s <- crt_study()
  crt_rtf(s$rtf, c("T-14-1-1", "T-14-2-1", "T-14-3-1"))
  ns <- asNamespace("tflspec")
  n <- list(read = 0L, resolve = 0L)
  readf <- ns$.read_outputs_files
  resolve <- ns$tfl_resolve_output
  local_mocked_bindings(
    .read_outputs_files = function(...) {
      n$read <<- n$read + 1L
      readf(...)
    },
    tfl_resolve_output = function(...) {
      n$resolve <<- n$resolve + 1L
      resolve(...)
    })
  tfl_combine_rtf(s$dir, s$rtf, output_file = file.path(s$root, "all.rtf"))
  expect_identical(n$read, 1L)
  # (no report resolved: its titles read light, #1368)
  expect_identical(n$resolve, 0L)
})

test_that("tfl_combine_rtf(): output_ids' order and selection, with set (#1365)", {
  s <- crt_study()
  crt_rtf(s$rtf, c("T-14-1-1", "T-14-2-1", "T-14-3-1"))
  out <- file.path(s$root, "chosen.rtf")
  res <- tfl_combine_rtf(s$dir, s$rtf, output_file = out,
                         output_ids = c("T-14-3-1", "T-14-1-1"))
  expect_identical(res$included$output_id, c("T-14-3-1", "T-14-1-1"))
  txt <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_false(grepl("Disposition", txt, fixed = TRUE))
  expect_true(regexpr("Table 14.3.1 Adverse Events", txt, fixed = TRUE) <
                regexpr("Table 14.1.1 Demographics", txt, fixed = TRUE))
  # with set: those in the set, in output_ids' order
  res <- tfl_combine_rtf(s$dir, s$rtf, set = "Topline", output_file = out, overwrite = TRUE,
                         output_ids = c("T-14-3-1", "T-14-1-1", "T-14-2-1"))
  expect_identical(res$included$output_id, c("T-14-3-1", "T-14-2-1"))
  # an id not of the study, and one with no RTF: errors that name them
  expect_error(tfl_combine_rtf(s$dir, s$rtf, output_file = out, overwrite = TRUE,
                               output_ids = c("T-14-1-1", "T-99", "T-98")),
               "not reports of the study: T-99, T-98")
  unlink(file.path(s$rtf, "T-14-2-1.rtf"))
  expect_error(tfl_combine_rtf(s$dir, s$rtf, output_file = out, overwrite = TRUE,
                               output_ids = c("T-14-1-1", "T-14-2-1")),
               "with no RTF in `rtf_dir`: T-14-2-1")
})

test_that("tfl_combine_rtf(): cover, toc = FALSE and book_page reach the RTF (#1365)", {
  s <- crt_study()
  crt_rtf(s$rtf, c("T-14-1-1", "T-14-2-1"))
  out <- file.path(s$root, "book.rtf")
  suppressMessages(tfl_combine_rtf(
    s$dir, s$rtf, output_file = out,
    cover = list(title = "Study CRT-1 Fictional Book", subtitle = "Topline",
                 date = "2027-01-08", version = "Draft 1"),
    toc_title = "Contents of the Fictional Book", book_page = "Book page {AUTO_PAGE}"))
  txt <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_match(txt, "Study CRT-1 Fictional Book", fixed = TRUE)
  expect_match(txt, "Draft 1", fixed = TRUE)
  expect_match(txt, "Contents of the Fictional Book", fixed = TRUE)
  expect_match(txt, "Book page \\chpgn", fixed = TRUE)
  expect_false(grepl("rtfreporterbookpage", txt, fixed = TRUE))
  # (by default the book's "Page x of y" fills the slot; NULL leaves it empty)
  suppressMessages(tfl_combine_rtf(s$dir, s$rtf, output_file = out, overwrite = TRUE))
  txt <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_match(txt, "Page \\chpgn  of {\\field{\\*\\fldinst NUMPAGES}", fixed = TRUE)
  expect_false(grepl("rtfreporterbookpage", txt, fixed = TRUE))
  suppressMessages(tfl_combine_rtf(s$dir, s$rtf, output_file = out, overwrite = TRUE,
                                   book_page = NULL))
  txt <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_match(txt, "rtfreporterbookpage", fixed = TRUE)
  expect_false(grepl("Page \\chpgn", txt, fixed = TRUE))
  # no TOC: neither its title nor its lines
  suppressMessages(tfl_combine_rtf(s$dir, s$rtf, output_file = out, overwrite = TRUE,
                                   toc = FALSE))
  txt <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_false(grepl("Table of Contents", txt, fixed = TRUE))
  expect_false(grepl("Table 14.2.1 Disposition", txt, fixed = TRUE))
  expect_error(tfl_combine_rtf(s$dir, s$rtf, output_file = out, overwrite = TRUE, toc = NA),
               "`toc` is TRUE or FALSE")
  expect_error(tfl_combine_rtf(s$dir, s$rtf, output_file = out, overwrite = TRUE,
                               cover = list(heading = "X")), "`cover` is NULL or a list")
})

test_that("tfl_combine_rtf(): no output_file lists every report, writes nothing (#1365)", {
  s <- crt_study()
  crt_rtf(s$rtf, "T-14-1-1")
  before <- list.files(s$root, recursive = TRUE)
  res <- tfl_combine_rtf(s$dir, s$rtf, set = "Topline", output_ids = "T-14-3-1")
  expect_identical(list.files(s$root, recursive = TRUE), before)
  expect_null(res$file)
  expect_identical(names(res$rows), c("output_id", "number", "title", "toc", "rtf", "in_set"))
  expect_identical(res$rows$output_id, c("T-14-1-1", "T-14-2-1", "T-14-3-1"))
  expect_identical(res$rows$in_set, c(FALSE, TRUE, TRUE))
  expect_identical(!is.na(res$rows$rtf), c(TRUE, FALSE, FALSE))
  expect_identical(res$rows$toc[1], "Table 14.1.1 Demographics (Safety Population)")
  expect_error(tfl_combine_rtf(s$dir, s$rtf, output_ids = "T-99"), "T-99")
})

test_that(".combine_order(): numbers' digits as numbers, then plain strings, no number by id (5-7-2)", {
  number <- c("Table 14.1.10", "Table 14.1.2", "Listing 16.2.1", "Figure 14.2.1",
              NA, "Table 14.1.1", "")
  id <- c("T-10", "T-2", "L-1", "F-1", "A-1", "T-1", "Z-1")
  o <- tflspec:::.combine_order(number, id)
  expect_identical(id[o], c("A-1", "F-1", "L-1", "T-1", "T-2", "T-10", "Z-1"))
  expect_identical(tflspec:::.combine_order(c("Table 2", "Table 02", "Table 10"), c("b", "a", "c")),
                   c(2L, 1L, 3L))
})

test_that("tfl_combine_rtf(): book_page goes to assemble_rtf() only when a file has its slot (5-7-6)", {
  s <- crt_study()
  crt_rtf(s$rtf, c("T-14-1-1", "T-14-2-1"), slot = FALSE)
  got <- list()
  local_mocked_bindings(assemble_rtf = function(input_files, output_file, ..., book_page = NULL) {
    got[[length(got) + 1L]] <<- list(book_page = book_page)
    invisible(output_file)
  }, .package = "rtfreporter")
  out <- file.path(s$root, "b.rtf")
  suppressMessages(tfl_combine_rtf(s$dir, s$rtf, output_file = out))
  expect_null(got[[1L]]$book_page)
  crt_rtf(s$rtf, "T-14-2-1", slot = TRUE)
  suppressMessages(tfl_combine_rtf(s$dir, s$rtf, output_file = out, overwrite = TRUE))
  expect_identical(got[[2L]]$book_page, "Page {AUTO_PAGE} of {AUTO_TOTAL_PAGES}")
  expect_true(tflspec:::.rtf_has_book_page_slot(file.path(s$rtf, "T-14-2-1.rtf")))
  expect_false(tflspec:::.rtf_has_book_page_slot(file.path(s$rtf, "T-14-1-1.rtf")))
})

# (tflspec#1368: the titles read from the page and tokens, the report's
# content not folded -- the same as the full resolve gives)
crt_light_same <- function(dir) {
  s <- tfl_read_study_spec(dir)
  rtf <- withr::local_tempdir()
  light <- suppressMessages(tfl_combine_rtf(s, rtf))$rows
  full <- with_mocked_bindings(suppressMessages(tfl_combine_rtf(s, rtf))$rows,
                               .report_light = function(...) NULL)
  expect_identical(light, full, label = paste("the light rows of", basename(dir)))
  # (tfl_report_printed_titles(), both forms, every report)
  titles <- function(fill) lapply(light$output_id, function(id) {
    suppressMessages(suppressWarnings(tfl_report_printed_titles(s, id, fill = fill)))
  })
  for (fill in c(TRUE, FALSE)) {
    full_t <- with_mocked_bindings(titles(fill), .report_light = function(...) NULL)
    expect_identical(titles(fill), full_t,
                     label = paste0("the light titles (fill = ", fill, ") of ", basename(dir)))
  }
  invisible(light)
}

# the reports the combine's listing resolves in full
crt_resolved <- function(dir) {
  ids <- character()
  resolve <- asNamespace("tflspec")$tfl_resolve_output
  local_mocked_bindings(tfl_resolve_output = function(output, ...) {
    ids <<- c(ids, output$id)
    resolve(output, ...)
  })
  suppressMessages(tfl_combine_rtf(dir, dir))
  unique(ids)
}

test_that("tfl_combine_rtf(): the light titles equal the resolved ones, every test study (#1368)", {
  s <- crt_study()
  crt_light_same(s$dir)
  fx <- test_path("fixtures", "programs-family", "study")
  for (st in c("sample", "sample-company")) {
    d <- file.path(withr::local_tempdir(), st)
    dir.create(d)
    file.copy(list.files(file.path(fx, st), full.names = TRUE, all.files = TRUE, no.. = TRUE), d,
              recursive = TRUE)
    rows <- crt_light_same(d)
    expect_gt(nrow(rows), 10L)
  }
  # (every shipped template's report, its arguments given: none needs the
  # whole resolve, an `{argument}` in a footnote or a figure's size included)
  d <- ep_study(withr::local_tempdir())
  crt_light_same(d)
  expect_identical(crt_resolved(d), character())
})

test_that("tfl_combine_rtf(): where the titles may depend on more than the set argument, the report is resolved (#1368)", {
  d <- as_study(withr::local_tempdir())
  unlink(list.files(file.path(d, "spec", "outputs"), full.names = TRUE))
  tpl <- file.path(d, "spec", "series", "tflspec_v1", "templates")
  copy <- function(name, ..., from = "t_summary") {
    writeLines(c("spec_version: 3", paste("name:", name), paste("label:", name), paste("extends:", from), ...),
               file.path(tpl, paste0(name, ".yml")))
  }
  other <- "  - {id: other, from: ADSL, population: ITT"
  copy("t_when", "data:", paste0(other, ", when: \"{total}\"}"))
  copy("t_two", "data:", paste0(other, "}"))
  copy("t_arg", "page:", "  titles:", "    '1': {center: \"By {by}\"}")
  copy("t_foot", "page:", "  footnotes:", "    '1': {left: \"By {by}\"}")
  copy("l_paged", "page:", "  titles:", "    '1': {center: \"Class {AEBODSYS}\"}", from = "l_records")
  f <- file.path(d, "spec", "series", "tflspec_v1", "options.yml")
  writeLines(sub("^tokens: [{]", "tokens: {AEBODSYS: the default, ", readLines(f)), f)
  put <- function(id, template, more = character(), after = character()) {
    writeLines(c(paste0("id: ", id), paste0("label: ", id), "kind: table", "template:",
                 paste0("  name: tflspec_v1/", template), "  population: SAF", "  by: [TRT01A]",
                 "  continuous: [AGE]", more, after), file.path(d, "spec", "outputs", paste0(id, ".yml")))
  }
  put("A-when", "t_when", "  total: true")
  put("B-when", "t_when", "  total: false")
  put("C-two", "t_two")
  put("D-arg", "t_arg")
  put("E-foot", "t_foot")
  list_of <- function(id, more = character()) {
    writeLines(c(paste0("id: ", id), paste0("label: ", id), "kind: listing", "template:",
                 "  name: tflspec_v1/l_paged", "  population: SAF", "  from: ADAE", "  columns:",
                 "    - {vars: [USUBJID], label: Subject}", more),
               file.path(d, "spec", "outputs", paste0(id, ".yml")))
  }
  list_of("F-paged", c("content:", "  - plan_paginate_rows: {page_by: AEBODSYS}", "    id: paginate"))
  list_of("G-default")
  put("H-row", "t_summary", after = c("data:", "  - {id: other, from: ADSL, population: ITT}"))
  put("I-none", "t_summary", "  total: ~")
  rows <- crt_light_same(d)
  expect_identical(crt_resolved(d), c("A-when", "B-when", "C-two", "D-arg", "F-paged", "H-row"))
  title <- stats::setNames(rows$title, rows$output_id)
  expect_match(title[["F-paged"]], "Class {AEBODSYS}", fixed = TRUE)
  expect_match(title[["G-default"]], "Class the default", fixed = TRUE)
  expect_match(title[["I-none"]], "(Safety", fixed = TRUE)
})

test_that("tfl_combine_rtf(): listing resolves no report (#1368, CONTRIBUTING Performance)", {
  s <- crt_study()
  crt_rtf(s$rtf, c("T-14-1-1", "T-14-2-1", "T-14-3-1"))
  n <- 0L
  resolve <- asNamespace("tflspec")$tfl_resolve_output
  local_mocked_bindings(tfl_resolve_output = function(...) {
    n <<- n + 1L
    resolve(...)
  })
  res <- tfl_combine_rtf(s$dir, s$rtf)
  expect_identical(nrow(res$rows), 3L)
  # (tfl_report_printed_titles(), K05's: none either)
  expect_identical(tfl_report_printed_titles(s$dir, "T-14-1-1"),
                   c("Table 14.1.1", "Demographics", "(Safety Population)"))
  expect_identical(tfl_report_printed_titles(s$dir, "T-14-1-1", fill = FALSE),
                   c("Table 14.1.1", "Demographics", "Safety Population"))
  expect_identical(n, 0L)
})

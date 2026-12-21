# tfl_combine_rows(): the SPEC's part of combining a study's report RTFs
# (tflplanner spec 5-7): the reports in the combined file's order, their
# TOC lines and RTF file names.  A fictional study of three reports,
# made-up titles only.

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
  list(dir = d, root = root)
}

test_that("tfl_combine_rows(): every report in the numbers' order, its TOC line and file, the set (#1360, #1365)", {
  s <- crt_study()
  rows <- tfl_combine_rows(s$dir, set = "Topline")
  expect_identical(names(rows), c("output_id", "number", "title", "toc", "file", "in_set"))
  expect_identical(rows$output_id, c("T-14-1-1", "T-14-2-1", "T-14-3-1"))
  expect_identical(rows$in_set, c(FALSE, TRUE, TRUE))
  expect_identical(rows$file, c("T-14-1-1.rtf", "T-14-2-1.rtf", "T-14-3-1.rtf"))
  expect_identical(rows$toc, c("Table 14.1.1 Demographics (Safety Population)",
                               "Table 14.2.1 Disposition All Randomized Subjects",
                               "Table 14.3.1 Adverse Events"))
  expect_identical(tfl_combine_rows(tfl_read_study_spec(s$dir)), {
    rows$in_set <- TRUE
    rows
  })
  expect_error(tfl_combine_rows(s$dir, set = "Final"), "no report of the study is in set Final")
  expect_error(tfl_combine_rows(s$dir, set = c("a", "b")), "single string")
  expect_error(tfl_combine_rows(list()), "tfl_read_study_spec")
})

test_that("tfl_combine_rows(): the reports read once, none resolved (#1368, CONTRIBUTING Performance)", {
  s <- crt_study()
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
  expect_identical(nrow(tfl_combine_rows(s$dir)), 3L)
  expect_identical(n$read, 1L)
  # (tfl_report_printed_titles(), K05's: none resolved either)
  expect_identical(tfl_report_printed_titles(s$dir, "T-14-1-1"),
                   c("Table 14.1.1", "Demographics", "(Safety Population)"))
  expect_identical(tfl_report_printed_titles(s$dir, "T-14-1-1", fill = FALSE),
                   c("Table 14.1.1", "Demographics", "Safety Population"))
  expect_identical(n$resolve, 0L)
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

# (tflspec#1368: the titles read from the page and tokens, the report's
# content not folded -- the same as the full resolve gives)
crt_light_same <- function(dir) {
  s <- tfl_read_study_spec(dir)
  light <- suppressMessages(tfl_combine_rows(s))
  full <- with_mocked_bindings(suppressMessages(tfl_combine_rows(s)),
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

test_that("tfl_combine_rows(): the light titles equal the resolved ones, every test study (#1368)", {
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
  # (every series template's report: a template whose page depends on its
  # arguments is resolved, the rest read light)
  crt_light_same(ep_study(withr::local_tempdir()))
})

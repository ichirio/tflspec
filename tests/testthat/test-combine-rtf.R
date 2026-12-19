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

crt_rtf <- function(dir, ids) {
  for (id in ids) {
    doc <- rtfreporter::rtf_titles(
      rtfreporter::rtf_tables(rtfreporter::rtf_document(),
                              data.frame(Parameter = "Age", Value = "51.0")),
      list(c(id, "Fictional")))
    rtfreporter::generate_rtfreport(doc, file.path(dir, paste0(id, ".rtf")), overwrite = TRUE)
  }
}

test_that("tfl_combine_rtf(): the TOC's order and lines, the missing one listed (#1360)", {
  s <- crt_study()
  crt_rtf(s$rtf, c("T-14-1-1", "T-14-2-1"))
  out <- file.path(s$root, "combined.rtf")
  expect_message(res <- tfl_combine_rtf(s$dir, s$rtf, output_file = out),
                 "1 report\\(s\\) with no RTF left out: T-14-3-1")
  expect_identical(res$file, out)
  expect_identical(res$included$output_id, c("T-14-2-1", "T-14-1-1"))
  expect_identical(res$included$toc,
                   c("Table 14.2.1 Disposition All Randomized Subjects",
                     "Table 14.1.1 Demographics (Safety Population)"))
  expect_identical(res$missing,
                   data.frame(output_id = "T-14-3-1", number = "Table 14.3.1",
                              title = "Adverse Events", stringsAsFactors = FALSE))
  expect_true(file.exists(out))
  txt <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_match(txt, "Table 14.2.1 Disposition All Randomized Subjects", fixed = TRUE)
  expect_match(txt, "Table 14.1.1 Demographics (Safety Population)", fixed = TRUE)
  expect_true(regexpr("Table 14.2.1 Disposition", txt, fixed = TRUE) <
                regexpr("Table 14.1.1 Demographics", txt, fixed = TRUE))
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
                                "no RTF left out: T-14-3-1"), "copied as it is")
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
  expect_identical(n$resolve, 3L)
})

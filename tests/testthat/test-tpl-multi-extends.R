# Several `extends:` (canon 12-07), the prototype in tflspec_v1:
# standard_summary is tflspec_summary's definition on two parents,
# standard_letter (the page, its paper written out) and
# standard_table_style (the table's cards).  A report on it gives what a
# report on tflspec_summary gives; the only difference is the page's
# settings standard_letter writes out (rtfreporter's defaults), and the
# label of the cards' source in the content code's comments.  The study is
# the fictional sample study's data (as_study()).

test_that("standard_summary's chain: its two parents, then itself; tflspec_summary's as before", {
  d <- tflspec:::.tpl_def("tflspec_v1/standard_summary")
  expect_identical(attr(d, "chain"), c("standard_letter", "standard_table_style", "standard_summary"))
  expect_identical(attr(d, "style"), "standard_table_style")
  expect_identical(attr(tflspec:::.tpl_def("tflspec_v1/tflspec_summary"), "chain"),
                   c("standard", "standard_table", "tflspec_summary"))
  a <- tfl_arg_defs(template = "tflspec_v1/tflspec_summary")
  b <- tfl_arg_defs(template = "tflspec_v1/standard_summary")
  expect_identical(b, a)
})

test_that("a report on standard_summary makes tflspec_summary's code and RTF", {
  skip_on_cran()
  skip_if_not_installed("haven")
  root <- withr::local_tempdir("multiext")
  d <- as_study(root)
  unlink(list.files(file.path(d, "spec", "outputs"), full.names = TRUE))
  for (t in c("tflspec_summary", "standard_summary")) {
    writeLines(c(paste0("id: X-", t), "label: Demographics", "kind: table", "template:",
                 paste0("  name: tflspec_v1/", t), "  by: [TRT01A]", "  continuous: [AGE]",
                 "  categorical: [SEX]"),
               file.path(d, "spec", "outputs", paste0("X-", t, ".yml")))
  }
  st <- tfl_read_study_spec(d)
  outs <- tfl_read_outputs(d)
  code <- function(t) {
    o <- outs[[paste0("X-", t)]]
    r <- suppressMessages(tfl_resolve_output(o, st))
    x <- list(content = suppressMessages(tfl_content_code(r, study = st)),
              report = suppressMessages(tfl_report_code(o, study = st)),
              ard = suppressMessages(tfl_ard_code(st, output_id = o$id, save = FALSE)))
    # (the lines' names say each card's source: compared in the text)
    lapply(x, function(v) unname(unlist(strsplit(gsub(t, "@", v, fixed = TRUE), "\n", fixed = TRUE))))
  }
  a <- code("tflspec_summary")
  b <- code("standard_summary")
  expect_identical(b$ard, a$ard)
  # (the cards' source: tflspec_summary's style is the series' standard_table)
  expect_identical(gsub("# (study style: standard_table_style)", "# (study default)", b$content,
                        fixed = TRUE), a$content)
  # the report: standard_letter's paper and font, written out, are the only lines added
  extra <- c("  page = list(", "    paper_size = \"letter\",", "    orientation = \"landscape\",",
             "    margin_top_in = 0.75,", "    margin_bottom_in = 0.75,", "    margin_left_in = 0.75,",
             "    margin_right_in = 0.75", "  ),",
             "  style = rtf_style(font = \"Courier New\", font_size_half_points = 18),")
  at <- match(extra[[1L]], b$report)
  expect_identical(b$report[at - 1L + seq_along(extra)], extra)
  expect_identical(b$report[-(at - 1L + seq_along(extra))], a$report)
  # the RTF: the same file (rtfreporter's defaults written out change nothing)
  skip_if_not_installed("rtfreporter")
  ard <- suppressMessages(tfl_build_ard(st, dir = d, save = FALSE))
  rtf <- function(t) {
    id <- paste0("X-", t)
    o <- tfl_resolve_output(outs[[id]], st)
    plan <- suppressMessages(tfl_content_run(o, ard[ard$output_id == id, ]))
    out <- file.path(root, paste0(id, ".rtf"))
    suppressMessages(rtfreporter::generate_rtfreport(tfl_report(o, content = plan, study = st), out,
                                                     overwrite = TRUE))
    txt <- gsub(t, "@", readLines(out, warn = FALSE), fixed = TRUE)
    # (the time it was written)
    gsub("Generated on: [^}\\]*|\\(creatim|revtim)[^}]*", "", txt)
  }
  expect_identical(rtf("standard_summary"), rtf("tflspec_summary"))
})

# Basic normal-path tests of chapters 7 and 8 requirements (functional spec,
# tfl_dev spec/tflspec/07-ard.md and 08-rtf.md), named by their IDs.  One
# check of each requirement only; the edges and errors come after the spec
# settles.  The requirements an older test already asserts are mapped to it
# in inst/validation/traceability_matrix.csv.  Fictional data only.

# a categorical ARD definition on the sample ADSL, in a study folder of RDS files
rbh_case <- function(env = parent.frame(), variables = "SEX") {
  skip_if_not_installed("cards")
  dir <- exact_dir(exact_data())
  withr::defer(unlink(dir, recursive = TRUE), envir = env)
  sp <- exact_spec(list(method = "categorical", population_id = "SAF", by = "TRTA",
                        variables = variables))
  list(dir = dir, spec = sp)
}

# a small study (30 subjects of the sample ADSL) with one table report T-1
rbh_study <- function(env = parent.frame()) {
  skip_if_not_installed("haven")
  d <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(d, "adam"))
  haven::write_xpt(tflspec:::.ai_chr(tflspec::adsl)[seq_len(30L), ], file.path(d, "adam", "adsl.xpt"))
  invisible(.test_study_init(d, adam = "adam", study_id = "RBH"))
  copy_series_templates(d, series = "tflspec_v1")
  o <- tfl_set_report_set(spec_output(
    "table", "T-1", label = "Sex",
    ard = list(
      analysis_data = list(list(id = "adsl_sub", from = "ADSL", population = "SAF")),
      analyses = list(list(id = "SEX", method = "categorical", data = "adsl_sub", by = "TRT01A",
                           variables = "SEX"))),
    content = list(tfl_item("table_plan", list(cols = "TRT01A", rows = list(group = "variable"))),
                   tfl_item("plan_cells", list(default = "{n:.0f} ({p:.1f%})", na = "-")))), "SAF")
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-1.yml"))
  d
}

# ---- 7-1 making the ARD

test_that("SR0476 tfl_build_ard() makes the study's ARD from the ARD definition", {
  x <- rbh_case()
  ard <- suppressMessages(tfl_build_ard(x$spec, dir = x$dir, save = FALSE))
  expect_s3_class(ard, "card")
  expect_identical(unique(ard$output_id), "T")
  expect_identical(unique(ard$analysis_id), "A")
  expect_true(all(c("n", "p") %in% ard$stat_name))
  # the counts are the sample's own
  n <- unlist(ard$stat[ard$variable == "SEX" & ard$stat_name == "n"])
  adsl <- exact_data()$ADSL
  expect_identical(sum(n), sum(adsl$SAFFL == "Y"))
})

test_that("SR0477 tfl_ard_spec_hash() gives the same value for the same definition, another for another", {
  x <- rbh_case()
  h <- tfl_ard_spec_hash(x$spec, "T", dir = x$dir)
  expect_match(h, "^[0-9a-f]{32}$")
  expect_identical(tfl_ard_spec_hash(x$spec, "T", dir = x$dir), h)
  # the same definition made again (another object) has the same value
  again <- exact_spec(list(method = "categorical", population_id = "SAF", by = "TRTA",
                           variables = "SEX"))
  expect_identical(tfl_ard_spec_hash(again, "T", dir = x$dir), h)
  other <- exact_spec(list(method = "categorical", population_id = "SAF", by = "TRTA",
                           variables = "RACE"))
  expect_false(identical(tfl_ard_spec_hash(other, "T", dir = x$dir), h))
})

# ---- 7-3 the ARD from an ARS

# ---- 8-1 making the report

test_that("SR0489 tfl_run_output() makes the RTF of a report from the report's SPEC", {
  d <- rbh_study()
  f <- suppressWarnings(tfl_run_output("T-1", dir = d))
  expect_true(file.exists(f))
  expect_match(basename(f), "^T-1[.]rtf$")
  txt <- paste(readLines(f, warn = FALSE), collapse = "\n")
  expect_match(txt, "^[{][\\\\]rtf")
  arm <- as.character(tflspec::adsl$TRT01A[1L])
  expect_true(grepl(arm, txt, fixed = TRUE))
})

test_that("SR0490 tfl_run_output() reads the report, makes the ARD, runs the content, then writes the RTF", {
  d <- rbh_study()
  calls <- character()
  spy <- function(name, orig) {
    force(name)
    force(orig)
    function(...) {
      calls <<- c(calls, name)
      orig(...)
    }
  }
  ns <- asNamespace("tflspec")
  testthat::local_mocked_bindings(
    tfl_read_outputs = spy("read", get("tfl_read_outputs", ns)),
    tfl_build_ard = spy("ard", get("tfl_build_ard", ns)),
    tfl_content_run = spy("content", get("tfl_content_run", ns)),
    .output_write_rtf = spy("rtf", get(".output_write_rtf", ns)),
    .package = "tflspec")
  suppressWarnings(tfl_run_output("T-1", dir = d))
  expect_identical(unique(calls), c("read", "ard", "content", "rtf"))
})

test_that("SR0492 tfl_report() makes the RTF document of a report from its definition", {
  sp <- tfl_table_spec(study = c(output_path = "out", program_dir = "C:\\tfl"),
                       header = data.frame(output_id = "T1", line = 1, left = "SPONSOR"),
                       titles = data.frame(output_id = "T1", line = 1, center = "Table 1"))
  sp <- suppressMessages(tflspec:::.ard_spec_scope(sp, "T1"))
  doc <- tfl_report(sp, content = as_rtftables(data.frame(A = "a", B = "b")))
  expect_s3_class(doc, "rtf_document")
  f <- withr::local_tempfile(fileext = ".rtf")
  generate_rtfreport(doc, f, overwrite = TRUE)
  txt <- paste(readLines(f, warn = FALSE), collapse = "\n")
  expect_match(txt, "Table 1", fixed = TRUE)
  expect_match(txt, "SPONSOR", fixed = TRUE)
})

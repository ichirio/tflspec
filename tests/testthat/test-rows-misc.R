# Rows of the chapters 1, 4, 5, 7, 8, 9 that no test named: one basic check
# each.  Fictional data only.

test_that("SR0147 a figure-only key in a table report stops the read", {
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("id: T-2", "kind: table", "label: x", "figure:", "  fn: km_curves"), f)
  expect_error(tfl_read_output(f), "a key it does not take", fixed = TRUE)
})

test_that("SR0015 a study file of a newer spec_version than tflspec reads is an error that asks for a newer tflspec", {
  d <- withr::local_tempdir()
  dir.create(file.path(d, "spec", "outputs"), recursive = TRUE)
  writeLines(c("spec_version: 99", "study_id: STUDY-V"), file.path(d, "study.yml"))
  expect_error(tfl_read_study_spec(d), "is of spec_version 99", fixed = TRUE)
  expect_error(tfl_read_study_spec(d), "Update tflspec", fixed = TRUE)
})

test_that("SR0308 tfl_styles() lists the series' styles: name, series, extends, page_keys", {
  st <- series_study()
  s <- tfl_styles(st)
  expect_named(s, c("name", "series", "extends", "page_keys"))
  expect_setequal(s$name, c("page_small", "page_standard", "style_figure", "style_table"))
  expect_true(all(s$series == "tflspec_v1"))
})

test_that("SR1330 tfl_report_path() makes a report's file name from its pattern: the study's, with the report's fields", {
  mk <- function(settings) {
    st <- list(study = list(settings = settings),
               toc = list(outputs = list(list(id = "t.15.1.5.1", shell_code = "151_t_dem_sub_01"))))
    class(st) <- "tfl_study_spec"
    st
  }
  st <- mk(list(file = "[m{part_no}_]{shell_code}.rtf", output_path = "output/tfl"))
  expect_identical(tfl_report_path(spec_output("table", "t.15.1.5.1.a"), study = st),
                   file.path("output/tfl", "m1_151_t_dem_sub_01.rtf"))
  expect_identical(tfl_report_path(spec_output("table", "t.15.1.5.1"), study = st),
                   file.path("output/tfl", "151_t_dem_sub_01.rtf"))
  # no pattern: the id
  expect_identical(basename(tfl_report_path(spec_output("table", "T-1"), study = mk(list()))), "T-1.rtf")
})

test_that("SR0484 save_ard() stops when the report's ARD file cannot be replaced", {
  e <- new.env()
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = e)
  withr::local_dir(withr::local_tempdir())
  ard <- data.frame(output_id = "T-9", analysis_id = "A", stat_name = "n", stat = 1)
  # (a folder where the file should go: the rename fails)
  dir.create("output/ard/report/T-9.rds/x", recursive = TRUE)
  expect_error(suppressWarnings(utils::capture.output(e$save_ard(ard, "T-9"))), "could not be written", fixed = TRUE)
})

# the shipped page style, its footer line replaced by `line`, as the study's copy
rm_page <- function(line) {
  pg <- .series_read_yaml(file.path(tfl_series_dir("tflspec_v1"), "templates", "page_standard.yml"))$page
  pg$footer$last <- list(list(left = line))
  pg
}

rm_footer <- function(st, style) {
  o <- spec_output("table", "T-1", template = list(name = paste0("tflspec_v1/", style)))
  unlist(tfl_resolve_output(o, st)$page$footer)
}

test_that("SR0692 a study's difference (a Source line) is written in the copied page style and reaches the reports", {
  st <- series_study(page = rm_page("Source: SAMPLE-01 data"))
  expect_true(any(grepl("Source: SAMPLE-01 data", rm_footer(st, "page_standard"), fixed = TRUE)))
})

test_that("SR0699 page_small does not inherit page_standard: a study's line is in its copy of page_small too", {
  st <- series_study(page = rm_page("Source: SAMPLE-01 data"))
  expect_null(.series_read_yaml(file.path(tfl_series_dir("tflspec_v1"), "templates", "page_small.yml"))$extends)
  expect_false(any(grepl("Source: SAMPLE-01 data", rm_footer(st, "page_small"), fixed = TRUE)))
  set_series_page(st$dir, rm_page("Source: SAMPLE-01 data"), template = "page_small")
  expect_true(any(grepl("Source: SAMPLE-01 data", rm_footer(tfl_read_study_spec(st$dir), "page_small"), fixed = TRUE)))
})

test_that("SR0693 the setup's header and footer lines come from the copied page_standard", {
  st <- series_study(page = rm_page("Source: SAMPLE-01 data"))
  code <- paste(tfl_report_setup_code(st), collapse = "\n")
  expect_match(code, "Source: SAMPLE-01 data", fixed = TRUE)
  expect_match(code, "PROTOCOL: ", fixed = TRUE)
})

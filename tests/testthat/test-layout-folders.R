# SR0452 (6-2-5): the generated programs write and read their files in the
# folders of the study's layout -- `layout$ard` and `layout$tfl` as the
# program folders -- and the setup, the ARD programs and the report programs
# name the same ones.  A layout that changes every folder: the three kinds of
# program made, run, and the files found where the layout says; the default
# layout leaves every program as it was, byte for byte.

lf_layout <- function() {
  lay <- tfl_study_layout()
  lay[c("programs_ard", "programs_tfl", "ard", "tfl")] <- c("code/ard", "code/tfl", "out/ard", "out/tfl")
  lay
}

# a small study (the sample's subjects and adverse events) with one report
# made from a template; its settings name no `output_path` (the RTF goes to
# the layout's folder, SR1373)
lf_study <- function(root) {
  d <- file.path(root, "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adae")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)),
                     file.path(d, "adam", paste0(x, ".xpt")))
  }
  .test_study_init(d, adam = "adam", study_id = "LF-1")
  # (no `output_path` or `program_dir` in the settings: the layout's folders)
  y <- readLines(file.path(d, "study.yml"))
  writeLines(y[!grepl("^  (output_path|program_dir):", y)], file.path(d, "study.yml"))
  copy_series_templates(d, series = "tflspec_v1")
  writeLines(c("id: T-AE", "spec_version: 3", "kind: table", "label: TEAE", "template:",
               "  name: tflspec_v1/t_hierarchy", "  subject_from: ADSL", "  by: [TRT01A]",
               "  hierarchy: [AEDECOD]", "  total: false", "data: []", "content: []"),
             file.path(d, "spec", "outputs", "T-AE.yml"))
  d
}

lf_skip <- function() {
  skip_on_cran()
  for (p in c("cards", "dplyr", "haven", "rtfreporter")) skip_if_not_installed(p)
}

test_that("SR0452 the default layout leaves the study helpers' text as it is", {
  lines <- tfl_helpers_code()
  expect_identical(.helpers_in_layout(lines, tfl_study_layout()), lines)
  setup <- tfl_setup_program("study_helpers", date = as.Date("2026-01-01"), generator = "tflspec 0.0.0")
  at <- match(lines[1L], setup)
  expect_false(is.na(at))
  expect_identical(setup[at:(at + length(lines) - 1L)], lines)
  # a file name's folder is the layout's: the same program, the folders named
  lay <- lf_layout()
  other <- .helpers_in_layout(lines, lay)
  expect_false(identical(other, lines))
  expect_false(any(grepl("output/ard", other, fixed = TRUE)))
  expect_false(any(grepl("file.path(\"output\", \"ard\"", other, fixed = TRUE)))
  expect_false(any(grepl("file.path(\"programs\", \"ard\"", other, fixed = TRUE)))
  expect_true(any(grepl("file.path(\"out/ard\", \"report\"", other, fixed = TRUE)))
  expect_true(any(grepl("file.path(\"code/ard\",", other, fixed = TRUE)))
  # a folder whose name holds the default's words is put in once
  lay[["ard"]] <- "x/output/ard"
  other <- .helpers_in_layout(lines, lay)
  expect_true(any(grepl("file.path(\"x/output/ard\", \"report\"", other, fixed = TRUE)))
  expect_false(any(grepl("x/x/", other, fixed = TRUE)))
})

test_that("SR0452 a layout's folders are the places the code names, outside a study's context the default's", {
  expect_identical(.layout_dir("ard"), tfl_study_layout()[["ard"]])
  expect_identical(.report_ard_file("T 1"), "output/ard/report/T_1.rds")
  lay <- lf_layout()
  .with_code_context(
    {
      expect_identical(.layout_dir("tfl"), "out/tfl")
      expect_identical(.report_ard_file("T 1"), "out/ard/report/T_1.rds")
    },
    list(paths = .setup_path_vars(lay)))
})

test_that("SR0452 SR1373 the programs of a study with every folder changed run, and their files are where the layout says", {
  lf_skip()
  d <- lf_study(withr::local_tempdir())
  st <- tfl_read_study_spec(d)
  st$study$settings$output_path <- NULL
  st$study$settings$program_dir <- NULL
  lay <- lf_layout()
  sp <- .ard_spec_of_study(st)
  out <- tfl_read_outputs(d)[["T-AE"]]
  rep <- list(id = "T-AE", type = "table", program = "T-AE.R", file = "T-AE.rtf", output = out, spec_output = out)
  date <- as.Date("2026-01-01")
  put <- function(rel, code) {
    dir.create(file.path(d, dirname(rel)), recursive = TRUE, showWarnings = FALSE)
    writeLines(code, file.path(d, rel))
  }
  files <- .setup_paths(lay)
  for (f in names(.setup_file_names)) {
    put(files[[f]], tfl_setup_program(f, meta = list(study_id = "LF-1", title = "A study"), study = st,
                                      ard = sp$spec, layout = lay, date = date, attached = "dplyr"))
  }
  put("code/ard/T-AE.R", tfl_ard_program(sp$spec, "T-AE", layout = lay, date = date,
                                          codelists = sp$codelists, dir = d))
  put("code/tfl/T-AE.R", tfl_report_program(rep, study = st, layout = lay, date = date, attached = "dplyr"))
  # the three kinds of program name one folder for the ARD and one for the RTF
  prog <- paste(readLines(file.path(d, "code/tfl/T-AE.R")), collapse = "\n")
  expect_match(prog, "file = \"out/tfl/T-AE.rtf\"", fixed = TRUE)
  expect_match(prog, "readRDS(file.path(path_ard, \"report/T-AE.rds\"))", fixed = TRUE)
  expect_no_match(prog, "output/", fixed = TRUE)
  ard <- paste(readLines(file.path(d, "code/ard/T-AE.R")), collapse = "\n")
  expect_match(ard, "Output     : T-AE -> out/ard/report/T-AE.rds", fixed = TRUE)
  expect_no_match(ard, "output/", fixed = TRUE)
  # run them, from the study folder, by child Rs
  rscript <- file.path(R.home("bin"), "Rscript")
  withr::local_envvar(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
  withr::local_dir(d)
  run <- function(p) {
    o <- suppressWarnings(system2(rscript, c("--no-environ", p), stdout = TRUE, stderr = TRUE))
    st <- attr(o, "status")
    expect_true(is.null(st) || identical(st, 0L), info = paste(c(p, utils::tail(o, 8)), collapse = "\n"))
  }
  run("code/ard/T-AE.R")
  expect_true(file.exists("out/ard/report/T-AE.rds"))
  expect_true(file.exists("out/ard/report/T-AE.csv"))
  run("code/tfl/T-AE.R")
  expect_true(file.exists("out/tfl/T-AE.rtf"))
  expect_true(file.exists("out/tfl/report_status.csv"))
  # and none in the default folders
  expect_false(dir.exists("output"))
  expect_false(dir.exists("programs"))
})

test_that("SR0452 the session's runners follow a layout they are given: the RTF and the ARD a figure reads", {
  lf_skip()
  d <- lf_study(withr::local_tempdir())
  lay <- lf_layout()
  st <- tfl_read_study_spec(d)
  out <- tfl_read_outputs(d)[["T-AE"]]
  # (a study that names no output_path: the layout's `tfl`, the default's when no layout is given)
  expect_identical(tfl_report_path(out, study = st), "output/tfl/T-AE.rtf")
  expect_identical(tfl_report_path(out, study = st, layout = lay), "out/tfl/T-AE.rtf")
  expect_identical(.layout_dir("tfl"), "output/tfl")
  # a study's own output_path wins over the layout
  st$study$settings$output_path <- "rtf"
  expect_identical(tfl_report_path(out, study = st, layout = lay), "rtf/T-AE.rtf")
  # run: the file is where the layout says, nothing in the default folder
  f <- suppressWarnings(suppressMessages(tfl_run_output("T-AE", dir = d, layout = lay)))
  expect_true(file.exists(file.path(d, "out", "tfl", "T-AE.rtf")))
  expect_false(dir.exists(file.path(d, "output")))
  expect_identical(basename(f), "T-AE.rtf")
  # (the option as it was after the call)
  expect_identical(.layout_dir("tfl"), "output/tfl")
  expect_error(tfl_run_output("T-AE", dir = d, layout = c(adam = "x")), "layout")
})

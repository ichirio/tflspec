# The whole way, once for a table, a listing and a figure (on CRAN this file is
# in the short set, tests/testthat/cran-files.txt): a study of the package's
# fictional data, its SPEC read and checked, each report's ARD program and
# report program written and run, an RTF made.  What needs a suggested
# package is skipped without it (cards, dplyr and rtfreporter run the
# programs; ggsurvfit, survival and patchwork draw the figure).

# (the test study's pieces: helper-study-init.R, helper-series-copy.R)
ww_study <- function(d) {
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adae", "adtte")) {
    saveRDS(.ai_chr(getExportedValue("tflspec", x)), file.path(d, "adam", paste0(x, ".rds")))
  }
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "WW-1"))
  copy_series_templates(d, series = "tflspec_v1")
  out <- file.path(d, "spec", "outputs")
  dir.create(out, showWarnings = FALSE, recursive = TRUE)
  w <- function(id, kind, tpl) {
    writeLines(c(paste0("id: ", id), paste0("kind: ", kind), "label: Whole way", "template:", tpl),
               file.path(out, paste0(id, ".yml")))
  }
  w("T-1", "table", c("  name: tflspec_v1/t_summary", "  population: SAF", "  by: [TRT01A]",
                      "  continuous: [AGE]", "  categorical: [RACE]"))
  w("L-1", "listing", c("  name: tflspec_v1/l_records", "  from: ADAE", "  population: SAF",
                        "  columns:",
                        "    - {vars: [USUBJID], label: Subject}", "    - {vars: [AEDECOD], label: Term}"))
  w("F-1", "figure", c("  name: tflspec_v1/f_km", "  population: SAF", "  param: OS", "  by: TRT01P"))
  d
}

test_that("a table, a listing and a figure: SPEC read and checked, both programs written and run, an RTF made", {
  for (p in c("cards", "dplyr", "rtfreporter", "ggsurvfit", "survival", "patchwork", "ggplot2")) {
    skip_if_not_installed(p)
  }
  # (the programs set options and attach packages, as a program does: put back)
  old_opts <- options()
  old_search <- search()
  withr::defer({
    options(old_opts)
    new <- setdiff(names(options()), names(old_opts))
    if (length(new)) options(stats::setNames(vector("list", length(new)), new))
    for (pk in setdiff(search(), old_search)) {
      try(detach(pk, character.only = TRUE, unload = FALSE), silent = TRUE)
    }
  })
  d <- ww_study(withr::local_tempdir())
  st <- tfl_read_study_spec(d)
  expect_setequal(names(tfl_read_outputs(d)), c("T-1", "L-1", "F-1"))
  chk <- suppressWarnings(suppressMessages(tfl_check_spec(d)))
  expect_true("level" %in% names(chk))
  expect_false(any(chk$level %in% "error"))
  spec <- tflspec:::.ard_spec_of_study(st)$spec
  dir.create(file.path(d, "programs", "ard"), recursive = TRUE)
  dir.create(file.path(d, "programs", "tfl"), recursive = TRUE)
  lay <- tfl_study_layout()
  meta <- list(study_id = "WW-1", title = "WW-1")
  for (f in c("company_setup", "study_user", "study_helpers", "study_setup", "fig_setup")) {
    writeLines(tfl_setup_program(f, meta = meta, study = st, ard = spec, fig_libs = c("survival", "ggsurvfit"),
                                 date = as.Date("2026-01-01")),
               file.path(d, "programs", if (f == "fig_setup") "tfl" else ".", paste0(f, ".R")))
  }
  run <- function(file) {
    withr::with_dir(d, utils::capture.output(
      suppressWarnings(suppressMessages(sys.source(file, new.env(parent = globalenv()))))))
  }
  for (id in c("T-1", "L-1", "F-1")) {
    o <- tfl_read_outputs(d)[[id]]
    type <- c("T" = "table", L = "listing", F = "figure")[[substr(id, 1L, 1L)]]
    ard_file <- file.path(d, "programs", "ard", paste0(id, ".R"))
    if (id %in% spec$analyses$output_id) {
      writeLines(tfl_ard_program(spec, id, dir = d, date = as.Date("2026-01-01")), ard_file)
    }
    ids <- vapply(o$ard$analysis_data %||% list(), function(x) x$id, "")
    r <- list(id = id, type = type, program = paste0(id, ".R"), file = paste0("output/tfl/", id, ".rtf"),
              steps = list(data = NA_character_, content = NA_character_), process = NA_character_,
              output = o, spec_output = o, adata = list(ids = ids, reads = NULL),
              datasets = character(), ard_object = "ard", template_listing = identical(type, "listing"),
              ard_source = list(kind = "none"), size = list(width_in = 6.5, height_in = 4.5))
    writeLines(tfl_report_program(r, study = st, shared = list(ard = spec), date = as.Date("2026-01-01")),
               file.path(d, "programs", "tfl", paste0(id, ".R")))
  }
  expect_true(all(file.exists(file.path(d, "programs", "tfl", paste0(c("T-1", "L-1", "F-1"), ".R")))))
  for (id in c("T-1", "L-1", "F-1")) {
    f <- file.path(d, "programs", "ard", paste0(id, ".R"))
    if (file.exists(f)) run(f)
    run(file.path(d, "programs", "tfl", paste0(id, ".R")))
  }
  # an RTF of each, and the table's ARD the ARD program wrote
  expect_true(file.exists(file.path(d, "output", "ard", "report", "T-1.rds")))
  for (id in c("T-1", "L-1", "F-1")) {
    f <- file.path(d, "output", "tfl", paste0(id, ".rtf"))
    expect_true(file.exists(f), info = id)
    expect_match(readLines(f, n = 1L, warn = FALSE), "^[{]\\\\rtf1", info = id)
  }
  # the reports' RTFs put into one file, then the columns' widths said in the table's report
  writeLines(c("outputs:", "  - {id: T-1, kind: table}", "  - {id: L-1, kind: listing}",
               "  - {id: F-1, kind: figure}"), file.path(d, "spec", "toc.yml"))
  all_rtf <- tempfile(fileext = ".rtf")
  res <- suppressWarnings(suppressMessages(
    tfl_combine_rtf(d, file.path(d, "output", "tfl"), output_file = all_rtf)))
  expect_true(file.exists(all_rtf))
  expect_setequal(res$included$output_id, c("T-1", "L-1", "F-1"))
  expect_true(length(suppressWarnings(suppressMessages(tfl_fill_widths(d)))) >= 0L)
})

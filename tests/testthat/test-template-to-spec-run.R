# Every template, as a template report and as the code SPEC
# tfl_template_to_spec() writes from it, built to its RTF (a figure's PNG
# is in it) by a child R that has tflspec loaded but not attached: the two
# RTFs are the same.  The templates are the catalog's (.tpl_examples: a
# template added without an example fails test-template-company.R), so a
# new template is held to this too, and two series templates (a table on
# standard_table_style, a listing on small_listing).  (The study, the report and
# the child Rs: helper-template-run.R.)

test_that("every template: its RTF as a template report = as the code SPEC tfl_template_to_spec() writes", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("rtfreporter")
  skip_if_not_installed("cards")
  tsr_skip_without_child()
  d <- tsr_study(withr::local_tempdir())
  cat_names <- setdiff(names(tflspec:::.tpl_examples), tsr_without)
  reports <- lapply(stats::setNames(cat_names, cat_names), tsr_output)
  # (series templates: the style each folds on is the one its chain has)
  reports[["tflspec_v1/tflspec_summary"]] <- tfl_output(
    "X-ser-summary", "table", label = "series summary", template = list(
      name = "tflspec_v1/tflspec_summary",
      args = list(population = "SAF", by = "TRT01A", continuous = "AGE", categorical = "SEX")))
  reports[["tflspec_v1/tflspec_listing"]] <- tfl_output(
    "X-ser-listing", "listing", label = "series listing", template = list(
      name = "tflspec_v1/tflspec_listing",
      args = list(population = "SAF", from = "ADAE", columns = list(
        list(vars = "USUBJID", label = "Subject"), list(vars = "AEDECOD", label = "Term")))))
  names_ <- names(reports)
  ids <- vapply(reports, function(o) o$id, "")
  for (nm in names_) {
    tfl_write_output(reports[[nm]], file.path(d, "spec", "outputs", paste0(ids[[nm]], ".yml")))
  }
  # the child: each report built as it is (A), then written as its code SPEC
  # and built again (B); a build's error is recorded, never stops the loop
  w <- withr::local_tempdir()
  keep <- Sys.getenv("TSR_KEEP")
  script <- c(
    "# (a study's setup attaches rtfreporter, never tflspec)",
    "library(rtfreporter)",
    "d <- commandArgs(TRUE)[1]; part <- commandArgs(TRUE)[2]; sdir <- commandArgs(TRUE)[3]",
    "ids <- commandArgs(TRUE)[-(1:3)]",
    "res <- lapply(ids, function(id) {",
    "  f <- file.path(sdir, 'spec', 'outputs', paste0(id, '.yml'))",
    "  run <- function() tryCatch(tflspec::tfl_run_output(id, dir = sdir), error = function(e) e)",
    "  a <- run()",
    "  if (!inherits(a, 'error')) file.copy(a, file.path(d, paste0(id, '-A.rtf')), overwrite = TRUE)",
    "  b <- tryCatch({",
    "    st <- tflspec::tfl_read_study_spec(sdir)",
    "    tflspec::tfl_write_output(tflspec::tfl_template_to_spec(tflspec::tfl_read_output(f), st), f)",
    "    run()", "  }, error = function(e) e)",
    "  if (!inherits(b, 'error')) file.copy(b, file.path(d, paste0(id, '-B.rtf')), overwrite = TRUE)",
    "  msg <- function(x) if (inherits(x, 'error')) gsub('[\\r\\n]+', ' ', conditionMessage(x)) else ''",
    "  data.frame(id = id, a = msg(a), b = msg(b))",
    "})",
    "csv <- file.path(d, paste0('tsr-', part, '.csv'))",
    "write.csv(do.call(rbind, res), paste0(csv, '.tmp'), row.names = FALSE)",
    "file.rename(paste0(csv, '.tmp'), csv)")
  # (the reports are independent: a few children build them side by side,
  # each its own share, and leave the RTFs and its csv in `d`)
  got <- tsr_children(d, ids, script, w)
  expect_true(got$ok, info = paste(utils::tail(got$out, 20L), collapse = "\n"))
  r <- got$r
  # (the run's date and time, wherever a footer prints them, are not the report)
  rtf <- function(p) {
    x <- readLines(p, warn = FALSE)
    x <- gsub("[0-9]{4}-[0-9]{2}-[0-9]{2}([T ][0-9]{2}:[0-9]{2}(:[0-9]{2})?)?", "<date>", x)
    gsub("[0-9]{2}[A-Z][a-z]{2}[0-9]{4} +[0-9]{2}:[0-9]{2}", "<date>", x)
  }
  for (i in seq_len(nrow(r))) {
    nm <- names_[match(r$id[i], ids)]
    expect_identical(r$a[i], "", info = paste(nm, "as a template:", r$a[i]))
    expect_identical(r$b[i], "", info = paste(nm, "as its code SPEC:", r$b[i]))
    if (nzchar(r$a[i]) || nzchar(r$b[i])) next
    if (nzchar(keep)) file.copy(file.path(d, paste0(r$id[i], c("-A.rtf", "-B.rtf"))), keep, overwrite = TRUE)
    expect_identical(rtf(file.path(d, paste0(r$id[i], "-B.rtf"))),
                     rtf(file.path(d, paste0(r$id[i], "-A.rtf"))), info = nm)
  }
  expect_setequal(r$id, unname(ids))
  # B names the style A folds on and writes what differs from it (canon
  # 11-10 :394, 12-01 :530 (3)): demog's style its kind's standard_table_style;
  # stf_t02_demog's own fixed set is no style of the series, so it names
  # standard_table_style and takes its header and footer away; a series
  # template's the style its chain has
  want <- c(demog = "tflspec_v1/standard_letter+standard_table_style", stf_t02_demog = "tflspec_v1/standard_letter+standard_table_style",
            `tflspec_v1/tflspec_summary` = "tflspec_v1/standard_letter+standard_table_style",
            `tflspec_v1/tflspec_listing` = "tflspec_v1/small_letter")
  for (nm in intersect(names(want), names_)) {
    f <- Filter(file.exists, file.path(got$sds, "spec", "outputs", paste0(ids[[nm]], ".yml")))
    b <- tfl_read_output(f[1L])
    expect_identical(b$template$name, want[[nm]], info = nm)
    expect_null(b$template$args, info = nm)
    if (nm == "stf_t02_demog") {
      expect_true(inherits(b$page$header, "tfl_unset"), info = nm)
      expect_true(inherits(b$page$footer, "tfl_unset"), info = nm)
    }
  }
})

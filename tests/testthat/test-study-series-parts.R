# A study of a company's series takes nothing from tflspec_v1: every part
# file of it differs from the shipped one in a visible value (acme_series()),
# no text or number of the study has the shipped value, and the core series'
# part files are not even read.

ssp_study <- function(env = parent.frame()) {
  d <- file.path(withr::local_tempdir(.local_envir = env), "ACME-1")
  data <- tplfig_study(d, c("adsl", "adtte"), id = "ACME-1", series = NULL)
  acme_series(file.path(d, "spec", "series"))
  # (the study gives no company of its own: its series')
  writeLines(c("spec_version: 3", "rounding: sas"), file.path(d, "spec", "options.yml"))
  km <- c("  population: ITT", "  param: TTSKIN", "  by: TRT01A")
  reps <- list(
    c("id: F-1", "kind: figure", "label: Kaplan-Meier", "template:", "  name: acme_v1/f_km_fn", km),
    c("id: F-2", "kind: figure", "label: Kaplan-Meier", "template:", "  name: acme_v1/f_km", km),
    c("id: T-1", "kind: table", "label: Survival", "template:", "  name: acme_v1/t_survival", km, "  rows: [median]"),
    c("id: T-2", "kind: table", "label: Summary", "template:", "  name: acme_v1/t_summary", "  population: SAF",
      "  by: TRT01A", "  continuous: [AGE]", "  categorical: [SEX]", "  statistics: [N, mean, se, median]"))
  for (r in reps) writeLines(r, file.path(d, "spec", "outputs", paste0(sub("^id: ", "", r[1L]), ".yml")))
  list(dir = d, data = data, ids = c("F-1", "F-2", "T-1", "T-2"))
}
# the texts of report `id` that tflspec writes
ssp_code <- function(x, id, st = tfl_read_study_spec(x$dir)) {
  o <- tfl_resolve_output(tfl_read_output(file.path(x$dir, "spec", "outputs", paste0(id, ".yml"))), st)
  unname(c(tfl_content_code(o, study = st), tfl_content_code(o, study = st, template = "items"),
    tfl_ard_code(st, output_id = id, save = FALSE, dir = x$dir), tfl_report_code(o, study = st),
    tfl_report_setup_code(st)))
}
ssp_no_core <- function(env = parent.frame()) {
  local_mocked_bindings(.series_part = function(part, ...) stop("the core series' ", part, " was read"), .env = env)
}

test_that("the KM figures' interval is the study's methods', of a renamed series or a changed copy of tflspec_v1", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("ggsurvfit")
  x <- ssp_study()
  code <- ssp_code(x, "F-1")
  expect_true(any(grepl("conf.type = \"plain\"", code, fixed = TRUE)))
  expect_false(any(grepl("log-log", code, fixed = TRUE)))
  # (no function's default: the catalog in use is set for the call only)
  expect_identical(.km_conf_type_default(), "log-log")
  # the design's survfit step reads the same one
  st <- tfl_read_study_spec(x$dir)
  o <- tfl_resolve_output(tfl_read_output(file.path(x$dir, "spec", "outputs", "F-1.yml")), st)
  ct <- function() {
    f <- .fig_pieces()$survfit$fields
    f$default[f$field == "conf_type"]
  }
  expect_identical(tfl_with_series_fns(o, ct(), study = st), "plain")
  expect_identical(ct(), "log-log")
  # a study's own changed copy of tflspec_v1
  d <- file.path(withr::local_tempdir(), "OWN-1")
  tplfig_study(d, c("adsl", "adtte"), id = "OWN-1")
  f <- file.path(d, "spec", "series", "tflspec_v1", "ard_methods.yml")
  writeLines(gsub("log-log", "log", readLines(f, encoding = "UTF-8"), fixed = TRUE), f, useBytes = TRUE)
  writeLines(c("id: F-1", "kind: figure", "label: Kaplan-Meier", "template:", "  name: tflspec_v1/f_km_fn",
               "  population: ITT", "  param: TTSKIN", "  by: TRT01A"), file.path(d, "spec", "outputs", "F-1.yml"))
  expect_false(any(grepl("log-log", ssp_code(list(dir = d), "F-1"), fixed = TRUE)))
  # a part its copy has not: said when it is asked for, no shipped one
  unlink(f)
  expect_error(ssp_code(list(dir = d), "F-1"), "no ard_methods.yml", fixed = TRUE)
})

test_that("no text of a study of a company's series has a shipped value, nor reads a shipped part", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("ggsurvfit")
  x <- ssp_study()
  ssp_no_core()
  for (id in x$ids) {
    code <- ssp_code(x, id)
    for (v in acme_shipped()) expect_identical(grep(v, code, fixed = TRUE, value = TRUE), character(), info = id)
  }
  code <- unlist(lapply(x$ids, function(id) ssp_code(x, id)))
  for (v in c("plain", "Acme mean", "Arial", "Acme Pharma")) {
    expect_true(any(grepl(v, code, fixed = TRUE)), info = v)
  }
})

test_that("... nor its check, its ARD, its preview and its output", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cardx")
  skip_if_not_installed("ggsurvfit")
  x <- ssp_study()
  ssp_no_core()
  r <- tfl_check_spec(x$dir)
  expect_identical(r$message[r$level == "error"], character())
  st <- tfl_read_study_spec(x$dir)
  for (id in x$ids) {
    ard <- suppressMessages(tfl_build_ard(st, dir = x$dir, output_id = id))
    if (id == "T-2") {
      expect_true(all(unlist(ard$stat[ard$stat_name == "se"]) == 1000))
      expect_true("Acme mean" %in% unlist(ard$stat_label))
    }
    f <- withr::with_dir(x$dir, suppressMessages(tfl_run_output(id, dir = ".")))
    rtf <- readLines(file.path(x$dir, "output", "tfl", basename(f)), warn = FALSE)
    # (the font table names every font the writer has)
    rtf <- rtf[!grepl("\\fonttbl", rtf, fixed = TRUE)]
    expect_identical(regmatches(rtf, regexpr(".{0,40}(Sample Pharma|Courier New|Female).{0,20}", rtf)), character(), info = id)
    expect_true(any(grepl("Acme Pharma", rtf)), info = id)
  }
})

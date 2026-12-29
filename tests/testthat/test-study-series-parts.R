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
  fit <- function() .fig_stats_code(list(list(step = "survfit", by = "TRT01A")))
  expect_true(any(grepl("conf.type = \"plain\"", unlist(tfl_with_series_fns(o, fit(), study = st)), fixed = TRUE)))
  expect_true(any(grepl("conf.type = \"log-log\"", unlist(fit()), fixed = TRUE)))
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

# a study with a series of its own, `own_v1`, with no part files: a figure
# drawn by the series' function and a table whose cells write statistics
ssp_bare <- function(env = parent.frame()) {
  d <- file.path(withr::local_tempdir(.local_envir = env), "BARE-1")
  s <- file.path(d, "spec", "series", "own_v1")
  for (p in c(file.path(s, c("templates", "R")), file.path(d, "spec", "outputs"))) dir.create(p, recursive = TRUE)
  w <- function(f, ...) writeLines(c(...), f)
  w(file.path(d, "study.yml"), "spec_version: 3", "study_id: BARE-1")
  w(file.path(s, "series.yml"), "name: own_v1", "label: A series of one's own", "released: 2026-12-24",
    "fixes: []", "values: {}", "package: ownseries")
  w(file.path(s, "R", "own_curves.R"), "#' Curves", "#'", "#' @param data The rows drawn.",
    "#' @param strata The grouping variable.", "#' @section tflspec:", "#' ```yaml", "#' figure: plot",
    "#' stage: mapping", "#' args:", "#'   strata: {type: column}", "#' ```", "own_curves <- function(data, strata) NULL")
  w(file.path(s, "templates", "page_standard.yml"), "name: page_standard", "label: Page", "page:",
    "  rtf_page: {orientation: landscape}")
  w(file.path(s, "templates", "f_own.yml"), "name: f_own", "label: Own curves", "params: {}")
  w(file.path(s, "templates", "t_own.yml"), "name: t_own", "label: Baseline", "params:",
    "  by: {type: column, input: pick, required: true, step: analysis, tier: required}",
    "  categorical: {type: list<column>, input: pick, required: true, step: analysis, tier: required}",
    "data:", "  - {id: adsl, from: ADSL}", "analysis:",
    "  - {id: CAT, method: categorical, data: adsl, by: \"{by}\", variables: \"{categorical}\"}", "content:",
    "  - table_plan: {cols: \"{by}\", rows: {group: variable}}", "  - plan_cells: {categorical: \"{n} ({p}%)\"}")
  w(file.path(d, "spec", "outputs", "F-1.yml"), "spec_version: 3", "id: F-1", "kind: figure", "label: Own curves",
    "template:", "  name: own_v1/f_own")
  w(file.path(d, "spec", "outputs", "T-1.yml"), "spec_version: 3", "id: T-1", "kind: table", "label: Baseline",
    "template:", "  name: own_v1/t_own", "  by: TRT01A", "  categorical: SEX")
  d
}

test_that("a series without the part files: what needs none of them works, what needs one names its file", {
  d <- ssp_bare()
  st <- tfl_read_study_spec(d)
  out <- function(id) tfl_read_output(file.path(d, "spec", "outputs", paste0(id, ".yml")))
  # a card's definition reads neither the methods nor the statistics
  o <- out("F-1")
  s <- tfl_with_series_fns(o, tfl_schema(), study = st)
  expect_identical(s$own_curves$package, "ownseries")
  expect_true("plan_cells" %in% names(s))
  expect_identical(tfl_with_series_fns(o, tfl_arg_defs(fn = "own_curves")$name, study = st), "strata")
  expect_identical(names(.fig_content_table()), tfl_with_series_fns(o, names(.fig_content_table()), study = st))
  # who asks for a part is told its file
  t1 <- out("T-1")
  no <- function(file) paste0("no ", file)
  expect_error(tfl_with_series_fns(t1, tfl_ard_statistics(), study = st), no("ard_statistics.yml"), fixed = TRUE)
  expect_error(tfl_with_series_fns(t1, tfl_ard_methods(), study = st), no("ard_methods.yml"), fixed = TRUE)
  # {n} ({p}%): the statistics are missing, {p} is no wrong name
  copy <- file.path(d, "spec", "series", "own_v1")
  part <- function(file) file.copy(file.path(tfl_series_dir("tflspec_v1"), file), copy)
  left <- c("ard_methods.yml", "ard_statistics.yml")
  for (file in left) {
    unlink(file.path(copy, left))
    part(setdiff(left, file))
    said <- function(code) expect_match(tryCatch({ code; "" }, error = conditionMessage), no(file), fixed = TRUE)
    said(tfl_resolve_output(t1, st))
    said(tfl_template_resolve(t1, study = d))
    said(tfl_ard_code(st, output_id = "T-1", save = FALSE, dir = d))
    r <- tfl_check_spec(d)
    m <- r$message[r$level == "error"]
    expect_true(any(grepl(no(file), m, fixed = TRUE)), info = file)
    expect_identical(grep("writes [{]p[}]|unknown method", m, value = TRUE), character())
  }
  # both there: it resolves
  part("ard_statistics.yml")
  part("ard_methods.yml")
  expect_true(attr(tfl_resolve_output(t1, st), "resolved"))
  expect_no_match(tfl_check_spec(d)$message, "no ard_")
})

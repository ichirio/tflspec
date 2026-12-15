# The study's fields are STUDY_* tokens (review doc rule 8, plan item 8), and
# a token with no value stops.

st_study <- function(study = list(), options = NULL) {
  structure(list(study = study, options = options), class = "tfl_study_spec")
}

# a copy of the sample study, its study.yml the lines given, and a footnote
# of its own in T-14-1-1's page when `note` says one
st_dir <- function(study, note = NULL, env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  src <- system.file("extdata", "spec-yaml", package = "tflspec")
  file.copy(list.files(src, full.names = TRUE), d, recursive = TRUE)
  write_study_yml(d, study)
  if (!is.null(note)) {
    f <- file.path(d, "outputs", "T-14-1-1.yml")
    txt <- readLines(f)
    at <- grep("^    1: \\{left: \"SD = ", txt)
    txt <- append(txt, paste0("    2: {left: \"", note, "\"}"), after = at)
    writeLines(txt, f)
  }
  d
}
st_report <- function(d) tfl_read_outputs(d)[["T-14-1-1"]]
st_code <- function(d) {
  s <- tfl_read_study_spec(d)
  paste(tfl_report_code(tfl_resolve_output(st_report(d), s), content = "plan", study = s),
        collapse = "\n")
}
st_tokens <- c("tokens: {COMPANY: Acme, STATUS: DRAFT, ANALYSIS_TYPE: Final}")

test_that("only a field marked `token: true` is a token; an unmarked scalar one is not", {
  s <- list(spec_version = 2L, study_id = "SAMPLE-01", title = "A study", short_title = "S1",
            compound = "Drug X", phase = "2", description = "The sample.", sample_size = 120L,
            created = "2026-12-01", updated = "2026-12-02",
            tokens = list(A = "a"), settings = list(style = "standard"),
            keys = list(id = "USUBJID"), setup = tfl_r("options(digits = 4)"),
            packages = list(tflspec = "0.1"))
  tk <- tflspec:::.study_field_tokens(s)
  expect_identical(names(tk), c("STUDY_ID", "STUDY_TITLE", "STUDY_SHORT_TITLE", "STUDY_COMPOUND",
                                "STUDY_PHASE", "STUDY_DESCRIPTION"))
  expect_identical(tk$STUDY_ID, "SAMPLE-01")
  # (scalar, but not marked: no token)
  expect_false(any(c("STUDY_SAMPLE_SIZE", "STUDY_CREATED", "STUDY_UPDATED", "STUDY_SPEC_VERSION") %in% names(tk)))
  expect_identical(tflspec:::.study_field_tokens(list(tokens = list(A = "a"))), list())
  # the mark is the file's: a marked field of the definitions makes a token
  f <- tfl_study_fields()
  expect_identical(f$key[f$token], c("study_id", "title", "short_title", "compound", "phase", "description"))
  expect_identical(f$token_name[f$token], paste0("STUDY_", c("ID", "TITLE", "SHORT_TITLE", "COMPOUND", "PHASE", "DESCRIPTION")))
  expect_true(all(is.na(f$token_name[!f$token])))
  expect_true(all(nzchar(f$label_en)) && all(nzchar(f$label_ja)))
  local_mocked_bindings(.study_fields_table = function() {
    d <- f
    d$token[d$key == "tokens"] <- FALSE
    d$token[d$key == "title"] <- FALSE
    d$token[d$key == "updated"] <- TRUE
    d$token_name[d$key == "updated"] <- "STUDY_UPDATED"
    d
  }, .package = "tflspec")
  tk <- tflspec:::.study_field_tokens(s)
  expect_false("STUDY_TITLE" %in% names(tk))
  expect_identical(tk$STUDY_UPDATED, "2026-12-02")
})

test_that(".spec_keys' study part is the field definitions' keys, and the setup's study fields the marked ones", {
  all <- tflspec:::.spec_keys_all()
  expect_identical(all$key[all$part == "study"], tfl_study_fields()$key)
  f <- tfl_study_fields()
  expect_identical(tflspec:::.setup_study_fields(), f$key[f$token])
})

test_that(".study_tokens: options.yml, then the study's fields, then study.yml tokens:", {
  s <- st_study(list(study_id = "S-1", tokens = list(COMPANY = "Acme", STUDY_TITLE = "Own title")),
                list(tokens = list(COMPANY = "Company", STATUS = "DRAFT")))
  tk <- tflspec:::.study_tokens(s)
  expect_identical(tk$COMPANY, "Acme")
  expect_identical(tk$STATUS, "DRAFT")
  expect_identical(tk$STUDY_ID, "S-1")
  expect_identical(tk$STUDY_TITLE, "Own title")
  # the sheets' variant: study.yml over options.yml, never the fields
  sh <- tflspec:::.study_tokens(s, fields = FALSE)
  expect_false("STUDY_ID" %in% names(sh))
  expect_identical(sh$COMPANY, "Acme")
  expect_identical(tflspec:::.study_tokens(st_study(list(tokens = list()))), list())
})

test_that("a study.yml tokens: name that is a STUDY_* token of the study stops", {
  d <- withr::local_tempdir()
  write_study_yml(d, c("study_id: S-1", "tokens: {STUDY_ID: S-2, COMPANY: Acme}"))
  expect_error(tfl_read_study_spec(d),
               "tokens: STUDY_ID shadows the study's study_id; remove it \\(the field is the token\\)",
               class = "tflspec_spec_keys")
  # a name no field makes is an ordinary token
  write_study_yml(d, c("title: T", "tokens: {STUDY_ID: S-2}"))
  expect_identical(tfl_read_study_spec(d)$study$tokens$STUDY_ID, "S-2")
  # a reader that gathers the problems has the row
  write_study_yml(d, c("study_id: S-1", "tokens: {STUDY_ID: S-2}"))
  p <- tflspec:::.study_yml_key_problems(yaml::read_yaml(file.path(d, "study.yml")), d)
  expect_identical(p$key, "tokens: STUDY_ID")
})

test_that("a token with no value stops: the check, and the code", {
  base <- c("study_id: S-1", st_tokens)
  d <- st_dir(base)
  expect_no_error(st_code(d))
  d <- st_dir(base, note = "Source: {SOURCE_SYSTEM}")
  expect_error(st_code(d), "{SOURCE_SYSTEM} has no value (footnotes line 2 of report T-14-1-1)",
               fixed = TRUE)
  ck <- tfl_check_spec(d, adam = FALSE)
  r <- ck[ck$level == "error" & grepl("SOURCE_SYSTEM", ck$message), ]
  expect_identical(nrow(r), 1L)
  expect_identical(r$output_id, "T-14-1-1")
  # given a value in study.yml, or `''`, it prints
  for (v in c("Acme DB", "''")) {
    d <- st_dir(c("study_id: S-1", sub("}$", paste0(", SOURCE_SYSTEM: ", v, "}"), st_tokens)),
                note = "Source: {SOURCE_SYSTEM}")
    expect_no_error(st_code(d))
    ck <- tfl_check_spec(d, adam = FALSE)
    expect_identical(sum(grepl("SOURCE_SYSTEM", ck$message)), 0L)
  }
})

test_that("a cell placeholder is not a token: only the page's bands are looked at", {
  pg <- list(tokens = list(A = "a"),
             header = list(`1` = list(left = "{A}", center = "{PAGE_HEADING}", right = "{DATETIME:%Y}")),
             titles = list(`1` = list(center = "(N={n}) {mean} {sd}")),
             footnotes = list(`1` = list(left = "{OUTPUT_ID} {OUTPUT_POPULATION} {PROGRAM_NAME}")))
  expect_identical(nrow(tflspec:::.page_missing_tokens(pg, pg$tokens)), 0L)
  pg$titles$`1`$center <- "{MISSING_ONE} and {A}"
  m <- tflspec:::.page_missing_tokens(pg, pg$tokens)
  expect_identical(m$token, "MISSING_ONE")
  expect_identical(c(m$band, m$line), c("titles", "1"))
  # (an upper case name in a band is a token, whatever else it may be)
  pg$titles$`1`$center <- "{N}"
  expect_identical(tflspec:::.page_missing_tokens(pg, pg$tokens)$token, "N")
})

test_that("tfl_report_tokens() gives the study's fields too, and the code says the id", {
  d <- st_dir(c("study_id: S-1", "title: A title", st_tokens))
  s <- tfl_read_study_spec(d)
  tk <- tfl_report_tokens(st_report(d), study = s)
  expect_identical(tk[["STUDY_ID"]], "S-1")
  expect_identical(tk[["STUDY_TITLE"]], "A title")
  expect_match(st_code(d), "STUDY_ID = \"S-1\"", fixed = TRUE)
})

test_that("the columns a report pages on are values: {PARAMCD} in a title does not stop, {FOO} does", {
  tab <- spec_output("table", "T-1",
                    content = list(tfl_item("plan_paginate_rows", list(max_rows = 20, page_by = "PARAMCD"))))
  lst <- spec_output("listing", "L-1",
                    content = list(tfl_item("plan_paginate_group", list(col = "USUBJID"))))
  expect_identical(tflspec:::.report_page_value_cols(tab), "PARAMCD")
  expect_identical(tflspec:::.report_page_value_cols(lst), "USUBJID")
  expect_identical(tflspec:::.report_page_value_cols(spec_output("table", "T-2")), character())
  pg <- list(titles = list(`1` = list(center = "Parameter: {PARAMCD}"),
                           `2` = list(center = "Subject {USUBJID}")))
  expect_identical(nrow(tflspec:::.page_missing_tokens(pg, NULL, tflspec:::.report_page_value_cols(tab))), 1L)
  expect_identical(tflspec:::.page_missing_tokens(pg, NULL, tflspec:::.report_page_value_cols(tab))$token, "USUBJID")
  expect_identical(nrow(tflspec:::.page_missing_tokens(pg, NULL, c("PARAMCD", "USUBJID"))), 0L)
  pg$titles$`2`$center <- "{FOO}"
  expect_identical(tflspec:::.page_missing_tokens(pg, NULL, "PARAMCD")$token, "FOO")
})

test_that("a study made by .test_study_init() carries the sample standard's tokens and checks clean", {
  skip_if_not_installed("haven")
  d <- file.path(withr::local_tempdir(), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  haven::write_xpt(tflspec:::.ai_chr(tflspec::adsl), file.path(d, "adam", "adsl.xpt"))
  .test_study_init(d, adam = "adam", study_id = "CS-1")
  s <- tfl_read_study_spec(d)
  expect_identical(s$options$tokens$COMPANY, "Sample Pharma")
  expect_identical(s$options$tokens$STATUS, "DRAFT")
  expect_identical(sum(grepl("^tokens:", readLines(file.path(d, "spec", "options.yml")))), 1L)
  o <- tfl_output("T-DM", "table", common = list(population = "SAF"), label = "Demographics",
                  template = list(name = "demog", by = "TRT01A", continuous = "AGE", categorical = "SEX"))
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-DM.yml"))
  ck <- tfl_check_spec(d)
  expect_identical(sum(grepl("has no value", ck$message)), 0L)
})

test_that("a new study's empty options.yml: its series copy's options.yml tokens fill the header (STATUS)", {
  # a study as tflplanner's "New study -> Start empty" makes it: options.yml
  # tokens COMPANY and ANALYSIS_TYPE only, its copy of tflspec_v1 (whose
  # options.yml says STATUS: DRAFT), one table on a tflspec_v1 template
  d <- file.path(withr::local_tempdir(), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  saveRDS(tflspec::adsl, file.path(d, "adam", "adsl.rds"))
  .test_study_init(d, adam = "adam", study_id = "NEW-1")
  writeLines(c("rounding: sas", "tokens:", "  COMPANY: Company", "  ANALYSIS_TYPE: Final Analysis"),
             file.path(d, "spec", "options.yml"))
  copy_series_templates(d, series = "tflspec_v1")
  o <- tfl_output("T-1", "table", label = "Table 1",
                  template = list(name = "tflspec_v1/tflspec_summary", population = "SAF",
                                  by = "TRT01A", continuous = "AGE"),
                  tokens = list(OUTPUT_TITLE = "Demographics", OUTPUT_POPULATION = "Safety"))
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-1.yml"))
  s <- tfl_read_study_spec(d)
  expect_identical(s$series_tokens$STATUS, "DRAFT")
  r <- tfl_resolve_output(tfl_read_outputs(d)[["T-1"]], s)
  # the study's own value first, then the series' default
  expect_identical(r$tokens$STATUS, "DRAFT")
  expect_identical(r$tokens$COMPANY, "Company")
  expect_match(paste(tfl_report_code(r, content = "plan", study = s), collapse = "\n"),
               "STATUS = \"DRAFT\"", fixed = TRUE)
  ck <- tfl_check_spec(d)
  expect_identical(grep("has no value", ck$message, value = TRUE), character())
  # the study's own STATUS wins over the series'
  writeLines(c("rounding: sas", "tokens: {COMPANY: Company, STATUS: FINAL}"), file.path(d, "spec", "options.yml"))
  s <- tfl_read_study_spec(d)
  expect_identical(tfl_resolve_output(tfl_read_outputs(d)[["T-1"]], s)$tokens$STATUS, "FINAL")
})

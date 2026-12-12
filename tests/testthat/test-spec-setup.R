# The study's setup of its report programs and a report's tokens, from the
# YAML spec: what the sheets saying the same write.

su_sheets <- function() {
  tfl_table_spec(
    report = data.frame(output_id = "T-1", type = "table"),
    page = data.frame(output_id = NA, font = "Arial", font_size_half_points = "16"),
    header = data.frame(output_id = NA, line = c("1", "2", "3"),
                        left = c("{COMPANY}", "Protocol: {STUDY_ID}", NA),
                        center = c(NA, NA, "{OUTPUT_LABEL}"),
                        right = c("DRAFT", "Page {PAGE} of {TOTAL_PAGES}", NA)),
    footer = data.frame(output_id = NA, line = "1", left = "{PROGRAM}"),
    titles = data.frame(output_id = "T-1", line = "1", center = "Demographics"),
    # (the study's fields first: its STUDY_ID, then its tokens, canon 12-01 :521)
    tokens = data.frame(output_id = NA, name = c("STUDY_ID", "COMPANY", "GONE"),
                        value = c("ABC-123", "Sample Pharma", "(none)")))
}

# the study: the page of its copy's `standard_letter` style, its tokens study.yml's
# (its study_id is the token STUDY_ID, canon 12-01 :521)
su_study <- function(page = su_page(), tokens = su_tokens, env = parent.frame()) {
  series_study(page, tokens, settings = list(program_dir = "programs/tfl"), env = env,
               study_id = "ABC-123")
}
su_tokens <- list(COMPANY = "Sample Pharma", GONE = tfl_unset())

su_page <- function() {
  list(
    rtf_document = list(font_table = list(list(name = "Arial"))),
    rtf_default_format = list(font_size_half_points = 16L),
    # (a definition's own bands: its first / last lines, as the series' standard writes them)
    header = list(first = list(list(left = "{COMPANY}", right = "DRAFT"),
                               list(left = "Protocol: {STUDY_ID}", right = "Page {PAGE} of {TOTAL_PAGES}"),
                               list(center = "{OUTPUT_LABEL}"))),
    footer = list(last = list(list(left = "{PROGRAM}"))))
}

su_output <- function() {
  spec_output("table", "T-1",
             page = list(titles = list(`1` = list(center = "Demographics"))))
}

# the bands of the series' own page style `nm` (canon 12-07): each page
# style writes its header and footer, so the setup writes their objects for
# every study of the series (P3); the study's page is its standard_letter
su_pkg <- function(nm) c(
  paste0("header_", nm, " <- rtf_header("),
  "  list(",
  "    c(l = \"{COMPANY}\", r = \"{STATUS}\"),",
  "    c(l = \"PROTOCOL: {STUDY_ID}\", r = \"Page {PAGE} of {TOTAL_PAGES}\"),",
  "    c(c = \"\"),",
  "    c(c = \"{OUTPUT_LABEL}\"),",
  "    c(c = \"{OUTPUT_TITLE}\"),",
  "    c(c = \"({OUTPUT_POPULATION})\")",
  "  ),",
  "  drop_empty_rows = TRUE",
  ")",
  paste0("footer_", nm, " <- rtf_footer(list(c(l = \"{PROGRAM}       Generated on: {DATETIME}\")))")
)
su_others <- c(su_pkg("small_a4"), su_pkg("small_letter"), su_pkg("standard_a4"))

test_that("a study's setup code from its configuration is what its sheets write: the options; the bands per configuration", {
  yaml <- tfl_report_setup_code(su_study())
  sheets <- tfl_report_setup_code(su_sheets())
  # (the sheets' default rows are the configuration "standard_letter": both
  # routes write the same setup, header_standard_letter /
  # footer_standard_letter; the YAML route also the series' other page
  # styles, in their names' order)
  at <- match("header_standard_letter <- rtf_header(", sheets)
  expect_identical(yaml, c(sheets[seq_len(at - 1L)], su_others, sheets[at:length(sheets)]))
  txt <- paste(yaml, collapse = "\n")
  expect_match(txt, "rtfreporter.font = \"Arial\"", fixed = TRUE)
  expect_match(txt, "rtfreporter.font_size_half_points = 16", fixed = TRUE)
  expect_match(txt, "COMPANY = \"Sample Pharma\"", fixed = TRUE)
  expect_false(grepl("GONE", txt, fixed = TRUE))
  expect_match(txt, "header_standard_letter <- rtf_header(", fixed = TRUE)
  expect_match(txt, "drop_empty_rows = TRUE", fixed = TRUE)
  expect_match(txt, "footer_standard_letter <- rtf_footer(", fixed = TRUE)
})

test_that("a configuration that says nothing of the page has no setup code but the study's tokens", {
  # (the study's fields are its tokens, canon 12-01 :521)
  tok <- "options(rtfreporter.tokens = list(STUDY_ID = \"ABC-123\"))"
  expect_identical(tfl_report_setup_code(su_study(list(), list())), c(tok, su_others))
  pg <- su_page()
  pg$header <- tfl_unset()
  pg$footer <- NULL
  pg$rtf_document <- NULL
  code <- tfl_report_setup_code(su_study(pg, list()))
  expect_identical(code, c("options(rtfreporter.font_size_half_points = 16)", tok, su_others))
})

test_that("a report's program after the setup refers to the setup's names", {
  skip_if_not_installed("rtfreporter")
  st <- su_study()
  setup <- tfl_report_setup_code(st)
  code <- tfl_report_code(su_output(), content = "plan", setup = TRUE, study = st)
  txt <- paste(code, collapse = "\n")
  expect_match(txt, "header = header_standard_letter", fixed = TRUE)
  expect_match(txt, "footer = footer_standard_letter", fixed = TRUE)
  expect_false(grepl("COMPANY", txt, fixed = TRUE))
  # the setup defines every name the report's code uses
  env <- new.env(parent = asNamespace("rtfreporter"))
  old <- options(rtfreporter.tokens = NULL, rtfreporter.font = NULL,
                 rtfreporter.font_size_half_points = NULL)
  on.exit(options(old), add = TRUE)
  eval(parse(text = setup), env)
  expect_true(all(c("header_standard_letter", "footer_standard_letter") %in% ls(env)))
  expect_identical(getOption("rtfreporter.tokens")$COMPANY, "Sample Pharma")
})

test_that("a YAML report's tokens are its document's, as its sheets give them", {
  st <- su_study()
  tk <- tfl_report_tokens(su_output(), study = st)
  expect_identical(tk, tfl_report_tokens(su_sheets(), "T-1"))
  expect_identical(tk[["OUTPUT_LABEL"]], "Table 1")
  expect_identical(tk[["COMPANY"]], "Sample Pharma")
  # resolved first, the same
  expect_identical(tfl_report_tokens(tfl_resolve_output(su_output(), st)), tk)
  expect_length(tfl_report_tokens(spec_output("table", "T-2")), 0L)
})

test_that("a report's program: in the study's program_dir, not taken for it", {
  st <- su_study()
  code <- tfl_report_code(su_output(), content = "plan", study = st)
  expect_true(any(grepl("program_fallback = \"programs/tfl/T-1\"", code, fixed = TRUE)))
  st$study$settings$program <- "{output_id}.R"
  code <- tfl_report_code(su_output(), content = "plan", study = st)
  expect_true(any(grepl("program = \"programs/tfl/T-1.R\"", code, fixed = TRUE)))
})

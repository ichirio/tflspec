# Closed key lists for spec/data.yml, a `page:` and series.yml (#1458,
# SR0004 / SR0005): an unknown key is an error with "did you mean".

keys_err <- function(expr) tryCatch(expr, tflspec_spec_keys = function(e) e)

data_study <- function(lines) {
  d <- withr::local_tempdir(.local_envir = parent.frame())
  write_study_yml(d, "study_id: S-1")
  dir.create(file.path(d, "spec"))
  writeLines(lines, file.path(d, "spec", "data.yml"))
  d
}

test_that("data.yml: a key no list takes stops, with the nearest name", {
  d <- data_study(c("datasets:", "  - {dataset: ADSL, level: ADaM, path: adam/adsl.xpt, owner: me}",
                    "populations:", "  - {id: SAF, dataset: ADSL, wher: 'SAFFL == \"Y\"'}",
                    "mystery: 1"))
  e <- keys_err(tfl_read_study_spec(d))
  expect_s3_class(e, "tflspec_spec_keys")
  expect_setequal(e$keys, c("datasets: ADSL: owner", "populations: SAF: wher", "mystery"))
  p <- e$problems
  expect_identical(p$kind[p$key == "populations: SAF: wher"], "typo")
  expect_match(conditionMessage(e), "did you mean `populations: SAF: where:`", fixed = TRUE)
  expect_match(conditionMessage(e), "spec/data.yml", fixed = TRUE)
})

test_that("data.yml: every key the shipped samples use is taken", {
  d <- data_study(c("datasets:", "  - {dataset: ADSL, level: ADaM, path: a.xpt, derive: x}",
                    "populations:", "  - {id: SAF, dataset: ADSL, where: 'SAFFL == \"Y\"', label: Safety, derive: y}",
                    "records:", "  - {id: AE, dataset: ADAE, where: x, label: l, any_label: a}",
                    "objects:", "  - {id: o, code: x, label: l}",
                    "groups:", "  - {id: g, label: l, levels: [{level: a, where: b}]}"))
  expect_no_error(tfl_read_study_spec(d))
})

test_that("series.yml: an unknown key stops; spec_version and the shipped keys are known", {
  p <- tflspec:::.series_yml_key_problems(list(name = "a", spec_version = 1L, values = list(), lable = "x"), "series.yml")
  expect_identical(p$key, "lable")
  expect_identical(p$kind, "typo")
  ok <- tflspec:::.series_yml_key_problems(
    yaml::read_yaml(system.file("series/tflspec_v1/series.yml", package = "tflspec")), "series.yml")
  expect_identical(NROW(ok), 0L)
  # the table's `groups:` (SR0281)
  expect_identical(NROW(tflspec:::.series_yml_key_problems(list(name = "a", groups = list()), "series.yml")), 0L)
})

test_that("page: the keys, the arguments of its rtf_* calls and its lines' cells are closed", {
  pg <- list(footnote = list(), titels = list(), rtf_page = list(orientaton = "landscape"),
             rtf_tabels = list(),
             footer = list(`1` = list(lefft = "x", center = "ok")),
             titles = list(first = list(`1` = list(centre = "t"))))
  p <- tflspec:::.page_key_problems(pg, "T-1.yml")
  expect_setequal(p$key, c("page: footnote", "page: titels", "page: rtf_tabels",
                           "page: rtf_page: orientaton", "page: footer: 1: lefft",
                           "page: titles: first: 1: centre"))
  expect_match(p$text[p$key == "page: footnote"], "footnotes", fixed = TRUE)
  expect_match(p$text[p$key == "page: rtf_page: orientaton"], "orientation", fixed = TRUE)
  expect_match(p$text[p$key == "page: footer: 1: lefft"], "left", fixed = TRUE)
  good <- list(rtf_page = list(orientation = "portrait"), rtf_style = list(font_size_half_points = 18),
               rtf_tables = list(auto_section = TRUE, font_size_half_points = 16L), layout = list(), report = list(ard_source = "x"),
               generate_rtfreport = list(overwrite = FALSE),
               header = list(`1` = list(left = "a", right = "b", row_height_twips = 200)))
  expect_identical(NROW(tflspec:::.page_key_problems(good, "T-1.yml")), 0L)
})

test_that("a report's page: with a typo stops when the report is read", {
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("id: T-1", "kind: table", "page:", "  footnote:", "    '1': {left: x}"), f)
  e <- keys_err(tfl_read_output(f))
  expect_s3_class(e, "tflspec_spec_keys")
  expect_match(conditionMessage(e), "did you mean `page: footnotes:`", fixed = TRUE)
})

test_that("data.yml: an id twice, a dataset twice and a population with no dataset stop (SR1366, SR1367)", {
  err <- function(lines) tryCatch(tfl_read_study_spec(data_study(lines)), error = function(e) conditionMessage(e))
  m <- err(c("populations:", "  - {id: SAF, dataset: ADSL, where: 'a == 1'}",
             "  - {id: SAF, dataset: ADSL, where: 'a == 2'}"))
  expect_match(m, "`populations:` has the id `SAF` twice", fixed = TRUE)
  expect_match(m, "spec/data.yml", fixed = TRUE)
  m <- err(c("datasets:", "  - {dataset: ADSL, path: a.xpt}", "  - {dataset: ADSL, path: b.xpt}"))
  expect_match(m, "`datasets:` has the dataset `ADSL` twice", fixed = TRUE)
  m <- err(c("populations:", "  - {id: SAF, where: 'a == 1'}"))
  expect_match(m, "population `SAF` has no `dataset:`", fixed = TRUE)
  expect_no_error(tfl_read_study_spec(data_study(c("populations:", "  - {id: SAF, dataset: ADSL}",
                                                   "  - {id: FAS, dataset: ADSL}"))))
})

test_that("a logical argument reads yes / no / on / off as TRUE / FALSE (SR1364)", {
  tv <- function(v, type = "logical") tflspec:::.tr_typed_value(v, type, "total", "the report", "t/x", "w")
  expect_true(tv("yes")); expect_true(tv("On")); expect_false(tv("no")); expect_false(tv(" OFF "))
  expect_true(tv(TRUE)); expect_false(tv(FALSE)); expect_null(tv(NULL))
  # (R code, a spot and none are left as they are; an argument that also takes a word keeps it)
  expect_s3_class(tv(tfl_r("x > 1")), "tfl_r")
  expect_identical(tv("{other}"), "{other}")
  expect_identical(tv("maybe", "logical|string"), "maybe")
  e <- expect_error(tv("maybe"), "t/x's total is yes or no", fixed = FALSE)
  expect_match(conditionMessage(e), "gives \"maybe\"", fixed = TRUE)
  expect_error(tv(5), "total is yes or no")
})

test_that("a number-only argument with a non-number value stops, naming it (SR1365)", {
  tv <- function(v, type = "number") tflspec:::.tr_typed_value(v, type, "conf_level", "the report", "t/x", "w")
  expect_identical(tv(0.9), 0.9); expect_identical(tv("0.9"), "0.9"); expect_identical(tv("{c}"), "{c}")
  expect_identical(tv("abc", "string|number"), "abc")
  expect_error(tv("abc"), "conf_level is a number; the report gives \"abc\"")
  expect_error(tv(TRUE, "integer"), "conf_level is a number")
})

test_that("a resolved report: total: yes is TRUE for the template, a bad value stops", {
  tr_study <- function() list(settings = list(output_path = "output/tfl"))
  tr_report <- function(text) {
    f <- withr::local_tempfile(fileext = ".yml")
    writeLines(text, f)
    tflspec:::.series_read_yaml(f)
  }
  rep <- function(total) tr_report(c("id: T-1", "kind: table", "template:", "  name: tflspec_v1/t_summary",
                                     "  by: TRT01A", "  population: SAF", "  continuous: [AGE]", paste0("  total: ", total)))
  res <- function(total) tfl_template_resolve(rep(total), study = tr_study())
  yes <- res("yes"); tru <- res("true")
  expect_identical(yes$content, tru$content)
  expect_identical(res("no")$content, res("false")$content)
  expect_false(identical(yes$content, res("no")$content))
  expect_error(res("maybe"), "t_summary's total is yes or no")
})

test_that("the template's where and the data row's where both written: both hold in the counts, the check says nothing (SR1379)", {
  d <- withr::local_tempdir("where2")
  file.copy(list.files(system.file("extdata", "spec-yaml", package = "tflspec"), full.names = TRUE),
            d, recursive = TRUE)
  copy_series_templates(d, series = "tflspec_v1")
  f <- file.path(d, "outputs", "T-14-1-1.yml")
  writeLines(c("id: T-14-1-1", "kind: table", "label: x", "template:", "  name: tflspec_v1/t_summary",
               "  population: SAF", "  by: TRT01A", "  continuous: [AGE]", "  where: SAFFL == \"Y\"",
               "data:", "  - id: adsl_sub", "    where: AGE > 65"), f)
  p <- suppressWarnings(suppressMessages(tfl_check_spec(d, adam = FALSE)))
  expect_identical(nrow(p[p$output_id %in% "T-14-1-1" & p$item == "data: adsl_sub: where", , drop = FALSE]), 0L)
  o <- tfl_template_resolve(.series_read_yaml(f), study = list(settings = list()))
  ad <- o$ard$analysis_data
  row <- ad[[which(vapply(ad, function(r) as.character(unlist(r$id))[1L], "") == "adsl_sub")]]
  w <- as.character(unclass(row$where))
  expect_match(w, "SAFFL == \"Y\"", fixed = TRUE)
  expect_match(w, "AGE > 65", fixed = TRUE)
})

test_that("page: a code list written under it says where it belongs", {
  pg <- list(ECOGBL = list(list(value = "0", label = "0"), list(value = "1", label = "1")),
             footnotes = list())
  p <- tflspec:::.page_key_problems(pg, "T-1.yml")
  expect_identical(p$key, "page: ECOGBL")
  expect_match(p$text, "`ECOGBL` is a code list", fixed = TRUE)
  expect_match(p$text, "put it under `codelists:`", fixed = TRUE)
  # a key that is no code list keeps its own message
  expect_match(tflspec:::.page_key_problems(list(ECOGBL = list(a = 1)), "T-1.yml")$text, "not a key", fixed = TRUE)
  # tfl_schema() has none of the keys the page check reads
  expect_false(any(c("supplied", "also") %in% names(tfl_schema("rtf_tables"))))
  expect_false(any(vapply(tfl_schema(), function(e) any(c("supplied", "also") %in% names(e)), NA)))
})

test_that("a YAML tag tflspec does not read stops, naming the line; known tags, quotes and comments are fine (SR1362)", {
  unk <- function(...) tflspec:::.yaml_tags_unknown(paste(c(...), collapse = "\n"))
  u <- unk("a: 1", "total_label: !R toupper('all')", "b:", "  - !unsett", "c: [x, !bad y]")
  expect_identical(u$line, c(2L, 4L, 5L)); expect_identical(u$tag, c("R", "unsett", "bad"))
  expect_identical(nrow(unk("a: !r x != 1", "b: !r !is.na(x)", "c: !unset", "d: !series k", "e: !study k",
                            "f: !fixed 3", "g: [!unset, !r y]", "h: 'a !bad'", "i: \"x: !bad\"",
                            "j: 1 # !bad", "k: |", "  text !bad", "l: 2", "- !r a, !b")), 0L)
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("id: T-1", "kind: table", "analysis:", "  total_label: !R toupper('all')"), f)
  e <- expect_error(tflspec:::.yaml_read_spec(f), "line 4: `!R`")
  expect_match(conditionMessage(e), basename(f), fixed = TRUE)
  expect_match(conditionMessage(e), "`!r` (R code)", fixed = TRUE)
  expect_error(tfl_read_output(f), "line 4: `!R`")
  # a file written by a newer tflspec says so, for a tag and for a key
  writeLines(c("spec_version: 99", "id: T-1", "kind: table", "x: !new 1"), f)
  expect_error(tflspec:::.yaml_read_spec(f), "this tflspec reads up to")
  d <- withr::local_tempdir()
  write_study_yml(d, c("study_id: S-1", "packages:", "  tflspec: '99.1.0'", "mystery: 1"))
  e <- keys_err(tfl_read_study_spec(d))
  expect_s3_class(e, "tflspec_spec_keys")
  expect_match(conditionMessage(e), "written with tflspec 99.1.0; you have", fixed = TRUE)
  # (not newer: no such line)
  write_study_yml(d, c("study_id: S-1", "mystery: 1"))
  expect_no_match(conditionMessage(keys_err(tfl_read_study_spec(d))), "Update tflspec")
})

test_that("a long condition the writer folded reads back; a line that continues a text is no tag, a real unknown tag still stops (SR1362)", {
  cnd <- 'TRTEMFL == "Y" & AESER == "Y" & AEOUT == "FATAL" & !is.na(AEDECOD) & !is.na(ASTDT)'
  f <- withr::local_tempfile(fileext = ".yml")
  g <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("spec_version: 3", "id: X-F", "kind: table", "label: Events", "template:",
               "  name: tflspec_v1/t_event", "  population: SAF", "  from: ADAE", "  by: [TRT01A]",
               "  events:", "    - {id: ANY, label: Any TEAE}", "data:", "  - id: rec_sub",
               paste0("    where: !r '", cnd, "'")), f)
  o <- tfl_read_output(f)
  tfl_write_output(o, g)
  expect_true(any(grepl("^\\s+!is.na", readLines(g))))  # (the writer did fold it)
  o2 <- tfl_read_output(g)
  g2 <- withr::local_tempfile(fileext = ".yml")
  tfl_write_output(o2, g2)
  expect_identical(readLines(g2), readLines(g))
  unk <- function(...) tflspec:::.yaml_tags_unknown(paste(c(...), collapse = "\n"))
  expect_identical(nrow(unk("a:", "  w: !r 'x &", "    !is.na(y)'", "  - plain text", "    !is.na(z)", "b: 1")), 0L)
  u <- unk("a:", "  w: !r 'x &", "    !is.na(y)'", "b: !nope 1", "c:", "  - !bad 2")
  expect_identical(u$line, c(4L, 6L))
})

test_that("tfl_check_spec() warns while COMPANY prints the series' sample value, never for a STATUS DRAFT (SR1369, K29)", {
  d <- withr::local_tempdir("sample-tok")
  file.copy(list.files(system.file("extdata", "spec-yaml", package = "tflspec"), full.names = TRUE),
            d, recursive = TRUE)
  copy_series_templates(d, series = "tflspec_v1")
  copy_series_parts(d)
  f <- file.path(d, "outputs", "T-14-1-1.yml")
  base <- readLines(f, warn = FALSE)
  sample_rows <- function(tokens = character()) {
    # (the sample report has a one-line `tokens: {...}` already: the report's own tokens go into it)
    txt <- sub("^(tokens: \\{.*)\\}$", paste0("\\1, ", paste(tokens, collapse = ", "), "}"), base)
    writeLines(if (length(tokens)) txt else base, f)
    p <- suppressWarnings(suppressMessages(tfl_check_spec(d, adam = FALSE)))
    p[p$output_id %in% "T-14-1-1" & p$item %in% c("{COMPANY}", "{STATUS}"), , drop = FALSE]
  }
  # the sample's page prints both, the series' values: DRAFT is what a real
  # study prints until it is final, so only the company is named
  p <- sample_rows()
  expect_identical(p$item, "{COMPANY}")
  expect_true(all(p$level == "warning" & p$part == "page"))
  expect_match(p$message[p$item == "{COMPANY}"], "prints \"Sample Pharma\", the series' sample value", fixed = TRUE)
  # a COMPANY of its own: no row
  expect_identical(nrow(sample_rows("COMPANY: Acme Corp")), 0L)
  # the series' own words are what is compared with, not DRAFT / Sample Pharma
  writeLines("tokens: {COMPANY: Demo Inc, STATUS: FINAL}",
             file.path(tflspec:::.study_series_root(d), "tflspec_v1", "options.yml"))
  # (Demo Inc is this series' sample now)
  expect_identical(sample_rows(c("COMPANY: Demo Inc"))$item, "{COMPANY}")
  expect_identical(nrow(sample_rows(c("COMPANY: Acme Corp", "STATUS: DRAFT"))), 0L)
})

test_that("page: a line's text with an unquoted comma is a key that is no word: the stop says to quote it", {
  pg <- yaml::yaml.load("footer:\n  '5': {left: MedDRA version 27.0, fictional dictionary.}")
  p <- tflspec:::.page_key_problems(pg, "T-1.yml")
  expect_identical(nrow(p), 1L)
  expect_match(p$text, "a text with a comma must be quoted", fixed = TRUE)
  # a mistyped word is still a typo with its near name
  p <- tflspec:::.page_key_problems(list(footer = list(`1` = list(lefft = "x"))), "T-1.yml")
  expect_match(p$text, "did you mean", fixed = TRUE)
})

test_that("the reader the written programs carry has nothing of the tag check in it", {
  # (tfl_helpers_code() carries .yaml_read() and what it calls: a package
  # environment there would stop every program)
  expect_false(any(grepl("yaml_tags|yaml_newer", tfl_helpers_code())))
  expect_silent(parse(text = tfl_helpers_code()))
})

# A report's `data:` list (DP-2): the reader, the old places that stop (a
# report's `common:` too), the round trip through the sheets, A = B

dr_write <- function(lines) {
  f <- tempfile(fileext = ".yml")
  writeLines(lines, f)
  f
}

dr_table <- c(
  "id: T-1", "kind: table", "template: {name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]}",
  "tokens: {OUTPUT_POPULATION: Safety set}",
  "data:",
  "  - id: adsl_sub", "    from: ADSL", "    population: SAF", "    where: !r SEX == \"F\"",
  "  - id: adae_sub", "    from: ADAE", "    subjects_in: adsl_sub", "    where: !r TRTEMFL == \"Y\"",
  "analysis:",
  "  - {id: AE, method: hierarchical, data: adae_sub, by: [TRT01A], variables: [AEBODSYS, AEDECOD]}",
  "content:", "  - table_plan: {cols: TRT01A, rows: {group1: AEBODSYS}}")

test_that("common: is an old form: the report's set is its data's, its label a token (spec 9-3)", {
  f <- dr_write(dr_table)
  on.exit(unlink(f))
  o <- tfl_read_output(f)
  expect_identical(tfl_report_set(o), "SAF")
  expect_identical(unname(tfl_report_tokens(o)["OUTPUT_POPULATION"]), "Safety set")
  g <- dr_write(c("id: T-2", "kind: table", "template: {name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]}", "content: []"))
  on.exit(unlink(g), add = TRUE)
  o2 <- tfl_read_output(g)
  expect_true(is.na(tfl_report_set(o2)))
  expect_identical(tfl_report_set(tfl_set_report_set(spec_output("table", "T-3"), NA)), NA_character_)
  # (the report's `common:`, in a file or in tfl_output(): the stop, naming the new places)
  h <- dr_write(c("id: T-3", "kind: table", "template: {name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]}",
                  "common:", "  population: SAF", "  treatment: TRT01A", "  population_label: Safety set", "content: []"))
  on.exit(unlink(h), add = TRUE)
  e <- expect_error(tfl_read_output(h), class = "tflspec_spec_keys")
  expect_identical(e$problems$form, "report_common")
  expect_match(conditionMessage(e), "tfl_set_report_set()", fixed = TRUE)
  e2 <- expect_error(spec_output("table", "T-3", common = list(population = "SAF")), class = "tflspec_old_form")
  expect_match(conditionMessage(e2), "tfl_set_report_set()", fixed = TRUE)
})

test_that("the data: list is the report's definitions, written back as data:, not under analysis:", {
  f <- dr_write(dr_table)
  on.exit(unlink(f))
  o <- tfl_read_output(f)
  expect_identical(vapply(o$ard$analysis_data, function(e) e$id, ""), c("adsl_sub", "adae_sub"))
  expect_null(o$data)
  out <- tempfile(fileext = ".yml")
  on.exit(unlink(out), add = TRUE)
  tfl_write_output(o, out)
  txt <- readLines(out)
  expect_true("data:" %in% txt)
  expect_false(any(grepl("analysis_data", txt)))
  expect_false(any(grepl("source: ard", txt)))
  expect_identical(tfl_read_output(out)$ard$analysis_data, o$ard$analysis_data)
  # the report's tokens are written in the file
  expect_true(any(startsWith(txt, "tokens:")))
  expect_false(any(grepl("^common:", txt)))
})

test_that("each old place stops with a line saying where it went", {
  old_pop <- dr_write(c("id: T-1", "kind: table", "template: {name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]}", "population: SAF", "content: []"))
  expect_error(tfl_read_output(old_pop), "`population:` is no longer read: the report's data", fixed = TRUE,
               class = "tflspec_spec_keys")
  old_ard <- dr_write(c("id: T-1", "kind: table", "template: {name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]}", "analysis:", "  analysis_data:", "    - {id: adsl_sub, from: ADSL}",
                        "  analyses: []", "content: []"))
  expect_error(tfl_read_output(old_ard), "`analysis: analysis_data:` moved to `data:`", fixed = TRUE)
  old_map <- dr_write(c("id: T-1", "kind: table", "template: {name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]}", "data: {source: ard}", "content: []"))
  expect_error(tfl_read_output(old_map), "a table reads its ARD", fixed = TRUE)
  old_lst <- dr_write(c("id: L-1", "kind: listing", "template: {name: tflspec_v1/standard_letter}", "analysis:", "  analysis_data:", "    - {id: a, from: ADAE}", "content: []"))
  expect_error(tfl_read_output(old_lst), "moved to `data:`", fixed = TRUE)
  expect_error(spec_output("table", "T-1", population = "SAF"), "`population:` is no longer read: the report's data",
               fixed = TRUE, class = "tflspec_old_form")
  unlink(c(old_pop, old_ard, old_map, old_lst))
})

test_that("a report's common: stops whatever it holds; a set is one text", {
  f <- dr_write(c("id: T-1", "kind: table", "template: {name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]}", "common:", "  population: SAF", "  arm: TRT01A", "content: []"))
  e <- expect_error(tfl_read_output(f), class = "tflspec_spec_keys")
  expect_identical(e$problems$form, "report_common")
  expect_match(conditionMessage(e), "tfl_set_report_set()", fixed = TRUE)
  e2 <- expect_error(spec_output("table", "T-1", common = list(set = "SAF")), class = "tflspec_old_form")
  expect_match(conditionMessage(e2), "tfl_set_report_set()", fixed = TRUE)
  expect_error(tfl_set_report_set(spec_output("table", "T-1"), c("SAF", "ITT")), "one set's id", fixed = TRUE)
  unlink(f)
})

test_that("a listing with a data: list prints its last definition; written back it is the list", {
  f <- dr_write(c("id: L-1", "kind: listing", "template: {name: tflspec_v1/standard_letter}",
                  "data:", "  - {id: adsl_sub, from: ADSL, population: SAF}",
                  "  - {id: adae_sub, from: ADAE, subjects_in: adsl_sub, where: !r AESER == \"Y\"}",
                  "content: []"))
  on.exit(unlink(f))
  o <- tfl_read_output(f)
  expect_identical(o$data, list(source = "dataset", data = "adae_sub"))
  out <- tempfile(fileext = ".yml")
  on.exit(unlink(out), add = TRUE)
  tfl_write_output(o, out)
  txt <- readLines(out)
  expect_false(any(grepl("source: dataset", txt)))
  expect_identical(tfl_read_output(out)$data, o$data)
  # a map that names a row other than the last has no place beside the
  # list: `analysis: data:`, read back as it was
  o$data$data <- "adsl_sub"
  tfl_write_output(o, out)
  txt2 <- readLines(out)
  expect_true(any(grepl("^data:", txt2)))
  expect_true(any(grepl("^  data:", txt2)))
  expect_identical(tfl_read_output(out)$data, o$data)
  expect_identical(tfl_read_output(out)$ard$analysis_data, o$ard$analysis_data)
  # a map that says the records itself (`where`) is the old form (spec 9-3):
  # written there, reading it back stops, naming the data: rows
  o$data$where <- "AESER == 'Y'"
  tfl_write_output(o, out)
  expect_error(tfl_read_output(out), "a `data:` row (spec 1-10)", fixed = TRUE, class = "tflspec_old_form")
})

test_that("a listing's old data map stops where it is read, at data: or under analysis: data:", {
  head <- c("id: L-1", "kind: listing", "template: {name: tflspec_v1/standard_letter}")
  for (lines in list(c("data: {source: dataset, dataset: ADAE}", "content: []"),
                     c("data:", "  source: dataset", "  dataset: ADAE", "  where: !r AESER == \"Y\"",
                       "  sort: [USUBJID]", "content: []"),
                     c("data:", "  - {id: adae_sub, from: ADAE}", "analysis:", "  data:",
                       "    source: dataset", "    sort: [USUBJID]", "content: []"))) {
    f <- dr_write(c(head, lines))
    e <- tryCatch(tfl_read_output(f), error = function(e) e)
    unlink(f)
    expect_s3_class(e, "tflspec_old_form")
    expect_identical(e$form, "listing_data_map")
    expect_match(conditionMessage(e), "write the listing's records as a `data:` row", fixed = TRUE)
  }
  # tfl_output() too; its own map (the row it prints) is no old form
  expect_error(tfl_output("L-1", "listing", template = NULL,
                          data = list(source = "dataset", dataset = "ADAE", population = "SAF")),
               "a `data:` row", fixed = TRUE, class = "tflspec_old_form")
  o <- tfl_output("L-1", "listing", template = NULL, data = list(source = "dataset", data = "adae_sub"),
                  ard = list(analysis_data = list(list(id = "adae_sub", from = "ADAE"))))
  expect_identical(o$data, list(source = "dataset", data = "adae_sub"))
  expect_false(tflspec:::.listing_map_old(list(source = "dataset", data = "adae_sub")))
})

test_that("the subjects definition takes the report's analysis set; a definition of its own set keeps it", {
  o <- tfl_read_output(dr_write(c(
    "id: T-1", "kind: table", "template: {name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]}",
    "data:", "  - {id: adsl_sub, from: ADSL, population: SAF}",
    "  - {id: adsl_den, from: ADSL, population: ITT}",
    "  - {id: adae_sub, from: ADAE, subjects_in: adsl_sub}", "content: []")))
  a <- o$ard$analysis_data
  expect_null(tflspec:::.entry_pop_inject(a[[3L]], "SAF")$population)
  expect_identical(tflspec:::.entry_pop_inject(a[[1L]], "SAF")$population, "SAF")
  expect_identical(tflspec:::.entry_pop_inject(a[[2L]], "SAF")$population, "ITT")
  expect_null(tflspec:::.entry_pop_strip(list(id = "x", from = "ADSL", population = "SAF"), "SAF")$population)
  expect_identical(tflspec:::.entry_pop_strip(list(id = "x", from = "ADSL", population = "ITT"), "SAF")$population, "ITT")
})

test_that("the subjects definition's set, of the population's own dataset (not only ADSL) or not, goes to the sheets as written", {
  skip_if_not_installed("openxlsx")
  d <- tempfile("dr-pop-")
  on.exit(unlink(d, recursive = TRUE))
  dir.create(d)
  dir.create(file.path(d, "outputs"))
  write_study_yml(d, c("tokens: {COMPANY: Sample Pharma}"))
  writeLines(c("datasets:",
               "  - {dataset: ADSL, level: ADaM, path: data/adsl.rds}",
               "  - {dataset: ADSLX, level: ADaM, path: data/adslx.rds}",
               "  - {dataset: ADAE, level: ADaM, path: data/adae.rds}",
               "populations:",
               "  - {id: SAF, dataset: ADSL, where: !r SAFFL == \"Y\"}",
               "  - {id: SAFX, dataset: ADSLX, where: !r SAFFL == \"Y\"}"),
             file.path(d, "data.yml"))
  rep <- function(id, pop, from) {
    writeLines(c(paste0("id: ", id), "kind: table", "template: {name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]}",
                 "data:", paste0("  - {id: sub, from: ", from, ", population: ", pop, "}"),
                 "  - {id: ae, from: ADAE, subjects_in: sub}", "content: []"),
               file.path(d, "outputs", paste0(id, ".yml")))
  }
  rep("T-1", "SAF", "ADSL")
  rep("T-2", "SAFX", "ADSLX")
  rep("T-3", "SAF", "ADSLX")
  copy_series_templates(d, series = "tflspec_v1")
  ad <- tfl_sheets_from_yaml(d)$ard$analysis_data
  pop_of <- function(out, id) ad$population_id[ad$output_id == out & ad$data_id == id]
  # ADSL as before; the population's own dataset takes it too
  expect_identical(pop_of("T-1", "sub"), "SAF")
  expect_identical(pop_of("T-2", "sub"), "SAFX")
  # a subject-level dataset that is not the set's dataset: its set as written
  expect_identical(pop_of("T-3", "sub"), "SAF")
  # a record-level definition keeps its subjects: no set of its own
  expect_true(is.na(pop_of("T-2", "ae")))
  # the helpers: the datasets a subjects definition reads
  pops <- list(list(id = "SAFX", dataset = "ADSLX"), list(id = "SAF", dataset = "ADSL"))
  expect_identical(tflspec:::.pop_from(pops, "SAFX"), c("ADSL", "ADSLX"))
  expect_identical(tflspec:::.pop_from(pops, NA_character_), "ADSL")
  a <- list(id = "x", from = "ADSLX")
  expect_identical(tflspec:::.entry_pop_inject(a, "SAFX", c("ADSL", "ADSLX"))$population, "SAFX")
  expect_null(tflspec:::.entry_pop_inject(a, "SAFX")$population)
  expect_null(tflspec:::.entry_pop_strip(c(a, population = "SAFX"), "SAFX", c("ADSL", "ADSLX"))$population)
})

test_that("YAML -> sheets -> YAML keeps data: of the sample report, its set moved onto its rows (A2-T)", {
  skip_if_not_installed("openxlsx")
  d0 <- system.file("extdata", "spec-yaml", package = "tflspec")
  d <- tempfile("dr-rt-")
  to <- tempfile("dr-rt-back-")
  on.exit(unlink(c(d, to), recursive = TRUE))
  dir.create(d)
  file.copy(d0, d, recursive = TRUE)
  d <- file.path(d, "spec-yaml")
  f <- file.path(d, "outputs", "T-14-1-1.yml")
  o0 <- tfl_read_output(f)
  expect_identical(tfl_report_set(o0), "SAF")
  expect_identical(vapply(o0$ard$analysis_data, function(e) e$id, ""), "adsl_sub")
  copy_series_templates(d, series = "tflspec_v1")
  sh <- tfl_sheets_from_yaml(d)
  # the subjects definition carries the report's set in the ARD's sheet ...
  ad <- sh$ard$analysis_data
  expect_identical(ad$population_id[ad$output_id == "T-14-1-1"], "SAF")
  copy_series_templates(to, series = "tflspec_v1")
  tfl_yaml_from_sheets(sh, to, overwrite = TRUE)
  back <- tfl_read_output(file.path(to, "spec", "outputs", "T-14-1-1.yml"))
  # (the set on the subjects row, as the sheet has it)
  expect_identical(back$ard$analysis_data[[1L]]$population, "SAF")
  expect_identical(tfl_report_set(back), "SAF")
  txt <- readLines(file.path(to, "spec", "outputs", "T-14-1-1.yml"))
  expect_false(any(grepl("^common:", txt)))
  expect_true(any(grepl("^data:", txt)))
  expect_false(any(grepl("analysis_data|^population:", txt)))
})

test_that("a template report written as a code SPEC: its set on the subjects definition (A2-T)", {
  d <- system.file("extdata", "spec-yaml", package = "tflspec")
  s <- tfl_read_study_spec(d)
  o <- tfl_set_report_set(tfl_output("T-9", "table",
                  template = list(name = "demog", by = "TRT01A", continuous = "AGE")), "SAF")
  b <- tfl_template_to_spec(o, s)
  expect_null(b$common$population)
  ad <- b$ard$analysis_data
  subj <- Filter(function(e) identical(toupper(e$from), "ADSL") && is.null(e$subjects_in) && is.null(e$code), ad)
  expect_true(length(subj) >= 1L)
  expect_true(all(vapply(subj, function(e) identical(e$population, "SAF"), NA)))
  expect_identical(tfl_report_set(b), "SAF")
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f))
  tfl_write_output(b, f)
  txt <- readLines(f)
  expect_true("data:" %in% txt)
  expect_false(any(grepl("analysis_data", txt)))
  expect_identical(tfl_report_set(tfl_read_output(f)), "SAF")
})

test_that("tokens: OUTPUT_POPULATION is the text {OUTPUT_POPULATION} prints", {
  o <- spec_output("table", "T-1", tokens = list(OUTPUT_POPULATION = "All subjects"))
  expect_identical(unname(tfl_report_tokens(o)["OUTPUT_POPULATION"]), "All subjects")
  o2 <- tfl_set_report_set(spec_output("table", "T-1", tokens = list(OUTPUT_POPULATION = "The safety set")), "SAF")
  expect_identical(unname(tfl_report_tokens(o2)["OUTPUT_POPULATION"]), "The safety set")
  expect_null(tflspec:::.page_own_tokens(spec_output("table", "T-1"))$OUTPUT_POPULATION)
})

# (DP-2: place pending, see S1)
test_that("a table's rework steps are the content's rework: item; the old places stop", {
  f <- dr_write(c("id: T-1", "kind: table", "template: {name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]}",
                  "data:", "  - {id: adsl_sub, from: ADSL, population: SAF}",
                  "content:", "  - rework: {source: ard, object: ard, steps: [{step: code, code: !r 'data <- data'}]}",
                  "  - table_plan: {cols: TRT01A}"))
  o <- tfl_read_output(f)
  expect_identical(o$data$source, "ard")
  expect_length(o$data$steps, 1L)
  expect_identical(vapply(o$content, function(it) it$fn, ""), "table_plan")
  out <- tempfile(fileext = ".yml")
  on.exit(unlink(c(f, out)), add = TRUE)
  tfl_write_output(o, out)
  txt <- readLines(out)
  expect_true(any(grepl("^  - rework:", txt)))
  expect_false(any(grepl("^  data:", txt)))
  expect_identical(tfl_read_output(out)$data, o$data)
  expect_identical(tfl_read_output(out)$content, o$content)
  # under `analysis: data:` or `analysis: analysis_data:` a table's rework map stops
  for (ard in list(c("analysis:", "  data: {source: ard, object: ard, steps: []}"),
                   c("analysis:", "  analysis_data: {source: ard, object: x}"),
                   "data: {source: ard, object: x}")) {
    g <- dr_write(c("id: T-1", "kind: table", "template: {name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]}", ard, "content: []"))
    expect_error(tfl_read_output(g), "write them under `content: rework:`", fixed = TRUE)
    unlink(g)
  }
})

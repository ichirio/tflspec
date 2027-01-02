# The ARD program and the fingerprint of a report that reads a variable the
# study has a list of in spec/defaults.yml (spec 2-3-11-4 to 2-3-11-6, 3-3-3):
# the list is taken by the variable's name, unless the report defines the
# variable itself.  Fictional data only: the package's adsl (Drug X = 1,
# Control = 2; the data's own order Drug X, Control).

scl_study <- function(lists = c("  TRT01A:", "    - {value: Control, label: Study Comparator}",
                                 "    - {value: Drug X, label: Study Active}")) {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- file.path(tempfile("scl"), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  haven::write_xpt(tflspec:::.ai_chr(tflspec::adsl), file.path(d, "adam", "adsl.xpt"))
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "SCL-1"))
  copy_series_templates(d, series = "tflspec_v1")
  if (length(lists)) writeLines(c("codelists:", lists), file.path(d, "spec", "defaults.yml"))
  writeLines(c("outputs:", "  - id: T-1", "    kind: table", "    label: A report"), file.path(d, "spec", "toc.yml"))
  d
}

scl_table <- function(d, levels = NULL, codelists = NULL) {
  writeLines(c(
    "spec_version: 3", "id: T-1", "kind: table", "label: Race by arm",
    "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_table]}",
    "data:", paste0("  - {id: adsl_sub, from: ADSL, population: SAF", if (length(levels)) paste0(", levels: ", levels), "}"),
    if (length(codelists)) c("codelists:", paste0("  ", codelists)),
    "analysis:",
    "  - {id: BIGN, method: cards::ard_tabulate, data: adsl_sub, variables: [TRT01A]}",
    "  - {id: CAT, method: cards::ard_tabulate, data: adsl_sub, by: [TRT01A], variables: [RACE]}",
    "content:",
    "  - table_plan: {cols: TRT01A, rows: {group: variable}}",
    "  - plan_cells: {categorical: '{n}'}"), file.path(d, "spec", "outputs", "T-1.yml"))
}

scl_levels <- function(d, var = "TRT01A", id = "T-1") {
  old <- setwd(d)
  on.exit(setwd(old), add = TRUE)
  st <- tfl_read_study_spec(d)
  ard <- suppressWarnings(suppressMessages(tfl_build_ard(st, d, output_id = id, save = FALSE)))
  ard <- ard[ard$output_id %in% id, , drop = FALSE]
  col <- if (var == "TRT01A") "group1_level" else "variable_level"
  lv <- unique(unlist(lapply(ard[[col]][if (var == "TRT01A") TRUE else ard$variable %in% var], as.character)))
  lv
}

scl_code <- function(d, id = "T-1") {
  old <- setwd(d)
  on.exit(setwd(old), add = TRUE)
  st <- tfl_read_study_spec(d)
  paste(suppressWarnings(tfl_ard_code(st, output_id = id, part = "data")), collapse = "\n")
}

scl_hash <- function(d, id = "T-1") {
  old <- setwd(d)
  on.exit(setwd(old), add = TRUE)
  st <- tfl_read_study_spec(d)
  x <- suppressWarnings(tflspec:::.ard_spec_of_output(tfl_read_outputs(d)[[id]], st))
  tfl_ard_spec_hash(x$spec, id, d, x$codelists)
}

test_that("a study list orders the columns of a report that does not define them (SR1546)", {
  d <- scl_study()
  on.exit(unlink(dirname(d), recursive = TRUE))
  scl_table(d)
  expect_identical(scl_levels(d), c("Control", "Drug X"))
})

test_that("the ARD program writes the list and set_study_levels(), not set_levels()", {
  d <- scl_study()
  on.exit(unlink(dirname(d), recursive = TRUE))
  scl_table(d)
  code <- scl_code(d)
  expect_match(code, "cl_trt01a <- c(", fixed = TRUE)
  expect_match(code, "set_study_levels(TRT01A = cl_trt01a)", fixed = TRUE)
  expect_false(grepl("set_levels(", code, fixed = TRUE))
  expect_match(code, "spec/defaults.yml", fixed = TRUE)
})

test_that("a study with no list of that name keeps its program and its fingerprint", {
  d <- scl_study(lists = character())
  on.exit(unlink(dirname(d), recursive = TRUE))
  scl_table(d)
  code <- scl_code(d)
  expect_false(grepl("set_study_levels", code, fixed = TRUE))
  expect_false(grepl("cl_trt01a", code, fixed = TRUE))
  expect_identical(scl_levels(d), c("Drug X", "Control"))
  h0 <- scl_hash(d)
  d2 <- scl_study(lists = c("  SOMETHING_ELSE:", "    - {value: a, label: A}"))
  on.exit(unlink(dirname(d2), recursive = TRUE), add = TRUE)
  scl_table(d2)
  expect_identical(scl_hash(d2), h0)
})

test_that("a data row's levels: the report defines the variable: no study list is taken (SR1200)", {
  d <- scl_study()
  on.exit(unlink(dirname(d), recursive = TRUE))
  scl_table(d, levels = "{TRT01A: [Drug X, Control]}")
  expect_false(grepl("cl_trt01a", scl_code(d), fixed = TRUE))
  expect_identical(scl_levels(d), c("Drug X", "Control"))
})

test_that("a value the list lacks does not stop the ARD: it comes after the listed ones", {
  d <- scl_study(lists = c("  TRT01A:", "    - {value: Control, label: Study Comparator}"))
  on.exit(unlink(dirname(d), recursive = TRUE))
  scl_table(d)
  expect_identical(scl_levels(d), c("Control", "Drug X"))
  # a text variable of the report's rows too (races alphabetical after the listed one)
  d2 <- scl_study(lists = c("  RACE:", "    - {value: WHITE, label: Study White}"))
  on.exit(unlink(dirname(d2), recursive = TRUE), add = TRUE)
  scl_table(d2)
  expect_identical(scl_levels(d2, "RACE"), c("WHITE", "ASIAN", "BLACK OR AFRICAN AMERICAN", "OTHER"))
})

test_that("a listed arm with no subject is a column of N = 0", {
  d <- scl_study(lists = c("  TRT01A:", "    - {value: Control, label: C}", "    - {value: Placebo, label: P}",
                           "    - {value: Drug X, label: D}"))
  on.exit(unlink(dirname(d), recursive = TRUE))
  scl_table(d)
  expect_identical(scl_levels(d), c("Control", "Placebo", "Drug X"))
})

test_that("a list with none of the data's values is not applied", {
  d <- scl_study(lists = c("  TRT01A:", "    - {value: Alpha, label: A}", "    - {value: Beta, label: B}"))
  on.exit(unlink(dirname(d), recursive = TRUE))
  scl_table(d)
  expect_identical(scl_levels(d), c("Drug X", "Control"))
})

test_that("the fingerprint follows the list's order and its open use, not its labels (SR1546)", {
  d <- scl_study(); on.exit(unlink(dirname(d), recursive = TRUE))
  scl_table(d)
  h <- scl_hash(d)
  dl <- scl_study(c("  TRT01A:", "    - {value: Control, label: Other words}", "    - {value: Drug X, label: Others}"))
  on.exit(unlink(dirname(dl), recursive = TRUE), add = TRUE)
  scl_table(dl)
  expect_identical(scl_hash(dl), h)
  do <- scl_study(c("  TRT01A:", "    - {value: Drug X, label: Study Active}", "    - {value: Control, label: Study Comparator}"))
  on.exit(unlink(dirname(do), recursive = TRUE), add = TRUE)
  scl_table(do)
  expect_false(identical(scl_hash(do), h))
  # the same list written as the report's own: the ARD is the same, the fingerprint is not
  dr <- scl_study(); on.exit(unlink(dirname(dr), recursive = TRUE), add = TRUE)
  scl_table(dr, codelists = c("TRT01A: {list: TRT01A}"))
  expect_false(identical(scl_hash(dr), h))
})

scl_table_by <- function(d) {
  writeLines(c(
    "spec_version: 3", "id: T-1", "kind: table", "label: Sex by race and arm",
    "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_table]}",
    "data:", "  - {id: adsl_sub, from: ADSL, population: SAF}",
    "analysis:",
    "  - {id: BIGN, method: cards::ard_tabulate, data: adsl_sub, variables: [TRT01A]}",
    "  - {id: CAT, method: cards::ard_tabulate, data: adsl_sub, by: [TRT01A, RACE], variables: [SEX]}",
    "content:",
    "  - table_plan: {cols: TRT01A, rows: {group: variable}}",
    "  - plan_cells: {categorical: '{n}'}"), file.path(d, "spec", "outputs", "T-1.yml"))
}

test_that("a listed value with no record is a row of a category (0), no row of an item, a visit or a split (SR1548)", {
  lists <- c("  RACE:", "    - {value: WHITE, label: Study White}", "    - {value: NATIVE, label: Study Native}",
             "    - {value: ASIAN, label: Study Asian}")
  d <- scl_study(lists = lists)
  on.exit(unlink(dirname(d), recursive = TRUE))
  scl_table(d)
  # (RACE is the variable the rows count: the listed value no record has stays, with 0)
  expect_false(grepl("drop_empty", scl_code(d), fixed = TRUE))
  expect_true("NATIVE" %in% scl_levels(d, "RACE"))
  d2 <- scl_study(lists = lists)
  on.exit(unlink(dirname(d2), recursive = TRUE), add = TRUE)
  scl_table_by(d2)
  # (RACE only splits the counts: its listed value no record has is no level)
  expect_match(scl_code(d2), "drop_study_levels(\"RACE\")", fixed = TRUE)
  expect_false("NATIVE" %in% scl_levels(d2, "RACE"))
})

test_that("a table shows the study's labels of a variable the report did not define, and N = 0 and 0 rows for the listed (SR1546, SR1548)", {
  d <- scl_study(lists = c("  TRT01A:", "    - {value: Control, label: Study Comparator}",
                           "    - {value: Placebo, label: Study Placebo}", "    - {value: Drug X, label: Study Active}",
                           "  RACE:", "    - {value: WHITE, label: Study White}", "    - {value: NATIVE, label: Study Native}"))
  on.exit(unlink(dirname(d), recursive = TRUE))
  scl_table(d)
  old <- setwd(d)
  on.exit(setwd(old), add = TRUE)
  st <- tfl_read_study_spec(d)
  code <- paste(tfl_content_code(suppressWarnings(tfl_resolve_output(tfl_read_output(file.path(d, "spec", "outputs", "T-1.yml")), st))), collapse = "\n")
  expect_match(code, "plan_labels(", fixed = TRUE)
  expect_match(code, "Control = \"Study Comparator\"", fixed = TRUE)
  expect_match(code, "NATIVE = \"Study Native\"", fixed = TRUE)
  f <- suppressWarnings(suppressMessages(tfl_run_output("T-1", dir = d)))
  rtf <- paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect_match(rtf, "Study Placebo", fixed = TRUE)
  expect_match(rtf, "(N=0)", fixed = TRUE)
  expect_match(rtf, "Study Native", fixed = TRUE)
  # (the listed first, a value the list lacks after them)
  expect_lt(regexpr("Study White", rtf, fixed = TRUE), regexpr("BLACK OR AFRICAN AMERICAN", rtf, fixed = TRUE))
})

test_that("tfl_check_spec(adam =) warns of a value the list lacks and notes a list with none of the data's (SR1547)", {
  skip_if_not_installed("haven")
  d <- scl_study(lists = c("  RACE:", "    - {value: WHITE, label: Study White}"))
  on.exit(unlink(dirname(d), recursive = TRUE))
  scl_table(d)
  r <- suppressWarnings(suppressMessages(tfl_check_spec(d, adam = TRUE)))
  r <- r[r$item %in% "codelists" & r$part %in% "content", , drop = FALSE]
  expect_identical(r$level, "warning")
  expect_match(r$message, "RACE: the data have \"ASIAN\", \"BLACK OR AFRICAN AMERICAN\", \"OTHER\" that the study's code list RACE", fixed = TRUE)
  d2 <- scl_study(lists = c("  RACE:", "    - {value: Alpha, label: A}", "    - {value: Beta, label: B}"))
  on.exit(unlink(dirname(d2), recursive = TRUE), add = TRUE)
  scl_table(d2)
  r2 <- suppressWarnings(suppressMessages(tfl_check_spec(d2, adam = TRUE)))
  r2 <- r2[r2$item %in% "codelists" & r2$part %in% "content", , drop = FALSE]
  expect_identical(r2$level, "note")
  expect_match(r2$message, "has none of the data's values", fixed = TRUE)
  d3 <- scl_study(lists = c("  RACE:", "    - {value: WHITE, label: W}", "    - {value: ASIAN, label: A}",
                            "    - {value: BLACK OR AFRICAN AMERICAN, label: B}", "    - {value: OTHER, label: O}"))
  on.exit(unlink(dirname(d3), recursive = TRUE), add = TRUE)
  scl_table(d3)
  r3 <- suppressWarnings(suppressMessages(tfl_check_spec(d3, adam = TRUE)))
  expect_false(any(r3$item %in% "codelists" & r3$part %in% "content"))
})

test_that("a data made from another by a call (`then`) reads the study's list too: the set keeps its list step", {
  d <- scl_study()
  on.exit(unlink(dirname(d), recursive = TRUE))
  writeLines(c(
    "spec_version: 3", "id: T-1", "kind: table", "label: Race by arm",
    "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_table]}",
    "data:", "  - {id: adsl_sub, from: ADSL, population: SAF, then: 'status_levels()'}",
    "analysis:",
    "  - {id: BIGN, method: cards::ard_tabulate, data: adsl_sub, variables: [TRT01A]}",
    "  - {id: CAT, method: cards::ard_tabulate, data: adsl_sub, by: [TRT01A], variables: [RACE]}",
    "content:",
    "  - table_plan: {cols: TRT01A, rows: {group: variable}}",
    "  - plan_cells: {categorical: '{n}'}"), file.path(d, "spec", "outputs", "T-1.yml"))
  code <- scl_code(d)
  # (the subjects' set, then the call on it: the list is put on the set, which the call reads)
  expect_match(code, "adsl_sub <- status_levels(adsl_sub2)", fixed = TRUE)
  expect_match(code, "set_study_levels(TRT01A = cl_trt01a)", fixed = TRUE)
})

scl_listing <- function(d) {
  writeLines(c(
    "spec_version: 3", "id: T-1", "kind: listing", "label: Subjects",
    "template:", "  name: tflspec_v1/l_records", "  from: ADSL", "  population: SAF",
    "  columns: [{vars: [USUBJID]}, {vars: [TRT01A]}, {vars: [RACE]}]", "  sort: [TRT01A, RACE, USUBJID]"),
    file.path(d, "spec", "outputs", "T-1.yml"))
}

scl_figure <- function(d, analysis = FALSE) {
  writeLines(c(
    "spec_version: 3", "id: T-1", "kind: figure", "label: Age by arm",
    "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_figure]}",
    "data:", "  - {id: adsl_sub, from: ADSL, population: SAF}",
    if (analysis) c("analysis:", "  - {id: CONT, method: cards::ard_summary, data: adsl_sub, by: [TRT01A], variables: [AGE]}"),
    "content:", "  - ggplot: {data: adsl_sub, mapping: {x: TRT01A, y: AGE}}", "  - geom_boxplot: {}"),
    file.path(d, "spec", "outputs", "T-1.yml"))
}

# the study's lists for the listing and the figure: the arms reversed (with a
# listed arm nobody has), one race only: the others are values the list lacks
scl_both <- c("  TRT01A:", "    - {value: Control, label: Study Comparator}", "    - {value: Placebo}",
              "    - {value: Drug X, label: Study Active}", "  RACE:", "    - {value: WHITE, label: Study White}")

test_that("SR1546 SR1547 a listing sorts by the study's lists; a value a list lacks does not stop it", {
  d <- scl_study(lists = scl_both)
  on.exit(unlink(dirname(d), recursive = TRUE))
  scl_listing(d)
  old <- setwd(d)
  on.exit(setwd(old), add = TRUE)
  st <- tfl_read_study_spec(d)
  ro <- tfl_resolve_output(tfl_read_outputs(d)[["T-1"]], st)
  recs <- as.data.frame(tflspec:::.listing_data_of(ro, st, d))
  expect_identical(levels(droplevels(recs$TRT01A)), c("Control", "Drug X"))
  expect_identical(levels(recs$RACE)[1L], "WHITE")
  expect_false(anyNA(recs$RACE))
  code <- paste(tfl_content_code(ro, study = st), collapse = "\n")
  expect_match(code, "set_study_levels(", fixed = TRUE)
  expect_false(grepl("set_levels(", code, fixed = TRUE))
  r <- suppressWarnings(suppressMessages(tfl_check_spec(d, adam = TRUE)))
  r <- r[r$item %in% "codelists" & r$part %in% "content", , drop = FALSE]
  expect_identical(r$level, "warning")
  expect_match(r$message, "RACE: the data have", fixed = TRUE)
})

test_that("SR1546 a figure's axis takes the study's order, and its program does not stop at a value the list lacks", {
  skip_if_not_installed("ggplot2")
  # (drawn from the data alone, and with an analysis of its own)
  for (analysis in c(FALSE, TRUE)) {
    d <- scl_study(lists = c("  TRT01A:", "    - {value: Control, label: Study Comparator}"))
    on.exit(unlink(dirname(d), recursive = TRUE), add = TRUE)
    scl_figure(d, analysis)
    old <- setwd(d)
    st <- tfl_read_study_spec(d)
    p <- suppressWarnings(suppressMessages(tflspec:::.output_build_content(tfl_read_outputs(d)[["T-1"]], st)))
    x <- ggplot2::ggplot_build(p)$layout$panel_params[[1L]]$x
    expect_identical(as.character(x$get_breaks()), c("Control", "Drug X"))
    expect_true(file.exists(suppressWarnings(suppressMessages(tfl_run_output("T-1", dir = d)))))
    setwd(old)
  }
})

test_that("SR1547 the sentences of the study's lists are fixed templates with their values, at most five of them", {
  skip_if_not_installed("haven")
  d <- scl_study(lists = c("  RACE:", "    - {value: WHITE, label: Study White}"))
  on.exit(unlink(dirname(d), recursive = TRUE))
  scl_table(d)
  f <- suppressWarnings(suppressMessages(tfl_check_findings(d, data = TRUE)))
  f <- f[f$rule %in% "K31", , drop = FALSE]
  expect_identical(f$template, tflspec:::.check_sentences[["K31_unlisted"]])
  expect_identical(f$args[[1L]], c("RACE", "\"ASIAN\", \"BLACK OR AFRICAN AMERICAN\", \"OTHER\"", "RACE"))
  # (more than five: five and "and others")
  d2 <- scl_study(lists = c("  USUBJID:", "    - {value: Alpha, label: A}"))
  on.exit(unlink(dirname(d2), recursive = TRUE), add = TRUE)
  scl_listing(d2)
  f2 <- suppressWarnings(suppressMessages(tfl_check_findings(d2, data = TRUE)))
  f2 <- f2[f2$rule %in% "K31", , drop = FALSE]
  expect_identical(f2$template, tflspec:::.check_sentences[["K31_none_more"]])
  expect_length(strsplit(f2$args[[1L]][3L], ", ", fixed = TRUE)[[1L]], 5L)
  # (a break in this check is said as a check that could not be made)
  testthat::local_mocked_bindings(.open_lists_report = function(...) stop("boom in the lists"), .package = "tflspec")
  p <- suppressWarnings(suppressMessages(tfl_check_spec(d, adam = TRUE)))
  n <- p[p$item %in% "not checked", , drop = FALSE]
  expect_identical(n$level, "note")
  expect_match(n$message, "(not a fault of the report): boom in the lists", fixed = TRUE)
})

test_that("SR1547 a value's line break is written as a space where a sentence quotes it", {
  expect_identical(.where_values_text(c("Bitten\nby dog", "Rash\r\nafter soap", "Cough")),
                   "\"Bitten by dog\", \"Rash after soap\", \"Cough\"")
})

test_that("SR1546 a numeric variable with a list of its name is left alone", {
  d <- scl_study(lists = c("  TRT01AN:", "    - {value: '2', label: Two}", "    - {value: '1', label: One}"))
  on.exit(unlink(dirname(d), recursive = TRUE))
  writeLines(c(
    "spec_version: 3", "id: T-1", "kind: table", "label: Sex by arm number",
    "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_table]}",
    "data:", "  - {id: adsl_sub, from: ADSL, population: SAF}",
    "analysis:",
    "  - {id: BIGN, method: cards::ard_tabulate, data: adsl_sub, variables: [TRT01AN]}",
    "  - {id: CAT, method: cards::ard_tabulate, data: adsl_sub, by: [TRT01AN], variables: [SEX]}",
    "content:",
    "  - table_plan: {cols: TRT01AN, rows: {group: variable}}",
    "  - plan_cells: {categorical: '{n}'}"), file.path(d, "spec", "outputs", "T-1.yml"))
  expect_identical(scl_levels(d, "TRT01A"), c("1", "2"))
  r <- suppressWarnings(suppressMessages(tfl_check_spec(d, adam = TRUE)))
  expect_false(any(r$item %in% "codelists" & r$part %in% "content"))
  # (nor are its labels put on the codes)
  old <- setwd(d)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  f <- suppressWarnings(suppressMessages(tfl_run_output("T-1", dir = d)))
  rtf <- paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect_false(grepl("Two|One", rtf))
})

test_that("SR1546 the types of a dataset are read once while its file is as it was", {
  d <- scl_study(lists = c("  TRT01AN:", "    - {value: '2', label: Two}", "    - {value: '1', label: One}"))
  on.exit(unlink(dirname(d), recursive = TRUE))
  scl_table(d)
  old <- setwd(d)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  st <- tfl_read_study_spec(d)
  o <- tfl_read_outputs(d)[["T-1"]]
  o$ard$analyses[[2L]]$by <- "TRT01AN"
  reads <- 0L
  was <- tflspec:::.data_types_read
  testthat::local_mocked_bindings(.data_types_read = function(path) { reads <<- reads + 1L; was(path) },
                                  .package = "tflspec")
  for (i in 1:3) ro <- suppressWarnings(tfl_resolve_output(o, st))
  expect_identical(reads, 1L)
  expect_null(ro$codelists$TRT01AN)
  # (the file written again: read again)
  haven::write_xpt(utils::head(tflspec:::.ai_chr(tflspec::adsl), 5L), file.path(d, "adam", "adsl.xpt"))
  ro <- suppressWarnings(tfl_resolve_output(o, st))
  expect_identical(reads, 2L)
})

test_that("the types of a parquet dataset are those of the whole file, without its rows", {
  skip_if_not_installed("arrow")
  f <- tempfile(fileext = ".parquet")
  on.exit(unlink(f))
  arrow::write_parquet(data.frame(a = 1:3, b = c("x", "y", "z"), c = c(1.5, 2, 3)), f)
  expect_identical(nrow(tflspec:::.data_types_read(f)), 0L)
  expect_identical(tflspec:::.data_numeric_cols(f), c("a", "c"))
})

test_that("SR1546 a caller that knows a table's columns has the same rows, with no report resolved again", {
  skip_if_not_installed("haven")
  d <- scl_study(lists = c("  TRT01A:", "    - {value: Control, label: Study Comparator}",
                           "  RACE:", "    - {value: WHITE, label: Study White}", "    - {value: NATIVE, label: Study Native}"))
  on.exit(unlink(dirname(d), recursive = TRUE))
  scl_table_by(d)
  old <- setwd(d)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  st <- tfl_read_study_spec(d)
  outs <- tfl_read_outputs(d)
  sp <- suppressWarnings(suppressMessages(tflspec:::.ard_spec_of_output(outs[["T-1"]], st)))
  cols <- list(`T-1` = tflspec:::.header_n_cols(suppressWarnings(tfl_resolve_output(outs[["T-1"]], st))$content))
  rows <- tfl_sheets_from_spec(st, outs, templates = "expand")$table$codelists
  one <- suppressWarnings(tflspec:::.report_codelists(st, outs, rows, spec = sp$spec))
  testthat::local_mocked_bindings(tfl_resolve_output = function(...) stop("resolved again"), .package = "tflspec")
  two <- tflspec:::.report_codelists(st, outs, rows, spec = sp$spec, header_cols = cols)
  expect_identical(structure(two, asked = NULL), structure(one, asked = NULL))
  expect_setequal(one$variable[one$open %in% TRUE], c("TRT01A", "RACE"))
  expect_true(all(one$drop_empty[one$variable == "RACE"]))
})

test_that("only the report that reads the variable is outdated when the study's list changes (SR1546)", {
  lists <- function(a, b) c("  RACE:", sprintf("    - {value: %s, label: %s}", c(a, b), c(a, b)))
  made <- function(l) {
    d <- scl_study(lists = l)
    scl_table(d)
    writeLines(c(
      "spec_version: 3", "id: T-2", "kind: table", "label: Sex by arm",
      "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_table]}",
      "data:", "  - {id: adsl_sub, from: ADSL, population: SAF}",
      "analysis:",
      "  - {id: BIGN, method: cards::ard_tabulate, data: adsl_sub, variables: [TRT01A]}",
      "  - {id: CAT, method: cards::ard_tabulate, data: adsl_sub, by: [TRT01A], variables: [SEX]}",
      "content:",
      "  - table_plan: {cols: TRT01A, rows: {group: variable}}",
      "  - plan_cells: {categorical: '{n}'}"), file.path(d, "spec", "outputs", "T-2.yml"))
    writeLines(c("outputs:", "  - {id: T-1, kind: table, label: A}", "  - {id: T-2, kind: table, label: B}"),
               file.path(d, "spec", "toc.yml"))
    d
  }
  d <- made(lists("WHITE", "ASIAN"))
  d2 <- made(lists("ASIAN", "WHITE"))
  on.exit(unlink(dirname(c(d, d2)), recursive = TRUE))
  expect_false(identical(scl_hash(d2, "T-1"), scl_hash(d, "T-1")))
  expect_identical(scl_hash(d2, "T-2"), scl_hash(d, "T-2"))
})

test_that("a by-visit table: a listed item or visit with no record is no page and no row, a listed arm with none its column (SR1548)", {
  bds_skip()
  d <- tempfile("sclbv")
  on.exit(unlink(d, recursive = TRUE))
  suppressMessages(bds_study(d))
  cl <- function(v, value, label) c(paste0("  ", v, ":"), sprintf("    - {value: %s, label: %s}", value, label))
  writeLines(c("codelists:",
               cl("TRT01A", c("Control", "Placebo", "Drug X"), c("Study Comparator", "Study Placebo", "Study Active")),
               cl("PARAMCD", c("WEIGHT", "PULSE", "SYSBP"), c("Study Weight", "Study Pulse", "Study Pressure")),
               cl("AVISIT", c("BASELINE", "CYCLE 9 DAY 1", "CYCLE 2 DAY 1", "CYCLE 3 DAY 1"),
                  c("Study Baseline", "Study Never", "Study Second", "Study Third"))),
             file.path(d, "spec", "defaults.yml"))
  writeLines(c("outputs:", "  - {id: T-1, kind: table, label: By visit}"), file.path(d, "spec", "toc.yml"))
  old <- setwd(d)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  r <- suppressWarnings(bds_run(d, "T-1", c(
    "spec_version: 3", "id: T-1", "kind: table", "label: By visit", "template:", "  name: tflspec_v1/t_by_visit",
    "  population: SAF", "  from: ADVS", "  param: [SYSBP, WEIGHT]", "  by: [TRT01A]")))
  rtf <- paste(readLines(r$rtf, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  at <- function(x) regexpr(x, rtf, fixed = TRUE)[[1L]]
  expect_false(grepl("Study Pulse|PULSE|Study Never|CYCLE 9 DAY 1", rtf))
  expect_gt(at("Study Weight"), 0)
  expect_lt(at("Study Weight"), at("Study Pressure"))
  expect_gt(at("Study Placebo"), 0)
  expect_match(rtf, "(N=0)", fixed = TRUE)
  expect_gt(at("Study Baseline"), 0)
  expect_lt(at("Study Baseline"), at("Study Second"))
  # (a step the report adds after the data's keys takes a test's records away: no page for it either)
  r <- suppressWarnings(bds_run(d, "T-1", c(
    "spec_version: 3", "id: T-1", "kind: table", "label: By visit", "template:", "  name: tflspec_v1/t_by_visit",
    "  population: SAF", "  from: ADVS", "  param: [SYSBP, WEIGHT]", "  by: [TRT01A]",
    "data:", "  - {id: rec_sub, then: 'dplyr::filter(PARAMCD != \"WEIGHT\")'}")))
  rtf <- paste(readLines(r$rtf, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect_match(rtf, "Study Pressure", fixed = TRUE)
  expect_false(grepl("Study Weight", rtf, fixed = TRUE))
  # (a listed arm with no subject keeps its column, N = 0: only the item's level goes)
  expect_match(rtf, "Study Placebo", fixed = TRUE)
  expect_match(rtf, "(N=0)", fixed = TRUE)
})

test_that("tfl_check_spec(adam =): a listing is checked on the rows it shows, not the whole dataset (SR1547)", {
  d <- scl_study(lists = c("  RACE:", "    - {value: WHITE, label: Study White}"))
  on.exit(unlink(dirname(d), recursive = TRUE))
  scl_listing(d)
  cat("  subject_where: !r RACE == \"WHITE\"\n", file = file.path(d, "spec", "outputs", "T-1.yml"), append = TRUE)
  r <- suppressWarnings(suppressMessages(tfl_check_spec(d, adam = TRUE)))
  expect_false(any(r$item %in% "codelists" & r$part %in% "content"))
})

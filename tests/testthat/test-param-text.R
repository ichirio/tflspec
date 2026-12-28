# SR1549: a value of PARAMCD that no code list labels is shown as the text of PARAM that goes
# with it in the records; a code with two or more texts stays a code.  The text is read when
# the report runs; the ARD holds the codes as ever.  Fictional data only (the package's).

pt_codes <- c("ALT", "AST", "BILI")
pt_text <- function(code) unique(tflspec::adlb$PARAM[tflspec::adlb$PARAMCD == code])

# a study of adsl and adlb; `adlb`: a change of the data; `lists`: defaults.yml's codelists
pt_study <- function(lists = character(), adlb = identity, more = character()) {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  d <- file.path(tempfile("pt"), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  haven::write_xpt(tflspec:::.ai_chr(tflspec::adsl), file.path(d, "adam", "adsl.xpt"))
  haven::write_xpt(adlb(tflspec:::.ai_chr(tflspec::adlb)), file.path(d, "adam", "adlb.xpt"))
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "PT-1"))
  copy_series_templates(d, series = "tflspec_v1")
  if (length(lists)) writeLines(c("codelists:", lists), file.path(d, "spec", "defaults.yml"))
  writeLines(c("outputs:", "  - id: T-1", "    kind: table", "    label: A report"), file.path(d, "spec", "toc.yml"))
  writeLines(c("id: T-1", "kind: table", "label: Laboratory by visit", "template:",
               "  name: tflspec_v1/t_by_visit", "  from: ADLB", "  population: SAF",
               paste0("  param: [", paste(pt_codes, collapse = ", "), "]"), "  by: [TRT01A]", more),
             file.path(d, "spec", "outputs", "T-1.yml"))
  d
}

pt_quiet <- function(x) suppressWarnings(suppressMessages(x))

# the report's RTF made in this session, as text
pt_rtf <- function(d) {
  f <- pt_quiet(tfl_run_output("T-1", dir = d))
  paste(readLines(f, warn = FALSE), collapse = "\n")
}

# the headings of the pages, "Parameter: <what is shown>"
pt_shown <- function(rtf) {
  x <- regmatches(rtf, gregexpr("Parameter: [^\\\\}]+", rtf))[[1L]]
  unique(trimws(sub("^Parameter: ", "", x)))
}

pt_code <- function(d) {
  withr::local_dir(d)
  st <- tfl_read_study_spec(".")
  o <- tfl_read_outputs(".")[["T-1"]]
  paste(pt_quiet(tfl_content_code(tfl_resolve_output(o, st))), collapse = "\n")
}

# the report's content as a program of the study runs it: its setup and helpers, the ARD from
# its file, in a child R that never loads tflspec; the RTF's text and what the child printed
pt_child <- function(d, before = character()) {
  withr::local_envvar(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
  code <- pt_code(d)
  withr::local_dir(d)
  st <- tfl_read_study_spec(".")
  ard <- pt_quiet(tfl_build_ard(st, ".", output_id = "T-1", save = FALSE))
  saveRDS(ard[ard$output_id %in% "T-1", , drop = FALSE], "ard.rds")
  dir.create("programs", showWarnings = FALSE)
  writeLines(tfl_setup_program("study_setup", meta = list(study_id = "PT-1"), study = st),
             "programs/study_setup.R")
  writeLines(tfl_helpers_code(), "programs/study_helpers.R")
  writeLines(c("library(rtfreporter)", "suppressMessages(library(dplyr))", "source('programs/study_setup.R')",
               before,
               "ard <- readRDS('ard.rds') |> select(-c(output_id, population_id))",
               code,
               "generate_rtfreport(rtf_document() |> rtf_tables(plan), 'out.rtf', overwrite = TRUE)",
               "stopifnot(!'tflspec' %in% loadedNamespaces())", "cat('child-done')"), "prog.R")
  out <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), "prog.R", stdout = TRUE, stderr = TRUE))
  list(out = paste(out, collapse = "\n"),
       rtf = if (file.exists("out.rtf")) paste(readLines("out.rtf", warn = FALSE), collapse = "\n") else "")
}

pt_drop <- function(d) unlink(dirname(d), recursive = TRUE)

test_that("SR1549 a table by parameter with no list: each page is headed by PARAM's text, in the run and in the program alone", {
  d <- pt_study()
  on.exit(pt_drop(d))
  expect_setequal(pt_shown(pt_rtf(d)), vapply(pt_codes, pt_text, ""))
  code <- pt_code(d)
  expect_match(code, 'PARAMCD = param_labels(study$adam[["adlb"]])', fixed = TRUE)
  r <- pt_child(d)
  expect_match(r$out, "child-done", fixed = TRUE)
  expect_setequal(pt_shown(r$rtf), vapply(pt_codes, pt_text, ""))
})

test_that("SR1549 a study list that labels one of three codes: its label, PARAM's text for the other two", {
  d <- pt_study(c("  PARAMCD:", "    - {value: ALT, label: Alanine (study)}", "    - {value: AST}",
                  "    - {value: BILI}"))
  on.exit(pt_drop(d))
  want <- c("Alanine (study)", pt_text("AST"), pt_text("BILI"))
  expect_setequal(pt_shown(pt_rtf(d)), want)
  r <- pt_child(d)
  expect_match(r$out, "child-done", fixed = TRUE)
  expect_setequal(pt_shown(r$rtf), want)
})

test_that("SR1549 the report's own list wins over the study's; a label that is the code is kept", {
  d <- pt_study(c("  PARAMCD:", "    - {value: ALT, label: Alanine (study)}", "    - {value: AST, label: AST}",
                  "    - {value: BILI}"),
                more = c("codelists:",
                         "  PARAMCD: [{value: ALT, label: Alanine (report)}, {value: AST}, {value: BILI}]"))
  on.exit(pt_drop(d))
  expect_setequal(pt_shown(pt_rtf(d)), c("Alanine (report)", "AST", pt_text("BILI")))
})

test_that("SR1549 two texts for one code, and a blank text: the code; tfl_check_spec() names the two", {
  d <- pt_study(adlb = function(x) {
    x$PARAM[x$PARAMCD == "ALT" & x$AVISIT == "BASELINE"] <- "Alanine Aminotransferase (ukat/L)"
    x$PARAM[x$PARAMCD == "AST"] <- ""
    x
  })
  on.exit(pt_drop(d))
  expect_setequal(pt_shown(pt_rtf(d)), c("ALT", "AST", pt_text("BILI")))
  ck <- pt_quiet(tfl_check_spec(d, adam = TRUE))
  hit <- ck[grepl("PARAM has", ck$message, fixed = TRUE), ]
  expect_identical(hit$level, "note")
  expect_identical(hit$output_id, "T-1")
  expect_match(hit$message, "ADLB", fixed = TRUE)
  expect_match(hit$message, "ALT", fixed = TRUE)
  expect_match(hit$message, "Alanine Aminotransferase (ukat/L)", fixed = TRUE)
  expect_match(hit$message, pt_text("ALT"), fixed = TRUE)
  expect_false(grepl("AST", hit$message, fixed = TRUE))
})

test_that("SR1549 data with no PARAM column: the codes", {
  d <- pt_study(adlb = function(x) x[setdiff(names(x), "PARAM")])
  on.exit(pt_drop(d))
  expect_setequal(pt_shown(pt_rtf(d)), pt_codes)
  r <- pt_child(d)
  expect_match(r$out, "child-done", fixed = TRUE)
  expect_setequal(pt_shown(r$rtf), pt_codes)
})

test_that("SR1549 a program that runs from its ARD alone still runs: the codes, and it says why", {
  d <- pt_study()
  on.exit(pt_drop(d))
  # (the ADaM is gone after the ARD was made: the setup reads a dataset when it is first used)
  r <- pt_child(d, before = "path_adam <- 'gone'; unlink('adam', recursive = TRUE)")
  expect_match(r$out, "child-done", fixed = TRUE)
  expect_match(r$out, "PARAM is not read", fixed = TRUE)
  expect_setequal(pt_shown(r$rtf), pt_codes)
})

test_that("SR1549 the ARD does not know of PARAM's text: its program and fingerprint are the same whatever it says", {
  one <- function(adlb) {
    d <- pt_study(adlb = adlb)
    on.exit(pt_drop(d))
    withr::local_dir(d)
    st <- tfl_read_study_spec(".")
    x <- pt_quiet(tflspec:::.ard_spec_of_output(tfl_read_outputs(".")[["T-1"]], st))
    list(code = pt_quiet(tfl_ard_code(st, output_id = "T-1", part = "data")),
         hash = tfl_ard_spec_hash(x$spec, "T-1", ".", x$codelists))
  }
  a <- one(identity)
  b <- one(function(x) {
    x$PARAM <- paste(x$PARAM, "(other words)")
    x
  })
  expect_identical(a, b)
  expect_false(any(grepl("param_labels|\\bPARAM\\b", a$code)))
})

test_that("SR1549 a report not by parameter has no line of it", {
  d <- pt_study()
  on.exit(pt_drop(d))
  writeLines(c("spec_version: 3", "id: T-1", "kind: table", "label: Sex by arm",
               "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_table]}",
               "data:", "  - {id: adsl_sub, from: ADSL, population: SAF}",
               "analysis:",
               "  - {id: BIGN, method: cards::ard_tabulate, data: adsl_sub, variables: [TRT01A]}",
               "  - {id: CAT, method: cards::ard_tabulate, data: adsl_sub, by: [TRT01A], variables: [SEX]}",
               "content:",
               "  - table_plan: {cols: TRT01A, rows: {group: variable}}",
               "  - plan_cells: {categorical: '{n}'}"), file.path(d, "spec", "outputs", "T-1.yml"))
  expect_false(grepl("param_labels", pt_code(d), fixed = TRUE))
})

test_that("SR1549 a figure by parameter: the facets and the legend say PARAM's text", {
  skip_if_not_installed("ggplot2")
  d <- pt_study()
  on.exit(pt_drop(d))
  writeLines(c("spec_version: 3", "id: T-1", "kind: figure", "label: Values by parameter",
               "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_figure]}",
               "data:", "  - {id: adsl_sub, from: ADSL, population: SAF}",
               "  - {id: rec_sub, from: ADLB, subjects_in: adsl_sub, where: 'PARAMCD %in% c(\"ALT\", \"AST\")'}",
               "content:",
               "  - ggplot: {data: !r rec_sub, mapping: {x: AVISITN, y: AVAL, colour: PARAMCD}}",
               "  - geom_point: {}",
               "  - scale_colour_discrete: {labels: !r 'tfl_code_labels(\"PARAMCD\")'}",
               "  - facet_wrap: {facets: PARAMCD}"), file.path(d, "spec", "outputs", "T-1.yml"))
  withr::local_dir(d)
  st <- tfl_read_study_spec(".")
  o <- tfl_resolve_output(tfl_read_outputs(".")[["T-1"]], st)
  code <- paste(pt_quiet(tfl_content_code(o, study = st)), collapse = "\n")
  expect_match(code, 'param_labels(rec_sub, get0("cl_paramcd"))', fixed = TRUE)
  expect_match(code, "ggplot2::labeller(PARAMCD = ", fixed = TRUE)
  env <- new.env(parent = globalenv())
  eval(parse(text = tfl_helpers_code()), env)
  lab <- env$param_labels(tflspec::adlb[tflspec::adlb$PARAMCD %in% c("ALT", "AST"), ])
  expect_identical(lab, c(ALT = pt_text("ALT"), AST = pt_text("AST")))
  fig <- pt_quiet(tfl_content_run(o, list(), study = st))
  expect_false(is.null(fig))
})

test_that("SR1549 define's decode labels a code before PARAM's text; a study list's label before define's", {
  d <- pt_study(c("  PARAMCD:", "    - {value: ALT, label: Alanine (study)}"))
  on.exit(pt_drop(d))
  cat(c("adam_meta:",
        "  variables:",
        "    - {dataset: ADLB, variable: PARAMCD, codelist: CL.PARAMCD}",
        "  codelists:",
        "    - {codelist: CL.PARAMCD, value: ALT, decode: Alanine (define)}",
        "    - {codelist: CL.PARAMCD, value: AST, decode: Aspartate (define)}"),
      file = file.path(d, "spec", "defaults.yml"), sep = "\n", append = TRUE)
  want <- c("Alanine (study)", "Aspartate (define)", pt_text("BILI"))
  expect_setequal(pt_shown(pt_rtf(d)), want)
  expect_match(pt_code(d), 'adam_labels("PARAMCD")', fixed = TRUE)
})

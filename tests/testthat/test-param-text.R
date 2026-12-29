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
  expect_identical(hit$message, sprintf(tflspec:::.check_sentences[["param_texts"]], "ALT", "2", "ADLB",
                                        paste(c(pt_text("ALT"), "Alanine Aminotransferase (ukat/L)"), collapse = "; ")))
})

test_that("SR1549 tfl_check_spec() on a dataset with no record, and on a text with a line break", {
  d <- pt_study(adlb = function(x) x[0L, ])
  on.exit(pt_drop(d))
  ck <- pt_quiet(tfl_check_spec(d, adam = TRUE))
  expect_false(any(grepl("texts of PARAM", ck$message, fixed = TRUE)))
  d2 <- pt_study(adlb = function(x) {
    x$PARAM[x$PARAMCD == "ALT" & x$AVISIT == "BASELINE"] <- "Alanine\nAminotransferase"
    x
  })
  on.exit(pt_drop(d2), add = TRUE)
  ck <- pt_quiet(tfl_check_spec(d2, adam = TRUE))
  hit <- ck$message[grepl("PARAM has", ck$message, fixed = TRUE)]
  expect_length(hit, 1L)
  expect_match(hit, "Alanine Aminotransferase;", fixed = TRUE)
  expect_no_match(hit, "\n", fixed = TRUE)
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

test_that("SR1549 two codes with one and the same PARAM stay codes, and tfl_check_spec() says so", {
  d <- pt_study(adlb = function(x) {
    x$PARAM[x$PARAMCD == "AST"] <- pt_text("ALT")
    x
  })
  on.exit(pt_drop(d))
  expect_setequal(pt_shown(pt_rtf(d)), c("ALT", "AST", pt_text("BILI")))
  ck <- pt_quiet(tfl_check_spec(d, adam = TRUE))
  expect_identical(ck$message[grepl("one and the same PARAM", ck$message, fixed = TRUE)],
                   sprintf(tflspec:::.check_sentences[["param_same"]], "ALT, AST", pt_text("ALT"), "ADLB"))
})

test_that("SR1549 the check of PARAM's text that breaks is said as not checked", {
  d <- pt_study()
  on.exit(pt_drop(d))
  testthat::local_mocked_bindings(.param_text_report = function(...) stop("broken here"), .package = "tflspec")
  ck <- pt_quiet(tfl_check_spec(d, adam = TRUE))
  expect_length(grep("check of texts of PARAM (not a fault", ck$message, fixed = TRUE), 1L)
})

test_that("SR1549 PARAMCD is read as a whole name: PARAMCD2 is another variable", {
  expect_identical(tflspec:::.names_word(c("PARAMCD", "TRT01A | PARAMCD", "PARAMCD2", "XPARAMCD", "A.PARAMCD"),
                                         "PARAMCD"), c(TRUE, TRUE, FALSE, FALSE, FALSE))
})

# the report's resolved form and its ARD, as an app's preview has them (the study's folder is current)
pt_preview <- function() {
  st <- tfl_read_study_spec(".")
  list(o = tfl_resolve_output(tfl_read_outputs(".")[["T-1"]], st),
       ard = pt_quiet(tfl_build_ard(st, ".", output_id = "T-1", save = FALSE)))
}
pt_preview_rtf <- function(p) {
  plan <- suppressWarnings(tfl_content_run(p$o, p$ard))
  rtfreporter::generate_rtfreport(rtfreporter::rtf_tables(rtfreporter::rtf_document(), plan), "pv.rtf",
                                  overwrite = TRUE)
  paste(readLines("pv.rtf", warn = FALSE), collapse = "\n")
}

test_that("SR1549 a preview from the ARD without the ADaM file goes on: the codes, and it says why", {
  d <- pt_study()
  on.exit(pt_drop(d))
  withr::local_dir(d)
  p <- pt_preview()
  unlink(file.path("adam", "adlb.xpt"))
  expect_message(rtf <- pt_preview_rtf(p), "PARAM is not read")
  expect_setequal(pt_shown(rtf), pt_codes)
})

test_that("SR1549 a preview reads the two columns once while the file is the same", {
  d <- pt_study()
  on.exit(pt_drop(d))
  withr::local_dir(d)
  p <- pt_preview()
  read <- tflspec:::.data_read_columns
  cols <- list()
  testthat::local_mocked_bindings(.data_read_columns = function(path, cols_asked) {
    d <- read(path, cols_asked)
    cols[[length(cols) + 1L]] <<- names(d)
    d
  }, .package = "tflspec")
  expect_setequal(pt_shown(pt_preview_rtf(p)), vapply(pt_codes, pt_text, ""))
  pt_preview_rtf(p)
  expect_identical(cols, list(c("PARAMCD", "PARAM")))
  x <- tflspec:::.ai_chr(tflspec::adlb)
  x$PARAM[x$PARAMCD == "ALT"] <- "Alanine (new)"
  haven::write_xpt(x, file.path("adam", "adlb.xpt"))
  expect_true("Alanine (new)" %in% pt_shown(pt_preview_rtf(p)))
  expect_length(cols, 2L)
})

# a figure as the report T-1: its program's text, and the plot as a preview draws it
pt_fig <- function(lines) {
  writeLines(c("id: T-1", "kind: figure", "label: A figure", lines), file.path("spec", "outputs", "T-1.yml"))
  st <- tfl_read_study_spec(".")
  o <- tfl_resolve_output(tfl_read_outputs(".")[["T-1"]], st)
  # (on one line: a long call is laid out over several)
  list(code = gsub("[(] +", "(", gsub("\\s*\n\\s*", " ", paste(pt_quiet(tfl_content_code(o, study = st)), collapse = "\n"))),
       plot = function() pt_quiet(tfl_content_run(o, list(), study = st)))
}
# what the strips of a plot say for the values of a variable
pt_strip <- function(plot, var, values) {
  lab <- plot$facet$params$labeller
  as.character(unlist(lab(stats::setNames(data.frame(values), var))))
}
pt_arm <- c("  TRT01P:", "    - {value: Drug X, label: X (study)}", "    - {value: Control, label: C (study)}")
pt_scatter <- function(more, codes = c("ALT", "AST")) {
  c("template:", "  name: tflspec_v1/f_scatter_ref", "  from: ADLB", "  by: TRT01A", "  x: BASE", "  y: AVAL",
    paste0("  where: !r 'PARAMCD %in% c(", paste0('"', codes, '"', collapse = ", "),
           ") & AVISIT == \"CYCLE 2 DAY 1\"'"), more)
}
pt_cards <- function(facet) {
  c("template: {name: [tflspec_v1/page_standard, tflspec_v1/style_figure]}",
    "data:", "  - {id: adsl_sub, from: ADSL, population: SAF}",
    "  - {id: rec_sub, from: ADLB, subjects_in: adsl_sub, where: 'PARAMCD %in% c(\"ALT\", \"AST\")'}",
    "content:", "  - ggplot: {data: !r rec_sub, mapping: {x: AVISITN, y: AVAL}}", "  - geom_point: {}", facet)
}

test_that("SR1549 the strips of a series figure's facet say the labels of the study's list and of the report's own", {
  skip_if_not_installed("ggplot2")
  d <- pt_study(pt_arm)
  on.exit(pt_drop(d))
  withr::local_dir(d)
  f <- pt_fig(pt_scatter("  facet: TRT01P", "ALT"))
  expect_match(f$code, 'ggplot2::labeller(TRT01P = tfl_code_labels("TRT01P"))', fixed = TRUE)
  expect_identical(pt_strip(f$plot(), "TRT01P", c("Drug X", "Control")), c("X (study)", "C (study)"))
  own <- pt_fig(c(pt_scatter("  facet: TRT01P", "ALT"), "codelists:",
                  "  TRT01P: [{value: Drug X, label: X (report)}, {value: Control, label: C (report)}]"))
  expect_identical(pt_strip(own$plot(), "TRT01P", c("Drug X", "Control")), c("X (report)", "C (report)"))
})

test_that("SR1549 a figure written as cards: one labeller() for two variables; a person's labeller stays; no list, no line", {
  skip_if_not_installed("ggplot2")
  d <- pt_study(pt_arm)
  on.exit(pt_drop(d))
  withr::local_dir(d)
  two <- pt_fig(pt_cards("  - facet_grid: {rows: [TRT01P], cols: [PARAMCD]}"))
  expect_match(two$code, 'labeller = ggplot2::labeller(TRT01P = tfl_code_labels("TRT01P"), PARAMCD = tfl_code_labels(', fixed = TRUE)
  p <- two$plot()
  expect_identical(pt_strip(p, "TRT01P", "Control"), "C (study)")
  expect_identical(pt_strip(p, "PARAMCD", "AST"), pt_text("AST"))
  mine <- pt_fig(pt_cards("  - facet_wrap: {facets: TRT01P, labeller: !r ggplot2::label_both}"))
  expect_match(mine$code, "labeller = ggplot2::label_both", fixed = TRUE)
  expect_false(grepl("ggplot2::labeller(", mine$code, fixed = TRUE))
  none <- pt_fig(pt_cards("  - facet_wrap: {facets: TRT01A}"))
  expect_false(grepl("labeller", none$code, fixed = TRUE))
})

test_that("SR1549 a series figure with PARAMCD on its x axis: the ticks under its plot card say PARAM's text", {
  skip_if_not_installed("ggplot2")
  d <- pt_study()
  on.exit(pt_drop(d))
  withr::local_dir(d)
  st <- tfl_read_study_spec(".")
  writeLines(c("id: T-1", "kind: figure", "label: A figure", "template:", "  name: tflspec_v1/f_box",
               "  population: SAF", "  from: ADLB", "  param: ALT", "  by: TRT01A", "  value: AVAL", "  x: PARAMCD",
               "  where: !r 'AVISIT == \"CYCLE 2 DAY 1\"'"), file.path("spec", "outputs", "T-1.yml"))
  o <- tfl_resolve_output(tfl_read_outputs(".")[["T-1"]], st)
  ard <- pt_quiet(tfl_build_ard(st, ".", output_id = "T-1", save = FALSE))
  p <- pt_quiet(tfl_content_run(o, list(ard = ard), study = st))
  # (the boxes stand over the table of N, two plots; the axis as it is drawn)
  x <- ggplot2::ggplot_build(p[[1L]])$layout$panel_scales_x[[1L]]
  expect_identical(unname(as.character(x$get_labels(x$get_breaks()))), pt_text("ALT"))
})

test_that("SR1549 a series figure faceted by PARAMCD: the strips under its plot card say PARAM's text", {
  skip_if_not_installed("ggplot2")
  d <- pt_study()
  on.exit(pt_drop(d))
  withr::local_dir(d)
  f <- pt_fig(pt_scatter("  facet: PARAMCD"))
  expect_identical(pt_strip(f$plot(), "PARAMCD", c("ALT", "AST")), c(pt_text("ALT"), pt_text("AST")))
})

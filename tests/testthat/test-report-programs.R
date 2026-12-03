# The study's report programs and ARD programs (tflspec#910, G5-1c), moved
# from tflplanner: byte for byte what tflplanner wrote before the move
# (tests/testthat/fixtures/programs-family/: README.md says how they were
# frozen).  For each study of the fixtures, in/<study>.rds holds the values
# tflplanner gives tfl_report_program() and tfl_ard_program() (its
# .report_values(), .report_shared(), the company's inputs), and out/<study>/
# the programs tflplanner wrote before the move, the `Generated` line
# masked: tfl/<id>.R a report's program, data/<id>.R its data part as a
# preview makes it, ard/<id>.R the ARD programs.  No text may change in this
# move (design Q1, option A).  Since tflspec#1038 both kinds source the one
# study setup, study_setup.R (out/<study>/study_setup.R: its ARD section was
# ard/ard_setup.R, its page section tflplanner's report_setup.R).

prog_fx <- function(...) test_path("fixtures", "programs-family", ...)

# a program's text as it is written (writeLines(): a line an element), its
# Generated line masked.  An ARD program's fingerprint (save_ard(definition
# = )) is compared as it is: it is the same on every platform (#954)
prog_fx_text <- function(code) {
  code <- sub("^(#  Generated  :).*$", "\\1 <masked>", code)
  paste0(paste(enc2utf8(code), collapse = "\n"), "\n")
}

# a fixture's text, its line ends as \n whatever the checkout made them;
# NULL when there is none
prog_fx_read <- function(study, key) {
  f <- prog_fx("out", study, paste0(key, ".R"))
  if (!file.exists(f)) return(NULL)
  txt <- rawToChar(readBin(f, "raw", file.size(f)))
  Encoding(txt) <- "UTF-8"
  gsub("\r\n", "\n", txt, fixed = TRUE)
}

prog_fx_studies <- function() sub("\\.rds$", "", list.files(prog_fx("in"), "\\.rds$"))

# a study's values; its spec reads its series copies from the fixture's
# copy of its study.yml and spec folder (study/<study>/)
prog_fx_inputs <- function(study) {
  x <- readRDS(prog_fx("in", paste0(study, ".rds")))
  if (!is.null(x$study) && isTRUE(x$study_dir)) x$study$dir <- prog_fx("study", study)
  # the ARD programs' fingerprint reads the study's own function files
  # from the study folder: the fixture's copy of them
  if (isTRUE(x$ard$dir)) x$ard$dir <- prog_fx("study", study)
  x
}

# an error as the fixture has it
prog_fx_try <- function(expr) {
  tryCatch(expr, error = function(e) paste("ERROR:", conditionMessage(e)))
}

# one report's program, its data part, the ARD programs
prog_fx_report <- function(x, id, part = "program") {
  data <- identical(part, "data")
  prog_fx_try(tfl_report_program(
    x$reports[[id]], study = x$study, shared = x$shared, standards = x$standards,
    # (a preview runs its data part in the app's session: no study context)
    attached = if (data) character() else x$attached,
    study_code = if (data) FALSE else x$study_code,
    layout = x$layout, date = x$date, generator = "tflplanner 0.0.0",
    part = part, todo = FALSE))
}
prog_fx_ard <- function(x, id) {
  prog_fx_try(tfl_ard_program(x$ard$spec, id, standards = x$standards[c("ard_statistics", "ard_methods")],
                              codelists = x$ard$codelists, attached = x$attached,
                              dir = if (is.character(x$ard$dir)) x$ard$dir else ".",
                              study_code = x$study_code, layout = x$layout, date = x$date,
                              generator = "tflplanner 0.0.0"))
}

# the study's setup, study_setup.R, as a save writes it: its study (the
# YAML spec, else the sheets'), its ARD definition, its setup code, the
# company's ARD catalogs and the packages its setup attaches
prog_fx_setup_study <- function(x) {
  if (!is.null(x$study)) return(x$study)
  tryCatch(tflspec:::.rp_value(x$shared$sheets), error = function(e) NULL)
}
prog_fx_setup <- function(x) {
  st <- prog_fx_setup_study(x)
  meta <- if (inherits(st, "tfl_study_spec")) st$study[c("study_id", "title")] else list()
  std <- x$standards[intersect(c("ard_statistics", "ard_methods"), names(x$standards))]
  prog_fx_try(tfl_setup_program("study_setup", meta = meta, study = st, ard = x$ard$spec,
                                setup = x$shared$setup, standards = std,
                                attached = x$attached, layout = x$layout, date = x$date,
                                generator = "tflplanner 0.0.0"))
}

# every program of a fixture study compared with its fixture; the keys
# that differ
prog_fx_diff <- function(study) {
  x <- prog_fx_inputs(study)
  bad <- character()
  same <- function(key, code) {
    want <- prog_fx_read(study, key)
    got <- if (!is.null(code)) prog_fx_text(code)
    if (!identical(got, want)) bad[[length(bad) + 1L]] <<- key
  }
  for (id in names(x$reports)) {
    same(file.path("tfl", id), prog_fx_report(x, id))
    same(file.path("data", id), prog_fx_report(x, id, "data"))
  }
  same("study_setup", prog_fx_setup(x))
  if (!is.null(x$ard)) {
    for (id in x$ard$ids) same(file.path("ard", id), prog_fx_ard(x, id))
  }
  bad
}

test_that("the report and ARD programs are tflplanner's, byte for byte (golden fixtures)", {
  studies <- prog_fx_studies()
  expect_true(all(c("sample", "sample-company", "edited", "sheets") %in% studies))
  n <- 0L
  for (study in studies) {
    x <- prog_fx_inputs(study)
    n <- n + length(x$reports) + length(x$ard$ids)
    expect_identical(prog_fx_diff(study), character(), label = study)
  }
  # (every report a program, a few hundred files in all)
  expect_gt(n, 100L)
})

test_that("an ARD program's fingerprint is tfl_ard_spec_hash() of its report", {
  x <- prog_fx_inputs("sample")
  dir <- if (is.character(x$ard$dir)) x$ard$dir else "."
  for (id in x$ard$ids) {
    code <- prog_fx_ard(x, id)
    got <- regmatches(code, regexpr('(?<=definition = ")[0-9a-f]{32}', code, perl = TRUE))
    expect_identical(got, tfl_ard_spec_hash(x$ard$spec, id, dir = dir,
                                            codelists = x$ard$codelists),
                     label = id)
  }
})

test_that("the fixtures hold every kind of report and of ARD program", {
  x <- prog_fx_inputs("edited")
  r <- x$reports
  kind <- function(f) names(Filter(f, r))
  # a table, a listing and a figure of their definitions
  expect_true(all(c("table", "listing", "figure") %in% vapply(r, `[[`, "", "type")))
  # template reports, a code SPEC report (its content R of its own)
  expect_true(all(c("T-TPL", "L-TPL", "F-TPL") %in% names(r)))
  # (and in the YAML study a report whose spec's content is R of its own)
  r_content <- function(v) inherits(v$spec_output$content, "tfl_r") || inherits(v$output$content, "tfl_r")
  expect_true(any(vapply(prog_fx_inputs("sample")$reports, r_content, NA)))
  # a figure's design, a figure's content key, a step of its own code, a
  # Rework, an ARD taken in, a listing of the listing sheets
  expect_gt(length(kind(function(v) !is.null(v$design) && is.null(v$design$figure))), 0L)
  expect_gt(length(kind(function(v) !is.null(v$design$figure))), 0L)
  expect_gt(length(kind(function(v) !is.na(v$steps$data))), 0L)
  expect_gt(length(kind(function(v) !is.na(v$steps$content))), 0L)
  expect_gt(length(kind(function(v) !is.na(v$process))), 0L)
  expect_gt(length(kind(function(v) !is.null(v$ard_import))), 0L)
  expect_gt(length(kind(function(v) !is.null(v$listing))), 0L)
  expect_true(all(c("own", "table", "import", "none") %in%
                    vapply(r, function(v) v$ard_source$kind, "")))
  # the sheets' study: no spec, its reports from the sheets
  expect_null(prog_fx_inputs("sheets")$study)
  # an output's ARD program
  expect_gt(length(x$ard$ids), 0L)
  # the company's every input differs from tflspec's own
  s <- prog_fx_inputs("sample-company")$standards
  expect_false(identical(s$code_templates$code, tfl_builtin_standards()$code_templates$code))
  expect_identical(s$settings$value[s$settings$key == "listing_type"], "compact")
})

test_that("hostile session options do not reach the programs", {
  x <- prog_fx_inputs("edited")
  ids <- names(x$reports)
  before <- lapply(ids, function(id) prog_fx_report(x, id))
  ard <- prog_fx_ard(x, x$ard$ids[1L])
  old <- options(tflspec.paths = c(path_adam = "elsewhere/adam", path_ard = "x"),
                 tflspec.attached = c("ggplot2", "dplyr", "cards", "tflspec", "rtfreporter"),
                 tflspec.study_setup = FALSE, tflspec.series_dir = tempdir(),
                 tflspec.fig_style = list(settings = data.frame()),
                 tflspec.ard_methods = data.frame(), tflspec.ard_statistics = data.frame(),
                 rtfreporter.ard_pipe = "%>%", tflspec.ggplot2_version = "3.3.0",
                 rtfreporter.font_size_half_points = 30, tflspec.outputs_dir = "nowhere",
                 tflspec.plain_ns = TRUE, tflspec.user_attached = "ggplot2",
                 digits = 3, scipen = 100, OutDec = ",")
  on.exit(options(old), add = TRUE)
  after <- lapply(ids, function(id) prog_fx_report(x, id))
  expect_identical(after, before)
  expect_identical(prog_fx_ard(x, x$ard$ids[1L]), ard)
})

test_that("a value given as a function is worked out only when a program needs it", {
  x <- prog_fx_inputs("sample")
  called <- 0L
  sh <- x$shared
  sh$sheets <- function() {
    called <<- called + 1L
    x$shared$sheets
  }
  # a report the study's spec says: its report part is the spec's
  id <- names(Filter(function(v) !is.null(v$output), x$reports))[1L]
  code <- tfl_report_program(x$reports[[id]], study = x$study, shared = sh,
                             standards = x$standards, attached = x$attached,
                             layout = x$layout, date = x$date)
  expect_identical(called, 0L)
  # an error it gave is the program's error, as it was
  sh$sheets <- simpleError("the sheets do not hold")
  r <- x$reports[[id]]
  r$output <- NULL
  expect_error(tfl_report_program(r, study = x$study, shared = sh, layout = x$layout),
               "the sheets do not hold")
  expect_true(any(startsWith(code, "#  Generated  : tflspec ")))
})

test_that("the table_data template keeps analysis_id (the report splits BIGN off by it)", {
  code <- tfl_builtin_standards()$code_templates$code[1L]
  expect_true(grepl("dplyr::select(-c(output_id, population_id))", code, fixed = TRUE))
  expect_false(grepl("analysis_id", code, fixed = TRUE))
})

test_that("tflspec's own company inputs when none are given", {
  b <- tfl_builtin_standards()
  expect_identical(b$code_templates$name, c("table_data", "table_process", "figure_plot", "setup"))
  # the default company home's inputs are tflspec's own: a program made
  # with `standards` left out is the one made with them
  x <- prog_fx_inputs("sample")
  expect_identical(x$standards$code_templates$code, b$code_templates$code)
  for (id in names(x$reports)) {
    with_std <- prog_fx_report(x, id)
    x0 <- x
    x0$standards <- list()
    expect_identical(prog_fx_report(x0, id), with_std, label = id)
  }
  # a listing type of the company's, else multiline
  expect_identical(.rp_setting(list(), "listing_type", "multiline"), "multiline")
})

test_that("the makers say what is wrong with their arguments", {
  expect_error(tfl_report_program(list(id = "T-1")), "`report` is a list")
  expect_error(tfl_report_program(list(id = "T-1", type = "table", program = "T-1.R"),
                                  standards = list(about = 1)), "`standards` is a list")
  expect_error(tfl_report_program(list(id = "T-1", type = "table", program = "T-1.R"),
                                  layout = c(adam = "a")), "`layout`")
  expect_error(tfl_ard_program(list()), "tfl_ard_spec")
  sp <- tfl_ard_spec(list(
    datasets = data.frame(dataset = "ADSL", path = "data/adam/adsl.rds"),
    populations = data.frame(population_id = "SAF", dataset = "ADSL", where = "SAFFL == \"Y\""),
    analyses = data.frame(output_id = "T1", analysis_id = "AGE", method = "continuous",
                          population_id = "SAF", by = "TRT01A", variables = "AGE")))
  expect_error(tfl_ard_program(sp, c("T1", "T2")), "`output_id` is one output")
  # (no ARD setup of its own: study_setup.R's ARD section, tflspec#1038)
  expect_error(tfl_ard_program(sp), "`output_id` is one output")
  expect_error(tfl_ard_program(sp, NULL), "study_setup")
  expect_error(tfl_ard_program(sp, "T9"), "No analyses for T9")
})

# ---- one study setup (tflspec#1038) ------------------------------------------

# a program's setup sources: the files it source()s at its head (before its
# report_id line)
prog_fx_head_sources <- function(code) {
  code <- unlist(strsplit(code, "\n", fixed = TRUE))
  end <- match(TRUE, startsWith(code, "report_id <- "), nomatch = length(code))
  s <- grep("^source\\(", code[seq_len(end)], value = TRUE)
  sub("^source\\(\"([^\"]+)\"\\).*$", "\\1", s)
}

test_that("the ARD and report programs source the one study setup, study_setup.R", {
  n <- 0L
  for (study in prog_fx_studies()) {
    x <- prog_fx_inputs(study)
    progs <- c(lapply(stats::setNames(nm = names(x$reports)), function(id) prog_fx_report(x, id)),
               if (!is.null(x$ard)) lapply(stats::setNames(nm = x$ard$ids), function(id) prog_fx_ard(x, id)))
    for (id in names(progs)) {
      code <- progs[[id]]
      if (length(code) == 1L && startsWith(code, "ERROR:")) next
      src <- prog_fx_head_sources(code)
      # the study's setup first, the figure style after it for a figure
      expect_identical(src[1L], "programs/study_setup.R", label = paste(study, id))
      expect_true(all(src[-1L] %in% "programs/tfl/fig_setup.R"), label = paste(study, id))
      txt <- paste(code, collapse = "\n")
      expect_false(grepl("ard_setup.R|report_setup.R", txt), label = paste(study, id))
      n <- n + 1L
    }
    # the data part (a preview's) has no setup code of its own: the
    # preview sources study_setup.R first
    if (!is.na(x$shared$setup %||% NA)) {
      first <- unlist(strsplit(x$shared$setup, "\n", fixed = TRUE))[1L]
      for (id in names(x$reports)) {
        # (a report with no data part: none)
        lines <- function(part) unlist(strsplit(as.character(prog_fx_report(x, id, part)),
                                                "\n", fixed = TRUE))
        expect_false(first %in% lines("program"), label = paste(study, id))
        expect_false(first %in% lines("data"), label = paste(study, id, "data"))
      }
    }
  }
  expect_gt(n, 100L)
})

test_that("the study's rounding is set once: in study_setup.R, by no program", {
  x <- prog_fx_inputs("sample")
  ss <- prog_fx_setup(x)
  progs <- c(lapply(names(x$reports), function(id) prog_fx_report(x, id)),
             lapply(x$ard$ids, function(id) prog_fx_ard(x, id)))
  lines <- function(code) unlist(strsplit(code, "\n", fixed = TRUE))
  expect_identical(sum(grepl("rtfreporter.rounding =", lines(ss), fixed = TRUE)), 1L)
  expect_identical(sum(grepl("cards.round_type =", lines(ss), fixed = TRUE)), 1L)
  everywhere <- unlist(lapply(progs, lines))
  expect_false(any(grepl("rtfreporter.rounding =|cards.round_type =", everywhere)))
  # its ARD section: the statistics and formats ard_setup.R had, and the
  # files each ARD is recorded with; its common section the setup code
  heads <- tflspec:::.setup_section_heads
  at <- vapply(heads, function(h) which(startsWith(ss, h)), 1L)
  ard <- ss[at[["ard"]]:at[["page"]]]
  expect_true(any(startsWith(ard, "fmt_default <- list(")))
  expect_true(any(startsWith(ard, "options(tflspec.ard_sources = c(")))
  setup_first <- unlist(strsplit(x$shared$setup, "\n", fixed = TRUE))[1L]
  k <- match(setup_first, ss)
  expect_true(k > at[["common"]] && k < at[["ard"]])
})

test_that("the sample studies' spec/defaults.yml: the running header in page: defaults:, the footer in each set; every set's page as the frozen study's", {
  # (canon 11-29, the page sets row: the sample studies' header lines moved
  # by hand from each page set into `page: defaults:`, over every set; the
  # footer stays in each of the sample's sets, complete -- a built-in set
  # keeps its own footer.  The frozen study, in/<study>.rds, has both in
  # each set: the pages a report takes are the same, and so is the setup
  # code, the header_<name> and footer_<name> objects)
  lines <- function(p) unname(vapply(p, function(l) paste(unlist(l), collapse = "|"), ""))
  head_study <- c("Sample Pharma (tflplanner sample)|DRAFT",
                  "Protocol: SAMPLE-01 (tflspec's oncology sample data)|Page {PAGE} of {TOTAL_PAGES}",
                  "", "{OUTPUT_LABEL}", "{OUTPUT_TITLE}", "({OUTPUT_POPULATION})")
  foot_sample <- c(paste("Source: tflspec's oncology sample study XYZ-ONC-01 (simulated",
                         "ADaM data; not real patients)."),
                   "{PROGRAM}       Generated on: {DATETIME}")
  for (study in c("sample", "sample-company")) {
    x <- prog_fx_inputs(study)
    y <- tfl_read_study_spec(prog_fx("study", study))
    expect_true(length(y$defaults$page$header$first) > 0L, info = study)
    expect_null(y$defaults$page$footer, info = study)
    expect_true(length(y$styles$standard$page$footer$last) > 0L, info = study)
    by_name <- function(p) p[order(names(p))]
    for (nm in unique(c(names(x$study$styles), tflspec:::.style_default_name(x$study)))) {
      expect_identical(by_name(tflspec:::.tpl_style_set(nm, y)$page),
                       by_name(tflspec:::.tpl_style_set(nm, x$study)$page), info = paste(study, nm))
    }
    expect_identical(tflspec:::.study_setup_code(y), tflspec:::.study_setup_code(x$study), info = study)
    # (every report's program made from the spec as read is the frozen one's,
    # and is a program: no error in its place)
    x2 <- x
    x2$study <- y
    for (id in names(x$reports)) {
      got <- prog_fx_report(x2, id)
      expect_false(any(startsWith(got, "ERROR:")), label = paste(study, id))
      expect_identical(got, prog_fx_report(x, id), label = paste(study, id))
    }
    # the whole running header and footer: the sample's own set; a listing
    # on the series' small_listing and a report on the series' standard
    # (`tflspec_v1/standard`: the study has a set `standard` of its own) --
    # the study's header, the set's own footer, once; the listing in the
    # small look
    outs <- tfl_read_outputs(prog_fx("study", study))
    lst <- outs[["L-16-2-7"]]
    pg <- tfl_resolve_output(lst, y)$page
    expect_identical(lines(pg$header), head_study, info = study)
    expect_identical(lines(pg$footer), foot_sample, info = study)
    lst$style <- "small_listing"
    pg <- tfl_resolve_output(lst, y)$page
    expect_identical(lines(pg$header), head_study, info = study)
    expect_identical(lines(pg$footer), "{PROGRAM}|{DATETIME}", info = study)
    expect_identical(pg$rtf_style$font_size_half_points, 14L, info = study)
    expect_identical(pg$rtf_page$margin_left_in, 0.5, info = study)
    tb <- outs[["T-14-1-1"]]
    tb$style <- "tflspec_v1/standard"
    pg <- tfl_resolve_output(tb, y)$page
    expect_identical(lines(pg$header), head_study, info = study)
    # (the table's own footer line, then the series' standard's, once)
    expect_identical(lines(pg$footer), c("SD = Standard Deviation.", "{PROGRAM}|{DATETIME}"), info = study)
  }
})

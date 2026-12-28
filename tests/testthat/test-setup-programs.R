# The study's setup programs (tflspec#910, G5-1b), moved from tflplanner:
# byte for byte what tflplanner wrote before the move, for a fictional
# study (XMP-204) and a company whose every input differs from the
# built-in one (tests/testthat/fixtures/setup-family/: the study's YAML,
# the company's inputs in company.dput, the programs in out/ with the
# `Generated` line masked).  They were frozen from tflplanner's own makers
# (its G5-1a branch, before the move), with the study's context a save sets
# (the packages its setup files attach).  No text may change before G5-1c;
# a wanted change after that writes them again from tfl_setup_program()
# (setup_fx_programs() below), and the diff is the review.  Since tflspec#1038
# study_setup.R is the one setup (sections common, ARD, page), and
# report_setup.R is gone; the fixture study has no ARD definition (the ARD
# section with one is programs-family's study_setup.R).

setup_fx <- function(...) test_path("fixtures", "setup-family", ...)

# a program's text as it is written (writeLines(): a line an element), its
# Generated line masked, and tflspec's own functions it ends with (6-2-7:
# deparse()'s text, which depends on the R that writes it) one line
setup_fx_text <- function(code) {
  code <- sub("^(#  Generated  :).*$", "\\1 <masked>", code)
  i <- grep("^# ---- tflspec's functions the programs call", code)[1L]
  j <- grep("^# ---- [(]the end of tflspec's functions[)]", code)[1L]
  if (!is.na(i) && !is.na(j)) code <- c(code[seq_len(i)], "<masked>", code[j:length(code)])
  paste0(paste(enc2utf8(code), collapse = "\n"), "\n")
}

# a fixture's text, its line ends as \n whatever the checkout made them
setup_fx_read <- function(name) {
  f <- setup_fx("out", paste0(name, ".R"))
  txt <- rawToChar(readBin(f, "raw", file.size(f)))
  Encoding(txt) <- "UTF-8"
  gsub("\r\n", "\n", txt, fixed = TRUE)
}

setup_fx_inputs <- function() {
  study <- tfl_read_study_spec(setup_fx("study"))
  y <- yaml::read_yaml(setup_fx("study", "study.yml"))
  fields <- c("study_id", "title", "short_title", "compound", "phase", "description")
  meta <- stats::setNames(lapply(fields, function(k) y[[k]]), fields)
  standards <- eval(parse(setup_fx("company.dput"), keep.source = FALSE))
  list(study = study, meta = meta, standards = standards, date = as.Date("2026-11-20"))
}

# every setup program of the fixture study, as tflspec makes it
setup_fx_programs <- function(x = setup_fx_inputs()) {
  mk <- function(file, ...) {
    tfl_setup_program(file, meta = x$meta, study = x$study, standards = x$standards,
                      date = x$date, ...)
  }
  out <- list(company_setup = mk("company_setup"), study_user = mk("study_user"),
              study_setup = mk("study_setup"), study_helpers = mk("study_helpers"))
  # the packages the study's setup files attach (what its programs read),
  # then study_setup.R as a save writes it with them
  att <- tfl_setup_values(unname(out[c("company_setup", "study_setup", "study_user")]))$attached
  out$study_setup <- mk("study_setup", attached = att)
  c(out, list(fig_setup = mk("fig_setup", attached = att)))
}

test_that("the setup programs are tflplanner's, byte for byte (golden fixtures)", {
  x <- setup_fx_inputs()
  # the company's every input differs from tflspec's own
  b <- tfl_builtin_standards()
  expect_false(identical(x$standards$about, b$about))
  expect_false(identical(x$standards$setup_code, b$setup_code))
  fs <- tfl_fig_style()
  expect_false(identical(x$standards$figure_settings, fs$settings))
  expect_false(identical(x$standards$figure_colours, fs$colours))
  expect_false(identical(x$standards$figure_markers, fs$markers))
  progs <- setup_fx_programs(x)
  expect_setequal(names(progs), sub("[.]R$", "", list.files(setup_fx("out"))))
  for (k in names(progs)) {
    expect_identical(setup_fx_text(progs[[k]]), setup_fx_read(k), label = k)
  }
  # what the company gave reaches the programs
  expect_match(progs$company_setup[2L], "Example Pharma TFL standards 3.2 of 2026-10-01", fixed = TRUE)
  expect_true("# Example Pharma: the company setup of XMP-204" %in% progs$company_setup)
  expect_true(any(grepl("#123456", progs$fig_setup, fixed = TRUE)))
})

test_that("a session's options and the tflplanner home never reach the text", {
  x <- setup_fx_inputs()
  clean <- setup_fx_programs(x)
  withr::local_options(list(
    tflspec.paths = c(path_x = "data"), tflspec.attached = c("ggplot2", "cards"),
    tflspec.study_setup = FALSE, tflspec.series_dir = tempdir(),
    tflspec.fig_style = list(settings = data.frame()), rtfreporter.ard_pipe = "%>%",
    tflspec.plain_ns = TRUE, digits = 3, scipen = 50, OutDec = ","))
  expect_identical(setup_fx_programs(x), clean)
})

test_that("with no company inputs, tflspec's own; the designed figures' packages", {
  meta <- list(study_id = "XMP-9")
  seed <- tfl_setup_program("company_setup", meta = meta, date = as.Date("2026-11-20"))
  expect_identical(seed[2L], paste0("# standards (tflplanner draft standards 0.1 of 2026-09-27) ",
                                    "on 2026-11-20.  The study's own now: tflplanner"))
  expect_identical(utils::tail(seed, nrow(tfl_builtin_standards()$setup_code)),
                   tfl_builtin_standards()$setup_code$code)
  # an about without a name or version: "built-in"
  seed <- tfl_setup_program("company_setup", meta = meta, date = as.Date("2026-11-20"),
                            standards = list(about = data.frame(key = "owner", value = "x")))
  expect_match(seed[2L], "# standards (built-in) on 2026-11-20.", fixed = TRUE)
  fig <- tfl_setup_program("fig_setup", fig_libs = c("ggsurvfit", "dplyr", "cowplot"))
  at <- grep("^library\\(", fig)
  expect_identical(fig[at], paste0("library(", c("ggplot2", "patchwork", "dplyr", "cowplot",
                                                 "ggsurvfit"), ")"))
  # another layout: every path follows it
  lay <- tfl_study_layout()
  lay[c("programs_ard", "programs_tfl", "tfl")] <- c("code/ard", "code/tfl", "out/tfl")
  ss <- tfl_setup_program("study_setup", meta = meta, layout = lay)
  expect_true("source(\"code/study_helpers.R\", local = environment())" %in% ss)
  expect_true(any(grepl("path_programs_tfl <- \"code/tfl\"", ss, fixed = TRUE)))
  # (record_report() in its page section: the report status, the setup files)
  expect_true(any(grepl("\"out/tfl/report_status.csv\"", ss, fixed = TRUE)))
  expect_true(any(grepl("\"code/study_setup.R\"", ss, fixed = TRUE)))
  expect_false(any(grepl("report_setup", ss, fixed = TRUE)))
  fs <- tfl_setup_program("fig_setup", layout = lay)
  expect_true("source(\"code/study_setup.R\")" %in% fs)
})

test_that("tfl_setup_program() says what is wrong with its arguments", {
  expect_error(tfl_setup_program("batch"), "`file` is one of study_setup")
  # (one study setup: no report setup of its own, tflspec#1038)
  expect_error(tfl_setup_program("report_setup"), "`file` is one of study_setup")
  expect_error(tfl_setup_program("study_setup", ard = list()), "`ard` must be an ARD spec")
  expect_error(tfl_setup_program("study_setup", setup = c("a", "b")), "`setup` is the study's")
  expect_error(tfl_setup_program("company_setup", standards = list(code_templates = 1)),
               "`standards` is a list with any of about")
  expect_error(tfl_setup_program("study_setup", meta = "XMP"), "`meta` is a list")
  expect_error(tfl_setup_program("study_setup", layout = c(adam = "a")), "`layout`")
})

test_that("SR0878 SR0879 tflspec looks for series in no home folder; while a program is made, the context's folder first (PRINCIPLES 1.43)", {
  home <- file.path(tools::R_user_dir("tflplanner", "data"), "standards", "series")
  withr::local_options(tflspec.series_dir = NULL, tflspec.series_packages = NULL)
  expect_identical(.series_search_dirs(), system.file("series", package = "tflspec"))
  d <- tempfile("series")
  inside <- .with_code_context(.series_search_dirs(), list(series_dir = d))
  expect_identical(inside[1L], d)
  expect_false(home %in% inside)
  # (the option given back afterwards, an error too)
  try(.with_code_context(stop("x"), list(series_dir = d)), silent = TRUE)
  expect_identical(.series_search_dirs(), system.file("series", package = "tflspec"))
})

test_that("series folders with no package: the option tflspec.series_dir holds several, each a source of its own (PRINCIPLES 1.43)", {
  d1 <- tempfile("series1")
  d2 <- tempfile("series2")
  dir.create(file.path(d2, "site_v1"), recursive = TRUE)
  writeLines(c("name: site_v1", "label: Site"), file.path(d2, "site_v1", "series.yml"))
  on.exit(unlink(c(d1, d2), recursive = TRUE), add = TRUE)
  withr::local_options(tflspec.series_dir = c(d1, d2), tflspec.series_packages = NULL)
  s <- .series_search()
  expect_identical(s$source, c("option", "option", "package"))
  expect_identical(tfl_series_dir("site_v1"),
                   normalizePath(file.path(d2, "site_v1"), winslash = "/"))
  l <- tfl_series_list()
  expect_identical(l$source[l$name == "site_v1"], "option")
  # (`dir` first, the same way)
  expect_identical(.series_search(d1)$source, c("dir", "option", "option", "package"))
})

test_that("a company package's series: the option tflspec.series_packages names it (PRINCIPLES 1.43)", {
  withr::local_options(tflspec.series_dir = NULL,
                       tflspec.series_packages = c("tflspec", "no.such.package.x"))
  s <- .series_search()
  # (a package not installed adds no folder)
  expect_identical(s$source, c("company", "package"))
  expect_identical(s$dirs[1L], system.file("series", package = "tflspec"))
  l <- tfl_series_list()
  expect_true(nrow(l) > 0L)
  expect_true(all(l$source == "company"))
  expect_identical(tfl_series_dir("tflspec_v1"),
                   normalizePath(file.path(system.file("series", package = "tflspec"), "tflspec_v1"),
                                 winslash = "/"))
})

# ---- one study setup (tflspec#1038) ------------------------------------------

test_that("study_setup.R is written in its sections, the rounding once in its common one", {
  x <- setup_fx_inputs()
  progs <- setup_fx_programs(x)
  ss <- progs$study_setup
  heads <- tflspec:::.setup_section_heads
  at <- vapply(heads, function(h) {
    k <- which(startsWith(ss, h))
    if (length(k) == 1L) k else NA_integer_
  }, 1L)
  # each section once, in the order common, ARD, page
  expect_false(anyNA(at))
  expect_identical(order(at), 1:3)
  # the company's code first in common, the user's after page
  expect_gt(grep("source(.tfl_free[[\"company\"]]", ss, fixed = TRUE), at[["common"]])
  expect_lt(grep("source(.tfl_free[[\"company\"]]", ss, fixed = TRUE), at[["ard"]])
  expect_gt(grep("source(.tfl_free[[\"user\"]]", ss, fixed = TRUE), at[["page"]])
  # the page section: the reports' font, header, record_report() and the
  # checks of a report's own code
  page <- ss[at[["page"]]:length(ss)]
  expect_true(any(startsWith(page, "options(rtfreporter.font = \"Arial\"")))
  # (the study's page is its copied series' page styles, each writing the
  # fixed lines: header_page_standard, P3)
  expect_true(any(startsWith(page, "header_page_standard <- rtf_header(")))
  expect_true(any(startsWith(page, "record_report <- function(")))
  expect_true(any(startsWith(page, "report_content <- function(")))
  expect_true(any(startsWith(page, "report_data <- function(")))
  # (and fig_setup.R keeps the figure's own: fig_sized(), no content check)
  expect_true(any(startsWith(progs$fig_setup, "fig_sized <- function(")))
  expect_false(any(startsWith(progs$fig_setup, "report_content <- function(")))
  # the study's rounding: set once in all the setup files, in common
  txt <- unlist(lapply(progs, function(p) unlist(strsplit(p, "\n", fixed = TRUE))))
  expect_identical(sum(grepl("rtfreporter.rounding =", txt, fixed = TRUE)), 1L)
  expect_identical(sum(grepl("cards.round_type =", txt, fixed = TRUE)), 1L)
  r <- grep("rtfreporter.rounding =", ss, fixed = TRUE)
  expect_true(r > at[["common"]] && r < at[["ard"]])
  # a report's fingerprint: the three files whole, and nothing after "|"
  expect_true(any(grepl("collapse = \"+\"), \"|\")", ss, fixed = TRUE)))
})

test_that("the study's own setup code is written once, after the company's", {
  code <- "library(survival)\noptions(warn = 1)"
  ss <- tfl_setup_program("study_setup", meta = list(study_id = "X"), setup = code)
  k <- match("library(survival)", ss)
  expect_false(is.na(k))
  expect_identical(ss[k + 1L], "options(warn = 1)")
  expect_gt(k, grep("source(.tfl_free[[\"company\"]]", ss, fixed = TRUE))
  # (after the study's folders and helpers, as the programs ran it before)
  expect_gt(k, grep("study_helpers.R", ss, fixed = TRUE)[1L])
  expect_lt(k, which(startsWith(ss, tflspec:::.setup_section_heads[["ard"]])))
  expect_identical(sum(ss == "library(survival)"), 1L)
  # none: no lines for it
  expect_false(any(grepl("Setup code", tfl_setup_program("study_setup", setup = NA))))
})

test_that("an ARD's fingerprint covers the common and ARD sections, a report's the whole file", {
  e <- new.env()
  eval(parse(text = tfl_helpers_code(), keep.source = FALSE), envir = e)
  sp <- tfl_ard_spec(list(
    datasets = data.frame(dataset = "ADSL", path = "data/adam/adsl.rds"),
    populations = data.frame(population_id = "SAF", dataset = "ADSL", where = "SAFFL == \"Y\""),
    analyses = data.frame(output_id = "T1", analysis_id = "AGE", method = "continuous",
                          population_id = "SAF", by = "TRT01A", variables = "AGE")))
  x <- setup_fx_inputs()
  base <- tfl_setup_program("study_setup", meta = x$meta, study = x$study, ard = sp,
                            date = x$date)
  put <- function(code) {
    f <- tempfile(fileext = ".R")
    writeLines(code, f)
    f
  }
  heads <- tflspec:::.setup_section_heads
  page_at <- which(startsWith(base, heads[["page"]]))
  ard_at <- which(startsWith(base, heads[["ard"]]))
  f0 <- put(base)
  # the page changed (another font): the same ARD fingerprint, another report one
  f1 <- put(sub("\"Arial\"", "\"Courier New\"", base, fixed = TRUE))
  expect_false(identical(readLines(f0), readLines(f1)))
  expect_identical(e$setup_md5(f1), e$setup_md5(f0))
  expect_false(identical(unname(tools::md5sum(f1)), unname(tools::md5sum(f0))))
  # (the banner's Generated date is outside the sections too)
  f2 <- put(tfl_setup_program("study_setup", meta = x$meta, study = x$study, ard = sp,
                              date = x$date + 1))
  expect_identical(e$setup_md5(f2), e$setup_md5(f0))
  # the ARD section or the common one changed: another ARD fingerprint
  f3 <- put(append(base, "# another format", after = ard_at))
  expect_false(identical(e$setup_md5(f3), e$setup_md5(f0)))
  f4 <- put(sub("\"XMP-204\"", "\"XMP-205\"", base, fixed = TRUE))
  expect_false(identical(e$setup_md5(f4), e$setup_md5(f0)))
  expect_lt(ard_at, page_at)
  # a file without the sections: its whole md5; none: ""
  f5 <- put(c("library(cards)", "x <- 1"))
  expect_identical(e$setup_md5(f5), unname(tools::md5sum(f5)))
  expect_identical(e$setup_md5(tempfile()), "")
  # save_ard() records it (option tflspec.ard_sources) in the report's record
  withr::local_dir(withr::local_tempdir())
  ard <- data.frame(output_id = "T1", stat = 1)
  utils::capture.output(e$save_ard(ard, "T1", sources = c(setup = f1)))
  st <- utils::read.csv(file.path("output", "ard", "report", "T1.csv"), colClasses = "character")
  expect_identical(st$setup, e$setup_md5(f0))
})

test_that("the ARD section's library() lines are not counted as attached", {
  sp <- tfl_ard_spec(list(
    datasets = data.frame(dataset = "ADSL", path = "data/adam/adsl.rds"),
    populations = data.frame(population_id = "SAF", dataset = "ADSL", where = "SAFFL == \"Y\""),
    analyses = data.frame(output_id = "T1", analysis_id = "AGE", method = "continuous",
                          population_id = "SAF", by = "TRT01A", variables = "AGE")))
  # a company code that attaches no package: the ARD section attaches cards
  # and dplyr itself
  ss <- tfl_setup_program("study_setup", ard = sp)
  ard <- ss[which(startsWith(ss, tflspec:::.setup_section_heads[["ard"]])):
              which(startsWith(ss, tflspec:::.setup_section_heads[["page"]]))]
  expect_true(all(c("library(cards)", "library(dplyr)") %in% ard))
  # counted, the next save would leave them out: they are not
  att <- tfl_setup_values(list(ss))$attached
  expect_false(any(c("cards", "dplyr") %in% att))
  expect_identical(tfl_setup_program("study_setup", ard = sp, attached = att), ss)
  # outside that section they count
  expect_true("survival" %in% tfl_setup_values(list(
    tfl_setup_program("study_setup", setup = "library(survival)")))$attached)
})

test_that("the data check's `# adds-no-column:` lines stay in the package's helper file and are not written into a study", {
  pkg <- readLines(system.file("helpers", "study_helpers.R", package = "tflspec"), encoding = "UTF-8")
  expect_true(any(grepl("^#\\s*adds-no-column\\b", pkg)))
  expect_false(any(grepl("adds-no-column", tfl_helpers_code(), fixed = TRUE)))
  expect_identical(tfl_helpers_code(), pkg[!grepl("^#\\s*adds-no-column\\b", pkg)])
})

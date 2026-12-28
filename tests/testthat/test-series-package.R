# A series in an installed R package (R/series_list.R, R/series_needs.R; spec
# 1-3-5 SR0298, 1-3-6 SR0300): found by its series.yml, what it needs, a
# report on it.  Invented packages, installed in a library of the test.

# an installed package `pkg`, whose source `fill(src)` writes; its series folder
pk_install <- function(pkg, fill, lib, export = character()) {
  src <- file.path(withr::local_tempdir(), pkg)
  dir.create(src)
  writeLines(c(paste0("Package: ", pkg), "Version: 0.0.1", "Title: An Invented Series",
               "Description: For a test.", "License: GPL-3"), file.path(src, "DESCRIPTION"))
  writeLines(sprintf("export(%s)", export), file.path(src, "NAMESPACE"))
  fill(src)
  utils::install.packages(src, lib = lib, repos = NULL, type = "source", quiet = TRUE)
  file.path(lib, pkg, "series")
}
# ... one that holds a series of nothing but a series.yml
pk_series <- function(pkg, series, lib, ...) {
  pk_install(pkg, function(src) {
    d <- file.path(src, "inst", "series", series)
    dir.create(d, recursive = TRUE)
    writeLines(c(paste0("name: ", series), ...), file.path(d, "series.yml"))
  }, lib)
}

test_that("SR0298 the list has the series of the installed packages, found by series.yml, not loaded; a name once", {
  skip_on_cran()
  lib <- withr::local_tempdir()
  pk_series("pkone", "demo_v1", lib, "label: One")
  pk_series("pktwo", "demo_v1", lib, "label: Two")
  pk_series("pkthree", "site_v1", lib, "label: From a package")
  # (a package whose name says series and holds none)
  pk_install("tflspec.series", function(src) {
    dir.create(file.path(src, "inst", "series", "empty_v1"), recursive = TRUE)
    writeLines("x", file.path(src, "inst", "series", "empty_v1", "notes.txt"))
  }, lib)
  folder <- withr::local_tempdir()
  dir.create(file.path(folder, "site_v1"))
  writeLines(c("name: site_v1", "label: From a folder"), file.path(folder, "site_v1", "series.yml"))
  withr::local_libpaths(lib, action = "prefix")
  withr::local_options(tflspec.series_dir = folder)
  said <- testthat::capture_messages(l <- tfl_series_list())
  expect_match(said, "demo_v1 of the installed package pktwo is not listed", all = FALSE)
  expect_match(said, "site_v1 of the installed package pkthree is not listed", all = FALSE)
  expect_no_message(tfl_series_list())
  expect_identical(l$name[l$source == "installed"], "demo_v1")
  expect_identical(l$package[l$name == "demo_v1"], "pkone")
  expect_identical(l$label[l$name == "demo_v1"], "One")
  expect_identical(l$label[l$name == "site_v1"], "From a folder")
  expect_false("empty_v1" %in% l$name)
  expect_true(is.na(l$package[l$name == "tflspec_v1"]))
  expect_false(any(c("pkone", "pktwo", "pkthree") %in% loadedNamespaces()))
  # (the list's folder is what a reader is given)
  expect_identical(tfl_series_dir("demo_v1", dir = dirname(l$path[l$name == "demo_v1"])), l$path[l$name == "demo_v1"])
})

test_that("SR0298 nothing but the list looks into the installed packages", {
  withr::local_options(tflspec.series_dir = NULL)
  local_mocked_bindings(.series_installed = function(...) stop("the libraries were searched"))
  expect_error(tfl_series_list(), "the libraries were searched")
  d <- as_study(withr::local_tempdir())
  st <- tfl_read_study_spec(d)
  for (id in c("T-14-1-1", "L-1", "F-1")) {
    o <- tfl_read_output(file.path(d, "spec", "outputs", paste0(id, ".yml")))
    expect_no_error(suppressMessages(tfl_resolve_output(o, st)))
  }
  expect_no_error(tfl_setup_program("study_setup", study = st))
  expect_no_error(suppressMessages(tfl_check_spec(st, adam = FALSE)))
  expect_error(tfl_series_dir("demo_v1"), "no series \"demo_v1\"", fixed = TRUE)
})

test_that("SR0300 needs: is read as a DESCRIPTION file writes it; anything else is a sentence", {
  n <- function(x) .series_needs(x, "demo_v1", "series.yml", "t")
  a <- n(list("tflspec (>= 0.1.0)", "cardx"))
  expect_identical(a$package, c("tflspec", "cardx"))
  expect_identical(a$op, c(">=", NA))
  expect_identical(a$version, c("0.1.0", NA))
  expect_identical(n("tflspec (>= 0.1.0), cardx"), a)
  expect_identical(nrow(n(NULL)), 0L)
  expect_identical(nrow(n(list())), 0L)
  # (the bundled series' form)
  expect_identical(n("tflspec (>= 0.x)")$version, "0")
  for (bad in list("tflspec 0.1", "tflspec (>= new)", "tflspec (=> 1.0)", "cardx (>= 1.)", 1, TRUE,
                   list(cardx = 0.3))) {
    expect_error(n(bad), "series \"demo_v1\": needs: is a list of packages", fixed = TRUE, info = format(bad))
  }
  d <- withr::local_tempdir()
  dir.create(file.path(d, "demo_v1"))
  writeLines(c("name: demo_v1", "needs: [cardx 0.3]"), file.path(d, "demo_v1", "series.yml"))
  expect_error(tfl_series_read("demo_v1", dir = d), "got `cardx 0.3`", fixed = TRUE)
})

test_that("SR0300 a report stops when a package its series needs is not installed or is another version", {
  withr::local_options(tflspec.series_dir = NULL)
  d <- as_study(withr::local_tempdir())
  f <- file.path(d, "spec", "series", "tflspec_v1", "series.yml")
  y <- readLines(f, encoding = "UTF-8")
  # a report on a layout, and one that names styles only (L-1)
  make <- function(needs, id) {
    writeLines(sub("^needs:.*$", paste0("needs: ", needs), y), f, useBytes = TRUE)
    tryCatch({
      suppressMessages(tfl_resolve_output(tfl_read_output(file.path(d, "spec", "outputs", paste0(id, ".yml"))),
                                          tfl_read_study_spec(d)))
      "made"
    }, error = conditionMessage)
  }
  have <- paste(utils::packageVersion("tflspec"), "is installed")
  for (id in c("T-14-1-1", "L-1")) {
    expect_identical(make("[tflspec (>= 0.0.1), stats, R (>= 3.0)]", id), "made")
    old <- make("[tflspec (>= 99.0)]", id)
    expect_match(old, "series tflspec_v1 needs tflspec (>= 99.0)", fixed = TRUE)
    expect_match(old, have, fixed = TRUE)
    expect_match(make("[no.such.package.x]", id), "needs no.such.package.x; it is not installed", fixed = TRUE)
  }
  # (a check of the study says it, and goes on)
  writeLines(sub("^needs:.*$", "needs: no.such.package.x", y), f, useBytes = TRUE)
  r <- suppressMessages(tfl_check_spec(tfl_read_study_spec(d), adam = FALSE))
  expect_true(any(grepl("needs no.such.package.x", r$message, fixed = TRUE)))
})

test_that("SR0300 study_setup.R checks the packages a program uses, not tflspec", {
  lines <- function(x) .setup_series_needs_lines(.setup_series_needs(list(
    list(name = "demo_v1", needs = .series_needs(x, "demo_v1", "series.yml", "t")))))
  run <- function(x) tryCatch({
    eval(parse(text = lines(x)), envir = new.env())
    "ran"
  }, error = conditionMessage)
  expect_identical(lines("tflspec (>= 99.0)"), character())
  expect_identical(run("tflspec (>= 99.0), stats (>= 0.1), R (>= 3.0)"), "ran")
  expect_identical(run("stats (>= 99.0)"),
                   paste0("Series demo_v1 needs stats (>= 99.0); ", utils::packageVersion("stats"), " is installed."))
  expect_identical(run("R (>= 99.0)"), paste0("Series demo_v1 needs R (>= 99.0); ", getRversion(), " is installed."))
  for (x in c("no.such.package.x", "no.such.package.x (>= 1)")) {
    expect_match(run(x), "needs no.such.package.x.*; it is not installed[.]$")
  }
  # (and the study's program has them)
  withr::local_options(tflspec.series_dir = NULL)
  d <- as_study(withr::local_tempdir())
  f <- file.path(d, "spec", "series", "tflspec_v1", "series.yml")
  writeLines(sub("^needs:.*$", "needs: [tflspec (>= 0.x), stats (>= 99.0)]", readLines(f, encoding = "UTF-8")), f,
             useBytes = TRUE)
  setup <- tfl_setup_program("study_setup", study = tfl_read_study_spec(d))
  expect_true(any(grepl("packageVersion(\"stats\") >= \"99.0\"", setup, fixed = TRUE)))
  expect_false(any(grepl("packageVersion(\"tflspec\")", setup, fixed = TRUE)))
})

test_that("SR0298 SR0293 a report on a package's series: the study's copy, its R function from the package", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  withr::local_options(tflspec.series_dir = NULL)
  lib <- withr::local_tempdir()
  from <- normalizePath(test_path("fixtures", "series-fns"))
  # the fixture series as a package: its function in R/ and man/, the series in inst/
  pk_install("demoseries", function(src) {
    dir.create(file.path(src, "inst", "series"), recursive = TRUE)
    file.copy(file.path(from, "demo_v1"), file.path(src, "inst", "series"), recursive = TRUE)
    s <- file.path(src, "inst", "series", "demo_v1")
    file.rename(file.path(s, "R"), file.path(src, "R"))
    v1 <- tfl_series_dir("tflspec_v1")
    file.copy(file.path(v1, "templates", c("page_standard.yml", "standard_figure.yml")), file.path(s, "templates"))
    part <- setdiff(list.files(v1, "[.]yml$"), "series.yml")
    file.copy(file.path(v1, part), s)
    dir.create(file.path(src, "man"))
    writeLines(c("\\name{demo_curves}", "\\alias{demo_curves}", "\\title{Curves}",
                 "\\usage{demo_curves(data, strata, risktable = TRUE, linewidth = 0.5)}",
                 "\\arguments{\\item{data}{The rows.}\\item{strata}{The groups.}",
                 "\\item{risktable}{The table.}\\item{linewidth}{The width.}}", "\\description{Curves.}",
                 "\\section{tflspec}{", "\\preformatted{stage: mapping", "figure: plot", "rank: 150", "args:",
                 "  strata: \\{type: column\\}", "  risktable: \\{type: logical\\}", "}}"),
               file.path(src, "man", "demo_curves.Rd"))
  }, lib, export = "demo_curves")
  withr::local_libpaths(lib, action = "prefix")
  withr::defer(if (isNamespaceLoaded("demoseries")) unloadNamespace("demoseries"))
  l <- tfl_series_list()
  path <- l$path[l$name == "demo_v1"]
  expect_identical(l$package[l$name == "demo_v1"], "demoseries")
  # the study, its copy of the series the package's folder
  d <- as_study(withr::local_tempdir())
  file.copy(path, file.path(d, "spec", "series"), recursive = TRUE)
  # (one series a study, #1083)
  unlink(file.path(d, "spec", "series", "tflspec_v1"), recursive = TRUE)
  unlink(list.files(file.path(d, "spec", "outputs"), full.names = TRUE))
  writeLines(c("id: F-DEMO", "label: a fictional figure", "kind: figure", "template:", "  name: demo_v1/demo_fig"),
             file.path(d, "spec", "outputs", "F-DEMO.yml"))
  st <- tfl_read_study_spec(d)
  o <- tfl_resolve_output(tfl_read_output(file.path(d, "spec", "outputs", "F-DEMO.yml")), st)
  expect_match(paste(tfl_content_code(o, study = st), collapse = "\n"), "content <- demo_curves(", fixed = TRUE)
  expect_true("library(demoseries)" %in% tfl_setup_program("study_setup", study = st))
  # (run: the package's function draws; the records are given as made)
  withr::local_package("demoseries", character.only = TRUE, lib.loc = lib)
  p <- suppressMessages(suppressWarnings(tfl_content_run(o, list(adtte = adtte, adtte_sub = adtte), study = st)))
  expect_s3_class(p, "ggplot")
  expect_true(any(vapply(p$layers, function(l) inherits(l$stat, "StatEcdf"), NA)))
})

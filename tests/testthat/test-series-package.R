# A series in an installed R package (R/series_list.R, R/series_needs.R; spec
# 1-3-5 SR0298, 1-3-6 SR0300): found by its series.yml, what it needs, and
# the same report from each form of a series.  Invented packages, built and
# installed in a library of the test.

# an installed package `pkg` with the series `series`, whose folder `fill(dir)` writes
pk_install <- function(pkg, series, fill, lib, root = withr::local_tempdir()) {
  src <- file.path(root, pkg)
  dir.create(file.path(src, "inst", "series", series), recursive = TRUE)
  writeLines(c(paste0("Package: ", pkg), "Version: 0.0.1", "Title: An Invented Series",
               "Description: For a test.", "License: GPL-3"), file.path(src, "DESCRIPTION"))
  writeLines(character(), file.path(src, "NAMESPACE"))
  fill(file.path(src, "inst", "series", series))
  utils::install.packages(src, lib = lib, repos = NULL, type = "source", quiet = TRUE)
  file.path(lib, pkg, "series")
}
pk_yml <- function(name, ...) function(dir) writeLines(c(paste0("name: ", name), ...), file.path(dir, "series.yml"))

test_that("SR0298 the list has the series of the installed packages, found by series.yml; two of one name are two rows", {
  skip_on_cran()
  lib <- withr::local_tempdir()
  pk_install("pkone", "demo_v1", pk_yml("demo_v1", "label: One"), lib)
  pk_install("pktwo", "demo_v1", pk_yml("demo_v1", "label: Two"), lib)
  # (a package whose name says series and holds none; a series.yml that does not read)
  pk_install("pkseries", "other", function(dir) writeLines("x", file.path(dir, "notes.txt")), lib)
  pk_install("pkbad", "bad_v1", pk_yml("another_v1"), lib)
  withr::local_libpaths(lib, action = "prefix")
  withr::local_options(tflspec.series_dir = NULL)
  expect_message(l <- tfl_series_list(), "bad_v1 of the installed package pkbad")
  expect_no_message(tfl_series_list())
  got <- l[l$package %in% c("pkone", "pktwo", "pkseries", "pkbad"), ]
  expect_identical(got$package, c("pkone", "pktwo"))
  expect_identical(got$name, rep("demo_v1", 2L))
  expect_identical(got$label, c("One", "Two"))
  expect_identical(unique(got$source), "installed")
  expect_true(is.na(l$package[l$name == "tflspec_v1"]))
  # (not loaded by the look; and only the list looks there)
  expect_false("pkone" %in% loadedNamespaces())
  expect_error(tfl_series_dir("demo_v1"), "no series \"demo_v1\"", fixed = TRUE)
  expect_identical(tfl_series_dir("demo_v1", dir = dirname(got$path[2L])), got$path[2L])
})

test_that("SR0300 needs: is read as a DESCRIPTION file writes it", {
  n <- function(x) .series_needs(x, "demo_v1", "series.yml", "t")
  a <- n(list("tflspec (>= 0.1.0)", "cardx"))
  expect_identical(a$package, c("tflspec", "cardx"))
  expect_identical(a$op, c(">=", NA))
  expect_identical(a$version, c("0.1.0", NA))
  expect_identical(n("tflspec (>= 0.1.0), cardx"), a)
  expect_identical(nrow(n(NULL)), 0L)
  expect_identical(nrow(n(list())), 0L)
  # (the form of the bundled series' first copies)
  expect_identical(n("tflspec (>= 0.x)")$version, "0")
  for (bad in list("tflspec 0.1", "tflspec (>= new)", "tflspec (=> 1.0)", 1)) {
    expect_error(n(bad), "needs: is a list of packages", info = format(bad))
  }
})

test_that("SR0300 a report of a series stops when a package it needs is missing or another version", {
  d <- as_study(withr::local_tempdir())
  f <- file.path(.study_series_root(d), "tflspec_v1", "series.yml")
  y <- readLines(f, encoding = "UTF-8")
  make <- function(needs) {
    writeLines(sub("^needs:.*$", paste0("needs: ", needs), y), f, useBytes = TRUE)
    tryCatch({
      tfl_resolve_output(tfl_read_output(file.path(d, "spec", "outputs", "L-1.yml")), tfl_read_study_spec(d))
      "made"
    }, error = conditionMessage)
  }
  expect_identical(make("[tflspec (>= 0.0.1), dplyr]"), "made")
  # (a copy made before this form: any version)
  expect_identical(make("tflspec (>= 0.x)"), "made")
  old <- make("[tflspec (>= 99.0)]")
  expect_match(old, "series tflspec_v1 needs tflspec (>= 99.0)", fixed = TRUE)
  expect_match(old, paste(utils::packageVersion("tflspec"), "is installed"), fixed = TRUE)
  expect_match(make("[no.such.package.x]"), "needs no.such.package.x; it is not installed", fixed = TRUE)
})

test_that("SR0300 study_setup.R checks the packages a program uses, not tflspec", {
  lines <- function(x) .setup_series_needs_lines(.setup_series_needs(list(
    list(name = "demo_v1", needs = .series_needs(x, "demo_v1", "series.yml", "t")))))
  expect_identical(lines("tflspec (>= 99.0)"), character())
  expect_silent(eval(parse(text = lines("tflspec (>= 99.0), dplyr (>= 0.1), R (>= 3.0)"))))
  expect_error(eval(parse(text = lines("dplyr (>= 99.0)"))), "Series demo_v1 needs dplyr (>= 99.0).", fixed = TRUE)
  expect_error(eval(parse(text = lines("no.such.package.x"))), "needs no.such.package.x", fixed = TRUE)
})

test_that("the bundled series: its needs: is read, and this tflspec meets it", {
  s <- tfl_series_read("tflspec_v1", dir = system.file("series", package = "tflspec"))
  expect_identical(s$needs$package, "tflspec")
  expect_false(is.na(s$needs$version))
  expect_no_error(.series_needs_check(s, "t"))
})

test_that("a report is the same RTF from a series copied, in a folder, and in an installed package", {
  skip_on_cran()
  skip_if_not_installed("rtfreporter")
  withr::local_options(tflspec.series_dir = NULL)
  # (a study of this series and this report only)
  d <- as_study(withr::local_tempdir())
  unlink(list.files(file.path(d, "spec", "outputs"), full.names = TRUE))
  unlink(file.path(.study_series_root(d), "tflspec_v1"), recursive = TRUE)
  writeLines(c("id: T-DM", "kind: table", "label: Demographics", "template:", "  name: demo_v1/t_summary",
               "  from: ADSL", "  population: SAF", "  by: [TRT01A]", "  continuous: [AGE]", "  categorical: [SEX]"),
             file.path(d, "spec", "outputs", "T-DM.yml"))
  root <- .study_series_root(d)
  # the bundled series' t_summary as a series of its own
  fill <- function(dir) {
    from <- file.path(system.file("series", package = "tflspec"), "tflspec_v1")
    y <- readLines(file.path(from, "series.yml"), encoding = "UTF-8")
    y <- y[!grepl("^package:", y)]
    writeLines(sub("^name: tflspec_v1", "name: demo_v1", y), file.path(dir, "series.yml"), useBytes = TRUE)
    # (with the part SPEC files a study's one series holds: SR0422)
    part <- setdiff(list.files(from, "[.]yml$"), "series.yml")
    file.copy(file.path(from, part), dir)
    dir.create(file.path(dir, "templates"))
    file.copy(file.path(from, "templates", c("t_summary.yml", "page_standard.yml", "style_table.yml")),
              file.path(dir, "templates"))
  }
  folder <- withr::local_tempdir()
  dir.create(file.path(folder, "demo_v1"))
  fill(file.path(folder, "demo_v1"))
  installed <- pk_install("pkdemo", "demo_v1", fill, withr::local_tempdir())
  rtf <- function(series_dir = NULL) {
    st <- suppressMessages(tfl_read_study_spec(d, series_dir = series_dir))
    o <- tfl_resolve_output(tfl_read_output(file.path(d, "spec", "outputs", "T-DM.yml")), st)
    ard <- suppressWarnings(suppressMessages(tfl_build_ard(st, dir = d, output_id = "T-DM", save = FALSE)))
    p <- suppressWarnings(suppressMessages(tfl_content_run(o, ard[ard$output_id %in% "T-DM", ], study = st)))
    f <- withr::local_tempfile(fileext = ".rtf")
    suppressMessages(rtfreporter::generate_rtfreport(tfl_report(o, content = p, study = st), f, overwrite = TRUE))
    x <- readLines(f, warn = FALSE)
    x[!grepl("[0-9]{2}:[0-9]{2}\\\\cell|\\\\creatim", x)]
  }
  by_folder <- rtf(folder)
  by_package <- rtf(installed)
  file.copy(file.path(folder, "demo_v1"), root, recursive = TRUE)
  by_copy <- rtf()
  expect_true(any(grepl("60.1 (9.59)", by_copy, fixed = TRUE)))
  expect_identical(by_folder, by_copy)
  expect_identical(by_package, by_copy)
})

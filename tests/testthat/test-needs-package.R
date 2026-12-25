# A report whose numbers come from a package of its own (inst/ard/needs.csv: the risk
# difference's interval, ratesci) says so before any data is read: its program's first
# lines, an ARD made in the session and tfl_check_spec().  The package is missing by a mock.

np_study <- function(env = parent.frame()) {
  d <- file.path(withr::local_tempdir(.local_envir = env), "s")
  suppressMessages(tplfig_study(d, c("adsl", "adae"), id = "NP-1"))
  suppressMessages(copy_series_templates(d, "tflspec_v1/t_hierarchy"))
  tpl <- c("kind: table", "label: AE", "template:", "  name: tflspec_v1/t_hierarchy", "  from: ADAE",
           "  population: SAF", "  by: TRT01A")
  o <- file.path(d, "spec", "outputs")
  writeLines(c("id: N-DIFF", tpl, "  ref_group: Control"), file.path(o, "N-DIFF.yml"))
  writeLines(c("id: N-PLAIN", tpl), file.path(o, "N-PLAIN.yml"))
  d
}
np_text <- "The confidence interval of the risk difference needs the package ratesci: install.packages(\"ratesci\")"

test_that("the needs of a program are the functions it calls, not the ones it carries", {
  expect_identical(.needs_of("x <- ard |> ard_risk_diff(ref_group = \"P\")")$package, "ratesci")
  expect_identical(nrow(.needs_of(c("ard_risk_diff <- function(ard) 1", "each <- function(a) ard_risk_diff(a)"))), 0L)
  expect_identical(nrow(.needs_of("# ard_risk_diff() is not called")), 0L)
  expect_null(.needs_lines("x <- 1"))
})

test_that("the ARD program stops at its start, before the study's setup and its data; a report without the difference has no such line", {
  skip_if_not_installed("haven")
  d <- np_study()
  st <- tfl_read_study_spec(d)
  sp <- .ard_spec_of_study(st)
  prog <- function(id) unlist(strsplit(unlist(tfl_ard_program(sp$spec, id, dir = d, codelists = sp$codelists)), "\n", fixed = TRUE))
  p <- prog("N-DIFF")
  at <- grep("requireNamespace(\"ratesci\"", p, fixed = TRUE)
  expect_length(at, 1L)
  expect_lt(at, grep("study_setup.R", p, fixed = TRUE)[1L])
  expect_lt(at, grep("adsl", p, fixed = TRUE)[1L])
  # the line itself, on a PC without the package
  no <- new.env(parent = baseenv())
  no$requireNamespace <- function(...) FALSE
  expect_error(eval(parse(text = p[at]), no), np_text, fixed = TRUE)
  expect_false(any(grepl("ratesci", prog("N-PLAIN"), fixed = TRUE)))
})

test_that("an ARD made in the session says it before the data are read", {
  skip_if_not_installed("haven")
  d <- np_study()
  st <- tfl_read_study_spec(d)
  # (no data at all: the package is said first)
  unlink(list.files(d, "[.]xpt$", recursive = TRUE, full.names = TRUE))
  local_mocked_bindings(.needs_installed = function(pkg) FALSE)
  expect_error(tfl_build_ard(st, dir = d, output_id = "N-DIFF", save = FALSE), np_text, fixed = TRUE)
})

test_that("tfl_check_spec() has one error a report that needs it, the user's to settle; none when it is installed", {
  skip_if_not_installed("haven")
  d <- np_study()
  row <- function() {
    p <- suppressMessages(tfl_check_spec(d, build = FALSE))
    as.data.frame(p[p$part %in% "program" & grepl("ratesci", p$message, fixed = TRUE), ])
  }
  local_mocked_bindings(.needs_installed = function(pkg) FALSE)
  p <- row()
  expect_identical(p$output_id, "N-DIFF")
  expect_identical(c(p$level, p$settled_by, p$item), c("error", "user", "package ratesci"))
  expect_match(p$message, np_text, fixed = TRUE)
  local_mocked_bindings(.needs_installed = function(pkg) TRUE)
  expect_identical(nrow(row()), 0L)
})

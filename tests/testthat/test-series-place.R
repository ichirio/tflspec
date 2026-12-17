# Where the series of a study's reports are read from (R/series_place.R; spec
# 1-2-1-4): the study's copy, the folder given with the study, the option
# tflspec.series_dir.  Fictional studies only.

# the sample study of the program tests, its series kept in it, or moved to a
# folder outside it (attribute "series_dir")
sp_study <- function(outside = TRUE, env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  file.copy(test_path("fixtures", "programs-family", "study", "sample"), root, recursive = TRUE)
  d <- file.path(root, "sample")
  if (outside) {
    to <- file.path(root, "shared")
    dir.create(to)
    from <- .study_series_root(d)
    file.copy(list.files(from, full.names = TRUE), to, recursive = TRUE)
    unlink(from, recursive = TRUE)
    attr(d, "shared") <- to
  }
  d
}
sp_path <- function(d) as.character(d)

# every report's programs, the study's folder out of their text
sp_programs <- function(d, st) {
  outs <- tfl_read_outputs(sp_path(d))
  lapply(outs, function(o) suppressWarnings(suppressMessages(list(
    report = tfl_report_code(o, study = st),
    ard = tfl_ard_code(st, output_id = o$id, save = FALSE)))))
}

test_that("a series outside the study makes the reports its copy makes: by the argument, and by the option", {
  skip_on_cran()
  withr::local_options(tflspec.series_dir = NULL)
  d0 <- sp_study(outside = FALSE)
  want <- sp_programs(d0, tfl_read_study_spec(sp_path(d0)))
  d <- sp_study()
  st <- suppressMessages(tfl_read_study_spec(sp_path(d), series_dir = attr(d, "shared")))
  expect_identical(sp_programs(d, st), want)
  st0 <- tfl_read_study_spec(sp_path(d0))
  for (k in c("series_tokens", "codelists", "options")) expect_identical(st[[k]], st0[[k]], info = k)
  withr::local_options(tflspec.series_dir = attr(d, "shared"))
  st2 <- suppressMessages(tfl_read_study_spec(sp_path(d)))
  # (the study keeps its folder when the option is gone: the makers unset it)
  withr::local_options(tflspec.series_dir = NULL)
  expect_identical(sp_programs(d, st2), want)
})

test_that("a company's series that only `series_dir` gives: every report is read and made on it", {
  skip_on_cran()
  withr::local_options(tflspec.series_dir = NULL)
  d0 <- sp_study(outside = FALSE)
  want <- sp_programs(d0, tfl_read_study_spec(sp_path(d0)))
  d <- sp_study()
  shared <- attr(d, "shared")
  file.rename(file.path(shared, "tflspec_v1"), file.path(shared, "acme_v1"))
  for (f in list.files(c(file.path(shared, "acme_v1"), file.path(sp_path(d), "spec")), "[.]ya?ml$",
                       recursive = TRUE, full.names = TRUE)) {
    writeLines(gsub("tflspec_v1", "acme_v1", readLines(f, encoding = "UTF-8"), fixed = TRUE), f, useBytes = TRUE)
  }
  st <- suppressMessages(tfl_read_study_spec(sp_path(d), series_dir = shared))
  got <- sp_programs(d, st)
  # (the names alone apart: study.yml's own code has one in a comment)
  same <- function(p) lapply(p, lapply, function(x) gsub("tflspec_v1", "acme_v1", x, fixed = TRUE))
  expect_identical(same(got), same(want))
  expect_identical(names(.study_series_outside(st$dir)), "acme_v1")
  # (a report file is read as the study's: what a report SPEC may not write stops)
  f <- file.path(sp_path(d), "spec", "outputs", "T-TWICE.yml")
  writeLines(c("id: T-TWICE", "label: a fictional table", "kind: table", "template:", "  name:",
               "    - acme_v1/page_standard", "    - acme_v1/style_table", "content:",
               "  - plan_digits: {digits: 1}", "  - plan_digits: {digits: 2}"), f)
  expect_error(tfl_read_outputs(st$dir), "plan_digits")
  r <- suppressWarnings(suppressMessages(tfl_check_spec(st, output_id = "T-TWICE", adam = FALSE)))
  expect_true(any(r$level == "error" & grepl("plan_digits", r$message)))
})

test_that("the order: the study's copy, whole; the argument; the option", {
  d <- sp_study(outside = FALSE)
  own <- .study_series_root(d)
  series <- list.files(own)[[1L]]
  a <- withr::local_tempdir()
  b <- withr::local_tempdir()
  file.copy(file.path(own, series), a, recursive = TRUE)
  file.copy(file.path(own, series), b, recursive = TRUE)
  withr::local_options(tflspec.series_dir = b)
  at <- function(st) normalizePath(suppressMessages(.study_series_path(st$dir, series)), "/")
  inside <- normalizePath(file.path(own, series), "/")
  expect_identical(at(tfl_read_study_spec(sp_path(d), series_dir = a)), inside)
  # a template its copy has not is not read elsewhere
  unlink(file.path(own, series, "templates", "t_summary.yml"))
  st <- tfl_read_study_spec(sp_path(d), series_dir = a)
  expect_error(.template_file(paste0(series, "/t_summary"), st$dir), "is not copied into the study")
  # no copy: the argument's, then the option's
  unlink(file.path(own, series), recursive = TRUE)
  expect_identical(at(suppressMessages(tfl_read_study_spec(sp_path(d), series_dir = a))),
                   normalizePath(file.path(a, series), "/"))
  expect_identical(at(suppressMessages(tfl_read_study_spec(sp_path(d)))), normalizePath(file.path(b, series), "/"))
})

test_that("no place: an error with the line to write, for the bundled series too", {
  withr::local_options(tflspec.series_dir = NULL)
  d <- sp_study()
  st <- tfl_read_study_spec(sp_path(d))
  o <- tfl_read_outputs(sp_path(d))[[1L]]
  e <- expect_error(tfl_resolve_output(o, st), "tflspec_v1")
  expect_match(conditionMessage(e), "series_dir = system.file(\"series\", package = \"tflspec\")", fixed = TRUE)
  expect_match(.study_series_hint("study", "acme_v1"), "series_dir = \"<the folder that holds acme_v1>\"", fixed = TRUE)
  expect_null(.series_fns_of("tflspec_v1", st$dir))
  expect_error(tfl_read_study_spec(sp_path(d), series_dir = file.path(d, "nothere")), "no folder")
  expect_error(tfl_read_study_spec(sp_path(d), series_dir = file.path(attr(d, "shared"), "tflspec_v1")),
               "the folder above")
})

test_that("a series outside the study is said once, and is a row of the check", {
  withr::local_options(tflspec.series_dir = NULL)
  d <- sp_study()
  expect_message(st <- tfl_read_study_spec(sp_path(d), series_dir = attr(d, "shared")),
                 "series tflspec_v1 is read from .*shared/tflspec_v1, not from a copy in the study")
  expect_no_message(tfl_read_study_spec(sp_path(d), series_dir = attr(d, "shared")))
  r <- suppressWarnings(suppressMessages(tfl_check_spec(st, adam = FALSE)))
  r <- r[r$part == "file" & r$item == "tflspec_v1", ]
  expect_identical(r$level, "note")
  expect_match(r$message, "not from a copy in the study")
})

test_that("study_setup.R loads the functions of a series outside the study from its folder, written in it", {
  root <- withr::local_tempdir()
  d <- as_study(root)
  shared <- withr::local_tempdir()
  file.copy(test_path("fixtures", "series-fns", "demo_v1"), shared, recursive = TRUE)
  unlink(.study_series_root(d), recursive = TRUE)
  writeLines(c("id: F-DEMO", "label: a fictional figure", "kind: figure", "template:",
               "  name: demo_v1/demo_fig"), file.path(d, "spec", "outputs", "F-DEMO.yml"))
  withr::local_options(tflspec.series_dir = shared)
  st <- suppressMessages(tfl_read_study_spec(d))
  s <- .setup_series_fns("demo_v1", st, "t")
  x <- paste(.setup_series_fns_lines(s), collapse = "\n")
  expect_match(x, normalizePath(file.path(shared, "demo_v1", "R"), "/"), fixed = TRUE)
  expect_false(grepl("path_spec|tflspec.series_dir", x))
  # (it runs in a session that has not the option)
  withr::local_options(tflspec.series_dir = NULL)
  e <- new.env()
  eval(parse(text = x), e)
  expect_true(is.function(e$demo_curves))
})

test_that("the option tflspec.series_copy_only: the option's folder is only a place to copy from", {
  d <- sp_study()
  withr::local_options(tflspec.series_dir = attr(d, "shared"), tflspec.series_copy_only = TRUE)
  st <- tfl_read_study_spec(sp_path(d))
  o <- tfl_read_outputs(sp_path(d))[[1L]]
  expect_error(tfl_resolve_output(o, st), "is not copied into the study|copies no series")
  expect_error(tfl_template_resolve(tfl_read_outputs(sp_path(d))[["T-14-1-2"]], study = sp_path(d)),
               "is not copied into the study")
  # (a study with no report file yet reads)
  new <- withr::local_tempdir()
  dir.create(file.path(new, "spec"))
  expect_s3_class(tfl_read_study_spec(new, series_dir = attr(d, "shared")), "tfl_study_spec")
  # (given with the study, it is read)
  st <- suppressMessages(tfl_read_study_spec(sp_path(d), series_dir = attr(d, "shared")))
  expect_s3_class(suppressWarnings(tfl_resolve_output(o, st)), "tfl_output")
})

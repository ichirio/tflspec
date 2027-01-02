# The files of a study's copy of its series that this tflspec refuses, by path
# (.check_copied_files()): the errors tfl_check_spec() gives on them, made by the
# same functions.  Made-up study: a copy of the shipped sample folder.

cc_study <- function(env = parent.frame()) {
  # (forward slashes: the messages compared name the files)
  d <- normalizePath(withr::local_tempdir("copied", .local_envir = env), winslash = "/")
  file.copy(list.files(system.file("extdata", "spec-yaml", package = "tflspec"), full.names = TRUE), d, recursive = TRUE)
  unlink(file.path(d, "spec", "series"), recursive = TRUE)
  to <- file.path(d, "spec", "series")
  dir.create(to, recursive = TRUE)
  file.copy(tfl_series_dir("tflspec_v1"), to, recursive = TRUE)
  d
}
cc_add <- function(d, series, file, lines) {
  f <- file.path(d, "spec", "series", series, file)
  writeLines(c(readLines(f, warn = FALSE), lines), f)
}

test_that("a copy as shipped: none is refused", {
  expect_identical(.check_copied_files(cc_study()), data.frame(file = character(), message = character()))
})

test_that("each refused file is named by its path, a series beside it with the same names not (SR1525)", {
  d <- cc_study()
  # (a second copied series with the same file names, all of them read)
  file.copy(file.path(d, "spec", "series", "tflspec_v1"), file.path(d, "spec"), recursive = TRUE)
  file.rename(file.path(d, "spec", "tflspec_v1"), file.path(d, "spec", "series", "zz_other"))
  sy <- file.path(d, "spec", "series", "zz_other", "series.yml")
  writeLines(sub("^name: .*$", "name: zz_other", readLines(sy, warn = FALSE)), sy)
  expect_identical(nrow(.check_copied_files(d)), 0L)
  # an old key of the file's own form; a map its reader does not close; a file that is no YAML;
  # a key options.yml does not take; a part file that is no part
  cc_add(d, "tflspec_v1", "templates/f_forest_hr.yml", "figure: forest_hr")
  cc_add(d, "tflspec_v1", "templates/style_figure.yml", character())
  sf <- file.path(d, "spec", "series", "tflspec_v1", "templates", "style_figure.yml")
  writeLines(sub("^( +)colours:", "\\1colors:", readLines(sf, warn = FALSE)), sf)
  cc_add(d, "tflspec_v1", "templates/t_shift.yml", "label: [")
  cc_add(d, "tflspec_v1", "options.yml", "tokns: {A: b}")
  cc_add(d, "tflspec_v1", "ard_methods.yml", "zzz: [")
  r <- .check_copied_files(d)
  expect_setequal(r$file, paste0("series/tflspec_v1/", c(
    "templates/f_forest_hr.yml", "templates/style_figure.yml", "templates/t_shift.yml", "options.yml", "ard_methods.yml")))
  expect_match(r$message[r$file == "series/tflspec_v1/templates/f_forest_hr.yml"], "`figure`", fixed = TRUE)
  expect_match(r$message[r$file == "series/tflspec_v1/templates/style_figure.yml"], "write `figure_style: colours:`", fixed = TRUE)
  # the same errors are the check's: no second list of rules
  k <- tfl_check_spec(d, output_id = NULL)
  k <- k[k$level == "error" & is.na(k$output_id) & k$part == "file", ]
  expect_true(all(r$message %in% k$message))
  # (a template no report uses that does not read was passed over; it is the check's error now)
  expect_true(any(startsWith(k$item, "t_shift.yml")))
})

test_that("a param's error is said on the file that writes the param, not on those that extend it (SR0073)", {
  d <- cc_study()
  f <- file.path(d, "spec", "series", "tflspec_v1", "templates", "t_shift.yml")
  y <- readLines(f, warn = FALSE)
  writeLines(append(y, c("  spare_param:", "    type: string"), grep("^params:", y)[1L]), f)
  r <- .check_copied_files(d)
  expect_identical(r$file, "series/tflspec_v1/templates/t_shift.yml")
  expect_match(r$message, "has no `step:`", fixed = TRUE)
})

test_that("a note is no refusal (SR1537)", {
  d <- cc_study()
  f <- file.path(d, "spec", "series", "tflspec_v1", "templates", "t_shift.yml")
  y <- readLines(f, warn = FALSE)
  writeLines(append(y, c("  spare_param:", "    type: string", "    step: data"), grep("^params:", y)[1L]), f)
  expect_true(any(tfl_check_spec(d)$item == "t_shift.yml: spare_param"))
  expect_identical(nrow(.check_copied_files(d)), 0L)
})

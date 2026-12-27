# SR0422 (spec 5-11-11, canon 12-12): the part SPEC standards (options,
# ARD methods, ARD statistics, code templates, setup code) are the core
# series' files, inst/series/tflspec_v1/ beside series.yml; tflspec has none
# of its own.  With no study they are read through the series' folder
# (tfl_series_dir()); a study reads its copy of the series, and a part its
# copy has not is an error naming the part and where it belongs.

parts_files <- c("options.yml", "ard_methods.yml", "ard_statistics.yml",
                 "code_templates.yml", "setup_code.yml")

test_that("SR0422 the core series holds every part file, and tflspec reads them through its folder", {
  d <- tfl_series_dir("tflspec_v1")
  expect_true(all(file.exists(file.path(d, parts_files))))
  # (no standard left in tflspec itself)
  expect_identical(system.file("extdata", "standard", package = "tflspec"), "")
  expect_identical(tfl_ard_methods()$method,
                   tfl_read_ard_methods(file.path(d, "ard_methods.yml"))$method)
  expect_identical(tfl_ard_statistics(), tfl_read_ard_statistics(file.path(d, "ard_statistics.yml")))
  b <- tfl_builtin_standards()
  expect_identical(b$code_templates, tfl_read_code_templates(file.path(d, "code_templates.yml")))
  expect_identical(b$setup_code, tfl_read_setup_code(file.path(d, "setup_code.yml")))
})

test_that("SR0422 the series found first is read: a series folder by option is the core series", {
  base <- withr::local_tempdir()
  s <- file.path(base, "tflspec_v1")
  dir.create(s)
  file.copy(file.path(tfl_series_dir("tflspec_v1"), "series.yml"), s)
  tfl_write_code_templates(data.frame(name = "table_process", code = "data <- ard",
                                      note = NA_character_), file.path(s, "code_templates.yml"))
  withr::local_options(tflspec.series_dir = base)
  expect_identical(tflspec:::.series_part("code_templates")$code, "data <- ard")
  # a part the series has not: an error naming it and where it belongs, no
  # fallback to tflspec
  e <- expect_error(tfl_ard_methods(), class = "tflspec_part_missing")
  expect_match(conditionMessage(e), "Series tflspec_v1 .* has no ARD methods: no ard_methods.yml at")
  # (the file is missing, so compare its folder, which exists: a temp path
  # can be spelt two ways -- a Windows 8.3 short name, a macOS symlinked
  # prefix -- and only a path that exists is resolved, #1371)
  expect_identical(basename(e$file), "ard_methods.yml")
  expect_identical(normalizePath(dirname(e$file), "/", TRUE), normalizePath(s, "/", TRUE))
})

test_that("SR0422 a study reads its copy's part file; one the copy has not is an error with the fix", {
  st <- withr::local_tempdir()
  copy <- file.path(st, "spec", "series", "tflspec_v1")
  dir.create(copy, recursive = TRUE)
  file.copy(file.path(tfl_series_dir("tflspec_v1"), c("series.yml", "ard_methods.yml")), copy)
  expect_identical(tflspec:::.study_part_file(st, "methods"), file.path(copy, "ard_methods.yml"))
  e <- expect_error(tflspec:::.study_part_file(st, "statistics"), class = "tflspec_part_missing")
  expect_match(conditionMessage(e), "The study's copy of series tflspec_v1 has no ARD statistics: no ard_statistics.yml")
  expect_match(conditionMessage(e), "tflplanner::tfl_copy_templates(", fixed = TRUE)
  # a study with no copy of a series at all
  st2 <- withr::local_tempdir()
  dir.create(file.path(st2, "spec"))
  e <- expect_error(tflspec:::.study_part_file(st2, "code_templates"), class = "tflspec_part_missing")
  expect_match(conditionMessage(e), "has no copy of a series")
})

test_that("SR0422 tfl_check_spec(): a part the study's copy has not is an error row naming the file", {
  d <- withr::local_tempdir()
  file.copy(list.files(test_path("fixtures", "setup-family", "study"), full.names = TRUE), d,
            recursive = TRUE)
  unlink(file.path(d, "spec", "series", "tflspec_v1", "ard_statistics.yml"))
  r <- tfl_check_spec(d)
  row <- r[r$part == "file" & r$item == "ard_statistics.yml", , drop = FALSE]
  expect_identical(row$level, "error")
  expect_match(row$message, "has no ARD statistics")
  # (with the file, no such row)
  file.copy(file.path(tfl_series_dir("tflspec_v1"), "ard_statistics.yml"),
            file.path(d, "spec", "series", "tflspec_v1"))
  r <- tfl_check_spec(d)
  expect_false(any(r$part == "file" & r$item == "ard_statistics.yml"))
})

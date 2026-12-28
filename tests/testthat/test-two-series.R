# A study that copies two series (canon 12-04: no main series; SR0406): what
# belongs to a report is its own template's series'; the study's setup says
# no page; a part file or an R function the two say differently stops.

# The sample study with tflspec_v1 and a company's series beside it: a copy of
# tflspec_v1 under a name, label and package of its own and one template added
# (`look = TRUE`: another font, size and header too)
two_study <- function(look = FALSE, env = parent.frame()) {
  d <- fold_two(env)
  copy_series_templates(d, series = "tflspec_v1")
  root <- tflspec:::.study_series_root(d)
  to <- file.path(root, "acme_v1")
  dir.create(to)
  stopifnot(all(file.copy(list.files(tfl_series_dir("tflspec_v1"), full.names = TRUE), to, recursive = TRUE)))
  f <- file.path(to, "series.yml")
  y <- readLines(f, encoding = "UTF-8", warn = FALSE)
  y <- sub("^name: .*$", "name: acme_v1", y)
  y <- sub("^label: .*$", "label: Acme templates", y)
  y <- sub("^package: .*$", "package: acmev1", y)
  writeLines(y, f, useBytes = TRUE)
  t <- readLines(file.path(to, "templates", "t_dm_baseline.yml"), encoding = "UTF-8", warn = FALSE)
  writeLines(sub("^name: .*$", "name: t_acme_dm", t), file.path(to, "templates", "t_acme_dm.yml"), useBytes = TRUE)
  if (look) {
    p <- file.path(to, "templates", "page_standard.yml")
    y <- readLines(p, encoding = "UTF-8", warn = FALSE)
    y <- sub("font: Courier New, font_size_half_points: 18", "font: Arial, font_size_half_points: 16", y, fixed = TRUE)
    y <- sub("left: \"{COMPANY}\"", "left: \"ACME {COMPANY}\"", y, fixed = TRUE)
    writeLines(y, p, useBytes = TRUE)
  }
  o <- readLines(file.path(d, "outputs", "T-14-1-1.yml"), encoding = "UTF-8", warn = FALSE)
  o <- sub("^id: .*$", "id: T-14-1-2", o)
  writeLines(sub("tflspec_v1/", "acme_v1/", o, fixed = TRUE), file.path(d, "outputs", "T-14-1-2.yml"), useBytes = TRUE)
  d
}
# the sample study, its T-14-1-1 on tflspec_v1's page and look
fold_two <- function(env) {
  d <- withr::local_tempdir("two", .local_envir = env)
  file.copy(list.files(system.file("extdata", "spec-yaml", package = "tflspec"), full.names = TRUE), d,
            recursive = TRUE)
  f <- file.path(d, "outputs", "T-14-1-1.yml")
  l <- readLines(f, encoding = "UTF-8", warn = FALSE)
  l <- l[!grepl("^(extends|template):", l)]
  writeLines(append(l, "template: {name: tflspec_v1/page_standard+style_table}", after = grep("^kind:", l)[1L]),
             f, useBytes = TRUE)
  d
}

test_that("SR0406 the setup of a study of two series says the tokens and no page; each report's program its own series'", {
  d <- two_study(look = TRUE)
  s <- tfl_read_study_spec(d)
  one <- paste(tfl_report_setup_code(s), collapse = "\n")
  expect_match(one, "rtfreporter.tokens", fixed = TRUE)
  expect_no_match(one, "rtfreporter.font|header_|footer_")
  os <- tfl_read_outputs(d)
  code <- function(id) paste(tfl_report_code(os[[id]], setup = TRUE, study = s), collapse = "\n")
  a <- code("T-14-1-1")
  b <- code("T-14-1-2")
  expect_match(a, "\"Courier New\"", fixed = TRUE)
  expect_match(b, "\"Arial\"", fixed = TRUE)
  expect_match(b, "font_size_half_points = 16", fixed = TRUE)
  expect_match(b, "ACME {COMPANY}", fixed = TRUE)
  expect_no_match(a, "ACME|Arial")
  # (no object of the setup's named: it makes none)
  for (x in c(a, b)) expect_no_match(x, "header_page_standard|footer_page_standard")
})

test_that("SR0406 a study of one series has its page in the setup, as before", {
  d <- fold_two(environment())
  copy_series_templates(d, series = "tflspec_v1")
  s <- tfl_read_study_spec(d)
  one <- paste(tfl_report_setup_code(s), collapse = "\n")
  expect_match(one, "header_page_standard <- rtf_header", fixed = TRUE)
  a <- paste(tfl_report_code(tfl_read_outputs(d)[[1L]], setup = TRUE, study = s), collapse = "\n")
  expect_match(a, "footer_page_standard", fixed = TRUE)
  expect_no_match(a, "font_size_half_points = 18", fixed = TRUE)
})

test_that("a study of two series goes to the sheets and back, each report on its own series", {
  d <- two_study(look = TRUE)
  sh <- suppressMessages(suppressWarnings(tfl_sheets_from_yaml(d)))
  r <- sh$table$report
  expect_identical(r$template[match(c("T-14-1-1", "T-14-1-2"), r$output_id)],
                   c("tflspec_v1/page_standard | tflspec_v1/style_table", "acme_v1/page_standard | acme_v1/style_table"))
  # (with no series named: every report names its own)
  to <- withr::local_tempdir()
  suppressMessages(suppressWarnings(tfl_yaml_from_sheets(sh, to, overwrite = TRUE)))
  tpl <- vapply(tfl_read_outputs(to), function(o) paste(unlist(o$template$name), collapse = "+"), "")
  expect_match(tpl[["T-14-1-2"]], "^acme_v1/")
  expect_match(tpl[["T-14-1-1"]], "^tflspec_v1/")
})

test_that("a part file two series say the same is read; one they say differently stops, naming both and what to do", {
  d <- two_study()
  root <- tflspec:::.study_series_root(d)
  expect_silent(f <- tflspec:::.study_part_file(d, "statistics"))
  expect_identical(basename(f), "ard_statistics.yml")
  # (a comment is no difference)
  g <- file.path(root, "acme_v1", "ard_statistics.yml")
  y <- readLines(g, encoding = "UTF-8", warn = FALSE)
  writeLines(c(y, "# Acme's"), g, useBytes = TRUE)
  expect_silent(tflspec:::.study_part_file(d, "statistics"))
  st <- tfl_read_ard_statistics(g)
  st$fmt[match("mean", st$statistic)] <- "3"
  tfl_write_ard_statistics(st, g)
  e <- expect_error(tflspec:::.study_part_file(d, "statistics"), class = "tflspec_part_differs")
  expect_match(conditionMessage(e), "series acme_v1 and tflspec_v1 have different ARD statistics (ard_statistics.yml)", fixed = TRUE)
  expect_match(conditionMessage(e), "Keep ard_statistics.yml the same in both series, or keep one series in the study.", fixed = TRUE)
  # a report's own series named: that one's
  expect_identical(tflspec:::.study_part_file(d, "statistics", "acme_v1"), g)
  # the ARD's code stops, the check says it as a row
  s <- tfl_read_study_spec(d)
  expect_error(tfl_ard_code(s, output_id = "T-14-1-1", save = FALSE), class = "tflspec_part_differs")
  ck <- suppressWarnings(tfl_check_spec(s))
  expect_true(any(ck$level == "error" & ck$item %in% "ard_statistics.yml" & grepl("acme_v1 and tflspec_v1", ck$message)))
})

test_that("code templates are a report's: two series' may differ, each file is checked", {
  d <- two_study()
  g <- file.path(tflspec:::.study_series_root(d), "acme_v1", "code_templates.yml")
  x <- tfl_read_code_templates(g)
  x$code[1L] <- paste0("# Acme\n", x$code[1L])
  tfl_write_code_templates(x, g)
  expect_identical(tflspec:::.study_part_file(d, "code_templates", "acme_v1"), g)
  expect_false("code_templates" %in% names(tflspec:::.study_standards(d)))
  s <- tfl_read_study_spec(d)
  has <- function(ck) any(ck$part == "file" & grepl("code_templates", ck$item))
  expect_false(has(suppressWarnings(tfl_check_spec(s))))
  writeLines("spec_version: 3\nwrong: 1", g)
  expect_true(has(suppressWarnings(tfl_check_spec(s))))
})

test_that("two series' R functions: the same text under two package names is one function; another text stops", {
  d <- two_study()
  s <- tfl_read_study_spec(d)
  expect_no_error(tfl_setup_program("study_setup", study = s))
  expect_no_error(tflspec:::.ard_series_fns_eval(s, new.env()))
  f <- file.path(tflspec:::.study_series_root(d), "acme_v1", "R", "sample_km_plot.R")
  writeLines(c(readLines(f, encoding = "UTF-8", warn = FALSE), "# changed"), f, useBytes = TRUE)
  re <- "Two series define `sample_km_plot\\(\\)`: package acmev1 and package tflspecv1 \\(series acme_v1 and tflspec_v1, R/sample_km_plot.R\\)"
  expect_error(tfl_setup_program("study_setup", study = s), re)
  expect_error(tflspec:::.ard_series_fns_eval(s, new.env()), re)
  # (one package name for both is no reason to take the last file read)
  y <- file.path(tflspec:::.study_series_root(d), "acme_v1", "series.yml")
  writeLines(sub("^package: .*$", "package: tflspecv1", readLines(y, encoding = "UTF-8", warn = FALSE)), y, useBytes = TRUE)
  expect_error(tfl_setup_program("study_setup", study = s), "keep the file the same in both series")
})

test_that("the AI's facts read tflspec_v1 of a study of several series", {
  d <- two_study(look = TRUE)
  s <- tfl_read_study_spec(d)
  expect_identical(tflspec:::.ai_facts_series(s), "tflspec_v1")
  unlink(file.path(tflspec:::.study_series_root(d), "tflspec_v1"), recursive = TRUE)
  expect_identical(tflspec:::.ai_facts_series(s), "acme_v1")
  file.rename(file.path(tflspec:::.study_series_root(d), "acme_v1"), file.path(tflspec:::.study_series_root(d), "a_v1"))
  dir.create(file.path(tflspec:::.study_series_root(d), "b_v1"))
  file.copy(file.path(tflspec:::.study_series_root(d), "a_v1", "series.yml"), file.path(tflspec:::.study_series_root(d), "b_v1"))
  expect_error(tflspec:::.ai_facts_series(s), "several series (a_v1, b_v1)", fixed = TRUE)
})

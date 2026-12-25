# Small tests of the requirements whose earlier test proved less than the
# row says (the weak list of the matrix reading, 12-25).  One test a row, its
# number in the title.  Fictional data only.

# a study folder with the package's sample ADSL and its own copy of tflspec_v1
ws_study <- function(id = "WS-1") {
  d <- file.path(withr::local_tempdir(.local_envir = parent.frame()), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  saveRDS(tflspec::adsl, file.path(d, "adam", "adsl.rds"))
  .test_study_init(d, adam = "adam", study_id = id)
  copy_series_templates(d, series = "tflspec_v1")
  d
}

ws_summary <- function(id = "T-1", ...) {
  tfl_output(id, "table", label = "x",
             template = list(name = "tflspec_v1/t_summary", population = "SAF", by = "TRT01A",
                             categorical = "SEX"), ...)
}

# a part SPEC file of the methods with one method more
ws_methods_file <- function(f) {
  m <- tfl_ard_methods()
  m <- rbind(m, m[1L, , drop = FALSE])
  m[nrow(m), ] <- ""
  m[nrow(m), c("method", "call", "kind")] <- c("acme_summary", "cards::ard_summary", "continuous")
  tfl_write_ard_methods(m, f)
}

# a fixture study's values and one report's program, as the golden fixtures have them
ws_inputs <- function(study) {
  x <- fx_inputs(test_path("fixtures", "programs-family", "in", paste0(study, ".rds")))
  if (!is.null(x$study) && isTRUE(x$study_dir)) x$study$dir <- normalizePath(test_path("fixtures", "programs-family", "study", study))
  x
}
ws_program <- function(x, r, standards = x$standards, shared = x$shared) {
  tfl_report_program(r, study = x$study, shared = shared, standards = standards,
                     attached = x$attached, layout = x$layout, date = x$date, generator = "tflspec 0.0.0")
}

test_that("SR0354 a company series' part SPEC file lies beside its series.yml and is read from there", {
  d <- withr::local_tempdir()
  s <- file.path(d, "acme_v1")
  dir.create(s)
  writeLines("name: acme_v1", file.path(s, "series.yml"))
  ws_methods_file(file.path(s, "ard_methods.yml"))
  withr::local_options(tflspec.series_dir = d, tflspec.series_packages = NULL)
  got <- tflspec:::.series_part("methods", series = "acme_v1")
  expect_identical(got$call[got$method == "acme_summary"], "cards::ard_summary")
  # (the file's form is the part SPEC's: its version first)
  expect_identical(readLines(file.path(s, "ard_methods.yml"))[1L],
                   paste0("spec_version: ", tflspec:::.spec_version))
  # (the standard's own file is not the company's)
  expect_false("acme_summary" %in% tflspec:::.series_part("methods")$method)
})

test_that("SR0367 the labels reach the table by plan_labels() of the report program; the ARD program has the codes", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- ws_study()
  o <- ws_summary(codelists = list(SEX = list(list(value = "M", label = "Gentlemen"),
                                              list(value = "F", label = "Ladies"))))
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-1.yml"))
  s <- tfl_read_study_spec(d)
  r <- tfl_resolve_output(tfl_read_outputs(d)[["T-1"]], s)
  # (the report's content code has the lists' labels in a plan_labels() item)
  content <- paste(tfl_content_code(r), collapse = "\n")
  expect_match(content, "plan_labels(", fixed = TRUE)
  expect_match(content, "Gentlemen", fixed = TRUE)
  expect_match(content, "Ladies", fixed = TRUE)
  ard <- tfl_ard_code(s, "T-1", save = FALSE)
  expect_false(any(grepl("Gentlemen|Ladies", ard)))
  expect_true(any(grepl("\"M\"", ard, fixed = TRUE)))
})

test_that("SR1207 a blank or white-space value is missing, not a level, and a value outside the list stops", {
  e <- new.env()
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = e)
  x <- data.frame(SEX = c("M", " ", "", NA, "F"), stringsAsFactors = FALSE)
  y <- e$set_levels(x, SEX = c("M", "F"))
  expect_identical(levels(y$SEX), c("M", "F"))
  expect_identical(as.character(y$SEX), c("M", NA, NA, NA, "F"))
  expect_error(e$set_levels(data.frame(SEX = c("M", "U")), SEX = c("M", "F")), "SEX has values its code list does not: \"U\"")
})

test_that("SR1377 a variable with no code list is in the order of its numeric partner, else in text order", {
  e <- new.env()
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = e)
  d <- data.frame(AVISIT = c("Week 4", "Baseline", "Week 12", "Week 4"), AVISITN = c(4, 0, 12, 4),
                  TRT01A = c("Drug", "Placebo", "Drug", "Placebo"), TRT01AN = c(2, 1, 2, 1),
                  PARAM = c("Zinc", "Albumin", "Zinc", "Albumin"), PARAMN = c(2, 1, 2, 1),
                  stringsAsFactors = FALSE)
  y <- e$order_levels(d, c("AVISIT", "PARAM"))
  expect_identical(levels(y$AVISIT), c("Baseline", "Week 4", "Week 12"))
  expect_identical(levels(y$TRT01A), c("Placebo", "Drug"))
  # (the text order would put Week 12 before Week 4, and Albumin before Zinc)
  expect_identical(sort(unique(d$AVISIT)), c("Baseline", "Week 12", "Week 4"))
  expect_identical(levels(y$PARAM), c("Albumin", "Zinc"))
  # no number variable: the data is left as it is (text order is the reader's)
  z <- e$order_levels(d[c("AVISIT", "PARAM")], "AVISIT")
  expect_false(is.factor(z$AVISIT))
  # not one to one: said, and the order not changed
  d$AVISITN[1L] <- 5
  expect_message(w <- e$order_levels(d, "AVISIT", one_to_one = TRUE), "not one number for each value")
  expect_false(is.factor(w$AVISIT))
})

test_that("SR1169 two series copies with different values of one token: none is used; the same value is", {
  sp <- file.path(withr::local_tempdir(), "spec")
  for (s in c("a_v1", "b_v1")) {
    dir.create(file.path(sp, "series", s), recursive = TRUE)
    writeLines(paste("name:", s), file.path(sp, "series", s, "series.yml"))
  }
  put <- function(s, ...) writeLines(c(...), file.path(sp, "series", s, "options.yml"))
  put("a_v1", "tokens:", "  STATUS: DRAFT", "  COMPANY: Acme")
  put("b_v1", "tokens:", "  STATUS: FINAL", "  COMPANY: Acme")
  got <- tflspec:::.study_series_tokens(sp)
  expect_false("STATUS" %in% names(got))
  expect_identical(got$COMPANY, "Acme")
})

test_that("SR0309 a report naming a style its series copy has not got stops", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- ws_study()
  f <- list.files(file.path(d, "spec", "series", "tflspec_v1"), "^style_table[.]yml$", recursive = TRUE,
                  full.names = TRUE)
  expect_length(f, 1L)
  unlink(f)
  o <- tfl_output("T-2", "table", label = "x",
                  template = list(name = c("tflspec_v1/page_standard", "tflspec_v1/style_table")))
  expect_error(tfl_resolve_output(o, tfl_read_study_spec(d)), "style_table")
})

test_that("SR0878 tfl_report_program() takes the standards as a table or as the part file, and shared", {
  x <- ws_inputs("sample")
  r <- x$reports[["T-14-1-1"]]
  from_table <- ws_program(x, r)
  f <- withr::local_tempfile(fileext = ".yml")
  tfl_write_code_templates(x$standards$code_templates, f)
  s <- x$standards
  s$code_templates <- f
  expect_identical(ws_program(x, r, standards = s), from_table)
  # (the study's common values: a value there reaches the program)
  expect_true(is.list(x$shared))
  expect_identical(ws_program(x, r, shared = x$shared), from_table)
})

test_that("SR0879 tfl_report_program() reads no home or working folder: decoys there change nothing", {
  x <- ws_inputs("sample")
  r <- x$reports[["T-14-1-1"]]
  want <- ws_program(x, r)
  home <- withr::local_tempdir()
  decoy <- file.path(home, "tflplanner", "standards", "series", "decoy_v1")
  dir.create(decoy, recursive = TRUE)
  writeLines("name: decoy_v1", file.path(decoy, "series.yml"))
  wd <- withr::local_tempdir()
  dir.create(file.path(wd, "spec", "series", "decoy_v1"), recursive = TRUE)
  writeLines("name: decoy_v1", file.path(wd, "spec", "series", "decoy_v1", "series.yml"))
  writeLines("study_id: DECOY-1", file.path(wd, "study.yml"))
  withr::local_envvar(R_USER_DATA_DIR = home, R_USER_CONFIG_DIR = home, HOME = home)
  withr::local_dir(wd)
  got <- ws_program(x, r)
  expect_identical(got, want)
  expect_false(any(grepl("DECOY|decoy", got)))
})

test_that("SR0011 a study.yml and a part SPEC file take spec_version as an integer", {
  v <- tflspec:::.spec_version
  expect_true(is.integer(v))
  d <- withr::local_tempdir()
  dir.create(file.path(d, "spec", "outputs"), recursive = TRUE)
  writeLines(c(paste0("spec_version: ", v), "study_id: STUDY-V"), file.path(d, "study.yml"))
  expect_identical(tfl_read_study_spec(d)$study$study_id, "STUDY-V")
  f <- withr::local_tempfile(fileext = ".yml")
  tfl_write_ard_methods(tfl_ard_methods(), f)
  expect_identical(readLines(f)[1L], paste0("spec_version: ", v))
  # (read back with the version as written, and a text version is not a version)
  expect_s3_class(tfl_read_ard_methods(f), "data.frame")
  y <- readLines(f)
  y[1L] <- "spec_version: three"
  writeLines(y, f)
  expect_error(tfl_read_ard_methods(f), "spec_version")
})

test_that("SR0626 a header line with a number other than the fixed ones is a body line, between them in number order", {
  s <- tfl_read_study_spec(system.file("extdata", "spec-yaml", package = "tflspec"))
  o <- tfl_read_outputs(system.file("extdata", "spec-yaml", package = "tflspec"))[["T-14-1-1"]]
  o$page <- list(header = list(`6` = list(left = "BODY SIX"), `5` = list(left = "BODY FIVE")))
  sh <- suppressWarnings(suppressMessages(tfl_sheets_from_spec(s, list(`T-14-1-1` = o))))
  # (the body lines written out of order on the sheet: the numbers 20 and 10)
  k <- sh$table$header$output_id %in% "T-14-1-1"
  sh$table$header$line[k & sh$table$header$left %in% "BODY SIX"] <- "20"
  sh$table$header$line[k & sh$table$header$left %in% "BODY FIVE"] <- "10"
  to <- withr::local_tempdir()
  copy_series_templates(to, series = "tflspec_v1")
  suppressWarnings(suppressMessages(tfl_yaml_from_sheets(sh, to, overwrite = TRUE)))
  r <- tfl_resolve_output(tfl_read_outputs(to)[["T-14-1-1"]], tfl_read_study_spec(to))
  txt <- vapply(r$page$header, function(l) paste(unlist(l), collapse = " "), "")
  five <- grep("BODY FIVE", txt)
  six <- grep("BODY SIX", txt)
  expect_length(five, 1L)
  expect_length(six, 1L)
  expect_lt(five, six)
  # the fixed first lines of the standard page stay before them
  expect_lt(1L, five)
})

test_that("SR0015 a part file and a report file of a newer spec_version than tflspec reads stop, asking for a newer tflspec", {
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("spec_version: 99", "methods: []"), f)
  e <- expect_error(tfl_read_ard_methods(f), "spec_version 99")
  expect_match(conditionMessage(e), "Update tflspec", fixed = TRUE)
  g <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("spec_version: 99", "id: T-1", "kind: table", "label: x"), g)
  e <- expect_error(tfl_read_output(g), "reads up to")
  expect_match(conditionMessage(e), "Update tflspec", fixed = TRUE)
})

test_that("SR1191 an old bundled template name in template: stops, naming the new name and the place to write it", {
  d <- withr::local_tempdir()
  f <- file.path(d, "T-1.yml")
  writeLines(c("id: T-1", "kind: table", "label: x", "template:", "  name: tflspec_v1/tflspec_summary"), f)
  e <- expect_error(tfl_read_output(f), "tflspec_v1/tflspec_summary")
  expect_s3_class(e, "tflspec_old_form")
  expect_match(conditionMessage(e), "`tflspec_v1/t_summary`", fixed = TRUE)
  expect_match(conditionMessage(e), "write it in", fixed = TRUE)
  g <- file.path(d, "T-2.yml")
  writeLines(c("id: T-2", "kind: table", "label: x", "template:", "  name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]"), g)
  e <- expect_error(tfl_read_output(g), "standard_letter")
  expect_match(conditionMessage(e), "tflspec_v1/page_standard", fixed = TRUE)
})

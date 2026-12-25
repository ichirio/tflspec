# Basic normal-path tests of chapter 1 requirements that had no test named
# by their IDs (functional spec 01-template-spec.md): SR0034, SR0069, SR1332, SR1334, SR1498.
# One check of each requirement; the edges and errors come after the spec
# settles.  Fictional data only.

# a report on a template of the test-only series tflspec_chain (test-tpl-chain.R)
rbn_report <- function(template = "base", ...) {
  list(id = "T-1", kind = "table", label = "A table",
       template = c(list(name = paste0("tflspec_chain/", template)), list(by = "TRT01A")), ...)
}
rbn_ids <- function(rows) vapply(rows, function(r) as.character(r$id), "")

test_that("SR1332 a data row has one shape, in a template and in a report; a template's argument is written in its fields; group and order arguments are not of the data step", {
  withr::local_options(tflspec.series_dir = normalizePath(test_path("fixtures", "series"), winslash = "/"))
  r <- rbn_report()
  r$template$population <- "SAF2"
  r$data <- list(list(id = "extra_rows", from = "ADCM", population = "SAF2", where = tfl_r("AESER == \"Y\"")))
  o <- tfl_template_resolve(r)
  rows <- o$ard$analysis_data
  # the template's row (a field holding the argument `population`) and the report's row: the same keys
  expect_identical(rbn_ids(rows), c("adsl_sub", "adae_sub", "extra_rows"))
  expect_identical(rows[[1L]]$population, "SAF2")
  expect_true(all(names(rows[[3L]]) %in% unique(unlist(lapply(rows[1:2], names)))))
  # the argument that groups the columns belongs to the analysis step, not the data step
  a <- tfl_arg_defs(template = "tflspec_chain/base")
  expect_identical(a$step[a$name == "population"], "data")
  expect_identical(a$step[a$name == "by"], "analysis")
})

test_that("SR1334 a report's data row of a template row's id overwrites only the keys it writes; where is added; a new id comes after the template's rows", {
  withr::local_options(tflspec.series_dir = normalizePath(test_path("fixtures", "series"), winslash = "/"))
  r <- rbn_report()
  r$data <- list(list(id = "adae_sub", from = "ADAE2", where = tfl_r("AEREL == \"Y\"")),
                 list(id = "late_rows", from = "ADCM"))
  o <- tfl_template_resolve(r)
  rows <- o$ard$analysis_data
  expect_identical(rbn_ids(rows), c("adsl_sub", "adae_sub", "late_rows"))
  ae <- rows[[2L]]
  # a key written replaces the template's
  expect_identical(ae$from, "ADAE2")
  # where: added to the template's, the template's first
  w <- paste(as.character(unclass(ae$where)), collapse = " ")
  expect_match(w, "AESER == \"Y\"", fixed = TRUE)
  expect_match(w, "AEREL == \"Y\"", fixed = TRUE)
  expect_lt(regexpr("AESER", w, fixed = TRUE)[[1L]], regexpr("AEREL", w, fixed = TRUE)[[1L]])
  # a key not written stays the template's
  expect_identical(rows[[1L]]$from, "ADSL")
})

test_that("SR1498 a figure page's width_twips and height_twips take fit (the body) and fit 80% (a share of the body's width)", {
  pg <- list(rtf_page = list(paper_size = "letter", orientation = "landscape"))
  fit <- function(w, h) {
    pg$rtf_figures <- list(width_twips = w, height_twips = h)
    .fig_image_size(NULL, pg, 4L)
  }
  # letter landscape, margins 0.75 in: the body is 9.5 in wide
  expect_equal(fit("fit", "fit")$width_in, 9.5)
  expect_equal(fit("fit 80%", "fit")$width_in, 7.6)
  # the height is the page's body less the lines of titles and footnotes; a share of it is smaller
  expect_lt(fit("fit", "fit 80%")$height_in, fit("fit", "fit")$height_in)
  # a number is still a number of twips
  expect_equal(fit(7200, 5400)$width_in, 5)
})

test_that("SR0034 a code list a report picks is written {list: X, codes: [...]}: the study's list, those codes in the order written", {
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("id: T-1", "kind: table", "label: A table", "codelists:",
               "  SEX: {list: SEX, codes: [M, F]}", "template:", "  name: tflspec_v1/t_summary"), f)
  cl <- tfl_read_output(f)$codelists
  expect_identical(cl$SEX$list, "SEX")
  expect_identical(unlist(cl$SEX$codes), c("M", "F"))
})

test_that("SR0069 a layout template extends its styles (page and kind); a report on it that names another page style stops", {
  d <- tflspec:::.tpl_def("tflspec_v1/t_summary")
  expect_identical(attr(d, "chain"), c("page_standard", "style_table", "t_summary"))
  r <- list(id = "T-1", kind = "table", label = "A table",
            template = list(name = c("tflspec_v1/t_summary", "tflspec_v1/page_small"), by = "TRT01A",
                            population = "SAF", continuous = "AGE"))
  expect_error(tfl_template_resolve(r), "both set the page step")
})

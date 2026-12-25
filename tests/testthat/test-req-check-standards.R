# Requirement tests of tfl_check_spec()'s company inputs (spec 9-1-1-7):
# the part SPEC files it reads (`standards =`, the study's copied standard
# by default), their keys checked against the key definitions.  And
# tfl_ard_code(): its catalogs, `methods =` or the study's copy, read before
# the study's rows (SR0390).

cs_study <- function(root) {
  d <- as_study(root)
  unlink(list.files(file.path(d, "spec", "outputs"), full.names = TRUE))
  writeLines(c("id: X-1", "kind: table", "label: Age",
               "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_table]}",
               "data:", "  - {id: adsl_sub, from: ADSL, population: SAF}",
               "analysis:",
               "  - {id: AGE, method: my_summary, data: adsl_sub, by: [TRT01A], variables: [AGE],",
               "     statistics: [N, mean]}",
               "content:", "  - table_plan: {cols: TRT01A, rows: {group: variable}}"),
             file.path(d, "spec", "outputs", "X-1.yml"))
  d
}

test_that("SR0882 a method the study's copied ard_methods.yml defines is not flagged", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- cs_study(withr::local_tempdir("chkstd"))
  # the study's copy of its series holds the company's ARD methods, with one of its own
  m <- tfl_ard_methods()
  m <- rbind(m, m[1L, , drop = FALSE])
  m[nrow(m), ] <- ""
  m[nrow(m), c("method", "call", "kind")] <- c("my_summary", "cards::ard_summary", "continuous")
  tfl_write_ard_methods(m, file.path(d, "spec", "series", "tflspec_v1", "ard_methods.yml"))
  mine <- function(p) p[grepl("my_summary", p$message, fixed = TRUE), , drop = FALSE]
  # the default: the study's copied standard
  p <- tfl_check_spec(d, output_id = "X-1", adam = FALSE)
  expect_equal(nrow(mine(p)), 0L)
  # tflspec's own methods: my_summary is no method of them
  p <- suppressWarnings(tfl_check_spec(d, output_id = "X-1", adam = FALSE, standards = list()))
  expect_gt(nrow(mine(p)), 0L)
  # (the catalogs are the check's only: tflspec's own after it)
  expect_false("my_summary" %in% tfl_ard_methods()$method)
  expect_error(tfl_check_spec(d, standards = list(methods = "x")), "`standards` is a list")
})

test_that("SR0882 a part SPEC file's key it does not take is an error row", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- cs_study(withr::local_tempdir("chkstdkey"))
  s <- file.path(d, "spec", "series", "tflspec_v1")
  writeLines(c(sprintf("spec_version: %d", tflspec:::.spec_version), "methods:",
               "  - {method: my_summary, cal: 'cards::ard_summary', kind: continuous}"),
             file.path(s, "ard_methods.yml"))
  writeLines("tokns: {COMPANY: Example Pharma}", file.path(s, "options.yml"))
  p <- suppressWarnings(tfl_check_spec(d, output_id = "X-1", adam = FALSE))
  f <- p[p$part == "file" & is.na(p$output_id), , drop = FALSE]
  am <- f[f$item == "ard_methods.yml", , drop = FALSE]
  expect_equal(nrow(am), 1L)
  expect_identical(am$level, "error")
  expect_match(am$message, "`cal`", fixed = TRUE)
  op <- f[startsWith(f$item, "options.yml: tokns"), , drop = FALSE]
  expect_equal(nrow(op), 1L)
  expect_match(op$message, "did you mean `tokens:`", fixed = TRUE)
  # the same file given as `standards =`
  p <- suppressWarnings(tfl_check_spec(d, output_id = "X-1", adam = FALSE,
                                       standards = list(ard_methods = file.path(s, "ard_methods.yml"))))
  expect_true(any(p$item == "ard_methods.yml" & p$level == "error"))
})

test_that("SR0390 a method a methods file adds is that method, not an own function, in tfl_ard_code()", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- cs_study(withr::local_tempdir("ardmeth"))
  m <- tfl_ard_methods()
  m <- rbind(m, m[1L, , drop = FALSE])
  m[nrow(m), ] <- ""
  m[nrow(m), c("method", "call", "kind")] <- c("my_summary", "cards::ard_summary", "continuous")
  f <- file.path(dirname(d), "ard_methods.yml")
  tfl_write_ard_methods(m, f)
  s <- tfl_read_study_spec(d)
  # (the file is read before the study's rows are: no "not a keyword" note)
  expect_no_message(code <- tfl_ard_code(s, "X-1", save = FALSE, methods = f),
                    message = "not a keyword")
  expect_true(any(grepl("ard_summary(", code, fixed = TRUE)))
  expect_false(any(grepl("my_summary(", code, fixed = TRUE)))
  # (the catalogs are the call's only)
  expect_false("my_summary" %in% tfl_ard_methods()$method)
})

test_that("SR0390 a method only the study's copied ard_methods.yml defines is that method in tfl_ard_code()", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- cs_study(withr::local_tempdir("ardmethcopy"))
  m <- tfl_ard_methods()
  m <- rbind(m, m[1L, , drop = FALSE])
  m[nrow(m), ] <- ""
  m[nrow(m), c("method", "call", "kind")] <- c("my_summary", "cards::ard_summary", "continuous")
  s <- file.path(d, "spec", "series", "tflspec_v1")
  tfl_write_ard_methods(m, file.path(s, "ard_methods.yml"))
  # (no `methods =`: the study's copy, as tfl_check_spec() reads it)
  expect_no_message(code <- tfl_ard_code(tfl_read_study_spec(d), "X-1", save = FALSE),
                    message = "not a keyword")
  expect_true(any(grepl("ard_summary(", code, fixed = TRUE)))
  expect_false(any(grepl("my_summary(", code, fixed = TRUE)))
  expect_false("my_summary" %in% tfl_ard_methods()$method)
  # a part the copy has not stops (SR0422): no fallback to the core series'
  unlink(file.path(s, "ard_statistics.yml"))
  expect_error(tfl_ard_code(tfl_read_study_spec(d), "X-1", save = FALSE),
               class = "tflspec_part_missing")
})

# the rows of the check for a method named `m` in the report X-1 of `d`
cs_method_rows <- function(d, m) {
  p <- tfl_check_spec(d, output_id = "X-1", adam = FALSE)
  p[p$item == paste0("method: ", m), , drop = FALSE]
}

test_that("SR1266 SR1469 a method that is read as an own function and defined nowhere is an error row with the nearest name", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- cs_study(withr::local_tempdir("ownfntypo"))
  f <- file.path(d, "spec", "outputs", "X-1.yml")
  # a mistyped function of a package
  writeLines(sub("my_summary", "ard_tabulat", readLines(f), fixed = TRUE), f)
  r <- cs_method_rows(d, "ard_tabulat")
  expect_identical(r$level, "error")
  expect_match(r$message, "Did you mean `cards::ard_tabulate`?", fixed = TRUE)
  # a mistyped method of the catalog
  writeLines(sub("ard_tabulat", "continous", readLines(f), fixed = TRUE), f)
  r <- cs_method_rows(d, "continous")
  expect_identical(r$level, "error")
  expect_match(r$message, "Did you mean `continuous`?", fixed = TRUE)
  expect_match(r$message, "the ARD program will stop", fixed = TRUE)
})

test_that("SR1266 a method that a function of the study or the series defines, or a package's, gives no row", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- cs_study(withr::local_tempdir("ownfnok"))
  f <- file.path(d, "spec", "outputs", "X-1.yml")
  method <- function(m) writeLines(sub("my_summary", m, readLines(file.path(d, "spec", "outputs", "X-1.yml")),
                                       fixed = TRUE), f)
  # a function of the study: a file of its key `source`
  dir.create(file.path(d, "R"))
  writeLines("my_own <- function(data, ...) NULL", file.path(d, "R", "own.R"))
  sy <- readLines(file.path(d, "study.yml"))
  i <- grep("^keys:", sy)
  skip_if(length(i) != 1L, "study.yml has no keys: block")
  writeLines(append(sy, "  source: R/own.R", after = i), file.path(d, "study.yml"))
  method("my_own")
  expect_identical(nrow(cs_method_rows(d, "my_own")), 0L)
  # a function of the report's series (its R files) and one of the study helpers
  method("sample_dm_ard_rows")
  expect_identical(nrow(cs_method_rows(d, "sample_dm_ard_rows")), 0L)
  method("ard_event_count")
  expect_identical(nrow(cs_method_rows(d, "ard_event_count")), 0L)
  # a function of a package, written pkg::fun
  method("cards::ard_summary")
  expect_identical(nrow(cs_method_rows(d, "cards::ard_summary")), 0L)
  # a method of the catalog
  method("continuous")
  expect_identical(nrow(cs_method_rows(d, "continuous")), 0L)
})

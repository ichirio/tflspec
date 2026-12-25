# A figure that reads another report's ARD (`page: report: ard_source:
# table:<id>`) is made through tflspec's own functions: tfl_run_output() and
# tfl_check_spec(build = TRUE) give its content the source report's ARD as
# `ard`, as its program reads it from the report's file.

fat_study <- function() {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("ggsurvfit")
  skip_if_not_installed("cardx")
  d <- tempfile("fat")
  src <- test_path("fixtures", "programs-family", "study", "sample")
  dir.create(file.path(d, "data", "adam"), recursive = TRUE)
  file.copy(list.files(src, full.names = TRUE), d, recursive = TRUE)
  for (n in c("adsl", "adae", "advs", "adtte")) {
    saveRDS(get(n, envir = asNamespace("tflspec")), file.path(d, "data", "adam", paste0(n, ".rds")))
  }
  d
}

# the figure's `ard` as its content has it
fat_ard <- function(d, id = "F-14-2-2") {
  st <- tfl_read_study_spec(d)
  o <- tfl_read_outputs(d)[[id]]
  ro <- tfl_resolve_output(o, st)
  .own_content_data(ro, st, d)$ard
}

test_that("a figure's `ard` is its source table's: built when there is no saved file", {
  d <- fat_study()
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  a <- fat_ard(d)
  expect_s3_class(a, "data.frame")
  expect_gt(nrow(a), 0L)
  expect_true(all(a$output_id == "T-14-2-2"))
})

test_that("the saved ARD is read when it is of the present definition, built when it is not", {
  d <- fat_study()
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  st <- tfl_read_study_spec(d)
  built <- fat_ard(d)
  # saved from the present definition: the file is read (a marker row count shows it)
  suppressMessages(tfl_build_ard(st, dir = d, output_id = "T-14-2-2", save = TRUE))
  f <- file.path(d, "output", "ard", "report", "T-14-2-2.rds")
  expect_true(file.exists(f))
  saved <- readRDS(f)
  expect_equal(nrow(fat_ard(d)), nrow(saved))
  saveRDS(saved[seq_len(2L), ], f)
  expect_equal(nrow(fat_ard(d)), 2L)
  # the definition changed since: the saved file is not read, the ARD is built
  p <- file.path(d, "spec", "outputs", "T-14-2-2.yml")
  x <- readLines(p, warn = FALSE)
  writeLines(sub("probs = 0.5", "probs = 0.25", x, fixed = TRUE), p)
  expect_equal(nrow(fat_ard(d)), nrow(built))
  expect_false(isTRUE(all.equal(fat_ard(d), built, check.attributes = FALSE)))
})

test_that("F-14-2-2 is made by tfl_run_output() and tfl_check_spec(build = TRUE), the page with the saved ARD or the built", {
  d <- fat_study()
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  st <- tfl_read_study_spec(d)
  rtf1 <- suppressWarnings(suppressMessages(tfl_run_output("F-14-2-2", dir = d)))
  expect_true(file.exists(rtf1))
  ck <- suppressWarnings(suppressMessages(tfl_check_spec(d, build = TRUE)))
  fig <- ck[ck$output_id %in% "F-14-2-2", , drop = FALSE]
  expect_false(any(grepl("cannot be made", paste(unlist(fig), collapse = " "))))
  # the same page from the source's saved ARD
  suppressMessages(tfl_build_ard(st, dir = d, output_id = "T-14-2-2", save = TRUE))
  rtf2 <- suppressWarnings(suppressMessages(tfl_run_output("F-14-2-2", dir = d)))
  # (the page's text itself; its footer holds the program's path and the time)
  strip <- function(f) sub("\\{\\\\footer.*$", "", paste(readLines(f, warn = FALSE), collapse = "\n"))
  expect_gt(nchar(strip(rtf1)), 1000L)
  expect_identical(strip(rtf1), strip(rtf2))
})

test_that("the source report missing, or stopping, is named", {
  d <- fat_study()
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  file.remove(file.path(d, "spec", "outputs", "T-14-2-2.yml"))
  e <- tryCatch(suppressMessages(tfl_run_output("F-14-2-2", dir = d)), error = conditionMessage)
  expect_match(e, "F-14-2-2", fixed = TRUE)
  expect_match(e, "T-14-2-2", fixed = TRUE)
  expect_match(e, "no report", fixed = TRUE)
})

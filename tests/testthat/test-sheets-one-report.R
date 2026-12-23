# A report asked for by its id (tfl_build_ard(), tfl_ard_code()) is made from
# its own file's sheets, not the whole study's: the result is the same as the
# whole study's sheets filtered to it (the old path, `.sheets_of_reports()`
# mocked away): the ARD definition, its fingerprint, the ARD program's text,
# the ARD and the RTF.

# What differs by design: the whole study's sheets number their rows through
# all its reports (row names), and an open sheet (conditions, ards) has a column
# for every key any report uses -- none of them a value of the report asked
# for; some sheets keep the other reports' rows.  Compared: the report's rows, row names renumbered, without a column no row of
# the report has a value in.
so_norm <- function(x, ids) {
  if (is.data.frame(x)) {
    # (the whole study's sheets keep the other reports' rows in some sheets;
    # the program and the ARD read the report asked for by its id)
    if ("output_id" %in% names(x)) x <- x[is.na(x$output_id) | x$output_id %in% ids, , drop = FALSE]
    x <- x[vapply(x, function(v) !all(is.na(v)) && !(is.list(v) && all(lengths(v) == 0L)), NA)]
    rownames(x) <- NULL
    return(x)
  }
  if (is.list(x)) { x[] <- lapply(x, so_norm, ids = ids); return(x) }
  x
}

so_spec <- function(st, ids, old) {
  f <- function() tflspec:::.ard_spec_of_study(st, output_id = ids, asked = TRUE)
  if (old) { testthat::local_mocked_bindings(.sheets_of_reports = function(...) NULL, .package = "tflspec") }
  f()
}
so_same <- function(st, ids, dir) {
  a <- so_spec(st, ids, old = TRUE)
  b <- so_spec(st, ids, old = FALSE)
  expect_identical(so_norm(b, ids), so_norm(a, ids), label = paste("ARD definition and code lists:", paste(ids, collapse = ", ")))
  expect_identical(tflspec:::.ard_output_hash(b$spec, ids, dir, b$codelists),
                   tflspec:::.ard_output_hash(a$spec, ids, dir, a$codelists),
                   label = paste("fingerprint:", paste(ids, collapse = ", ")))
  code_new <- tfl_ard_code(st, output_id = ids, save = FALSE, dir = dir)
  testthat::local_mocked_bindings(.sheets_of_reports = function(...) NULL, .package = "tflspec")
  code_old <- tfl_ard_code(st, output_id = ids, save = FALSE, dir = dir)
  expect_identical(code_new, code_old, label = paste("ARD program:", paste(ids, collapse = ", ")))
}

test_that("the ARD definition, its fingerprint and program of each report of a study of every template: narrowed = whole filtered", {
  skip_if_not_installed("haven")
  d <- ep_study(withr::local_tempdir())
  st <- tfl_read_study_spec(d)
  ids <- names(tfl_read_outputs(d))
  for (id in ids) so_same(st, id, d)
  # (two reports asked at once)
  so_same(st, ids[1:2], d)
})

test_that("the same for the programs-family studies' reports", {
  skip_if_not_installed("haven")
  for (nm in c("sample", "sample-company")) {
    d <- test_path("fixtures", "programs-family", "study", nm)
    skip_if_not(dir.exists(d))
    st <- tfl_read_study_spec(d)
    for (id in names(tfl_read_outputs(d))) so_same(st, id, d)
  }
})

test_that("two reports that share a code list and an analysis id give each its own, as the whole study does", {
  skip_if_not_installed("haven")
  d <- ep_study(withr::local_tempdir())
  out <- file.path(d, "spec", "outputs")
  base <- readLines(file.path(out, "X-t_dm_baseline.yml"), encoding = "UTF-8")
  expect_false(any(grepl("^codelists:", base)))
  cl <- c("codelists:", "  SEX: [{value: F, label: Female}, {value: M, label: Male}]")
  for (k in 1:2) {
    writeLines(c(sub("^id: .*", paste0("id: X-share-", k), base), cl), file.path(out, paste0("X-share-", k, ".yml")))
  }
  st <- tfl_read_study_spec(d)
  so_same(st, "X-share-1", d)
  so_same(st, "X-share-2", d)
  so_same(st, c("X-share-1", "X-share-2"), d)
})

test_that("a neighbour whose template cannot be filled in does not disturb the report asked for; the report itself stops with its message", {
  skip_if_not_installed("haven")
  d <- ep_study(withr::local_tempdir())
  out <- file.path(d, "spec", "outputs")
  writeLines(c("id: X-bad", "kind: table", "label: Bad", "template:", "  name: tflspec_v1/t_summary"),
             file.path(out, "X-bad.yml"))
  st <- tfl_read_study_spec(d)
  so_same(st, "X-t_dm_baseline", d)
  msg <- function(old) tryCatch({ so_spec(st, "X-bad", old); NA_character_ }, error = function(e) conditionMessage(e))
  m_old <- msg(TRUE)
  expect_identical(msg(FALSE), m_old)
})

test_that("the ARD and the RTF of a table and of a figure are the same, narrowed or whole", {
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("rtfreporter")
  d <- ep_study(withr::local_tempdir())
  st <- tfl_read_study_spec(d)
  one <- function(id, old) {
    if (old) testthat::local_mocked_bindings(.sheets_of_reports = function(...) NULL, .package = "tflspec")
    ard <- as.data.frame(suppressWarnings(suppressMessages(tfl_build_ard(st, dir = d, output_id = id, save = FALSE))))
    f <- suppressWarnings(suppressMessages(tfl_run_output(id, dir = d)))
    list(ard = ard, rtf = grep("Generated on", readLines(f, warn = FALSE), value = TRUE, invert = TRUE))
  }
  for (id in c("X-t_dm_baseline", "X-f_km")) {
    a <- one(id, TRUE)
    b <- one(id, FALSE)
    expect_identical(b$ard, a$ard, label = paste("ARD", id))
    expect_identical(b$rtf, a$rtf, label = paste("RTF", id))
  }
})

test_that("a second run of a report does not read its sheets again", {
  skip_if_not_installed("haven")
  d <- ep_study(withr::local_tempdir())
  st <- tfl_read_study_spec(d)
  n0 <- tflspec:::.sheets_memo$runs
  so_spec(st, "X-t_dm_baseline", old = FALSE)
  n1 <- tflspec:::.sheets_memo$runs
  so_spec(st, "X-t_dm_baseline", old = FALSE)
  expect_identical(tflspec:::.sheets_memo$runs, n1)
  expect_gt(n1, n0)
  # (a changed file: read again)
  f <- file.path(d, "spec", "outputs", "X-t_dm_baseline.yml")
  y <- readLines(f); writeLines(sub("label: t_dm_baseline", "label: t_dm_baselinf", y, fixed = TRUE), f)
  so_spec(st, "X-t_dm_baseline", old = FALSE)
  expect_gt(tflspec:::.sheets_memo$runs, n1)
})

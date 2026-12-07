# The ARD parts as part SPEC files (tflspec#1051 T1 step 2a): ard_methods.yml
# and ard_statistics.yml, read, written and checked by tflspec; a path given
# where a catalog is taken.  Fictional data only.

part_file <- function(lines, env = parent.frame()) {
  f <- withr::local_tempfile(fileext = ".yml", .local_envir = env)
  writeLines(lines, f)
  f
}

test_that("both part files round-trip to the built-in, exactly", {
  f <- withr::local_tempfile(fileext = ".yml")
  tfl_write_ard_methods(tflspec:::.ard_methods_builtin(), f)
  expect_identical(tfl_read_ard_methods(f), tflspec:::.ard_methods_builtin())
  expect_identical(readLines(f)[1:2], c("spec_version: 2", "methods:"))
  g <- withr::local_tempfile(fileext = ".yml")
  tfl_write_ard_statistics(tflspec:::.ard_statistics_builtin(), g)
  expect_identical(tfl_read_ard_statistics(g), tflspec:::.ard_statistics_builtin())
  # (a blank cell is left out of its record)
  expect_false(any(grepl("^\\s+(fun|note|defaults): *$", c(readLines(f), readLines(g)))))
})

test_that("the package's sample standard equals the built-in (one source: the R built-in)", {
  d <- system.file("extdata", "standard", package = "tflspec")
  expect_identical(tfl_read_ard_methods(file.path(d, "ard_methods.yml")),
                   tflspec:::.ard_methods_builtin())
  expect_identical(tfl_read_ard_statistics(file.path(d, "ard_statistics.yml")),
                   tflspec:::.ard_statistics_builtin())
})

test_that("a file given is the whole part: a one-row methods file gives one method", {
  f <- part_file(c("spec_version: 2", "methods:",
                   "  - {method: continuous, call: 'cards::ard_summary', kind: continuous}"))
  m <- tfl_read_ard_methods(f)
  expect_identical(m$method, "continuous")
  expect_identical(m$label, "")
  # (taken where a catalog is taken: the label falls back to the method's name)
  got <- local({
    old <- tflspec:::.set_catalogs(methods = f)
    on.exit(options(old))
    tfl_ard_methods()
  })
  expect_identical(got$method, "continuous")
  expect_identical(got$label, "continuous")
})

test_that("each check of the reader stops, saying the row and what to write", {
  env <- environment()
  m <- function(...) part_file(c("spec_version: 2", "methods:", ...), env)
  s <- function(...) part_file(c("spec_version: 2", "statistics:", ...), env)
  # the spec_version: none, older, newer, not a number
  expect_error(tfl_read_ard_methods(part_file(c("methods:", "  - {method: a, call: f, kind: none}"))),
               "no `spec_version`: write `spec_version: 2`")
  expect_error(tfl_read_ard_methods(part_file(c("spec_version: 1", "methods: []"))),
               "spec_version 1: write `spec_version: 2`")
  expect_error(tfl_read_ard_methods(part_file(c("spec_version: 9", "methods: []"))),
               "spec_version 9; this tflspec reads up to 2")
  expect_error(tfl_read_ard_methods(part_file(c("spec_version: two", "methods: []"))),
               "not a number")
  # the file's keys and the rows' shape
  expect_error(tfl_read_ard_methods(part_file(c("spec_version: 2", "statistics: []"))),
               "a key it does not take: `statistics`")
  expect_error(tfl_read_ard_methods(m("  method: continuous")), "a sequence of records")
  # a row's keys: a closed list, a typo named
  expect_error(tfl_read_ard_methods(m("  - {method: a, call: f, kind: none, lable: A}")),
               "row 1: a key it does not take: `lable` \\(did you mean `label`\\?\\)")
  # the keys a row must give
  expect_error(tfl_read_ard_methods(m("  - {method: a, kind: none}")), "row\\(s\\) 1 give no `call`")
  expect_error(tfl_read_ard_statistics(s("  - {statistic: n}")), "row\\(s\\) 1 give no `kind`")
  # one value a cell
  expect_error(tfl_read_ard_methods(m("  - {method: a, call: f, kind: [none, continuous]}")),
               "`kind` is one value")
  # each method once; each statistic once a kind
  expect_error(tfl_read_ard_methods(m("  - {method: a, call: f, kind: none}",
                                      "  - {method: a, call: g, kind: none}")),
               "row 2: method a appears twice")
  expect_error(tfl_read_ard_statistics(s("  - {statistic: N, kind: continuous}",
                                         "  - {statistic: N, kind: categorical}",
                                         "  - {statistic: N, kind: continuous}")),
               "row 3: statistic N appears twice for kind continuous")
  # the kinds
  expect_error(tfl_read_ard_methods(m("  - {method: a, call: f, kind: numeric}")),
               "row 1, `method` a: `kind` numeric is not a kind of the ARD methods")
  expect_error(tfl_read_ard_statistics(s("  - {statistic: n, kind: none}")),
               "`kind` none is not a kind of the ARD statistics: continuous, categorical, missing, result")
  # a fun: the text of one function, read and never run
  fun <- function(txt) s(sprintf("  - {statistic: x, kind: continuous, fun: %s}", txt))
  expect_identical(nrow(tfl_read_ard_statistics(fun("'function(x) mean(x)'"))), 1L)
  expect_identical(nrow(tfl_read_ard_statistics(fun("'stats::var'"))), 1L)
  expect_identical(nrow(tfl_read_ard_statistics(fun("mean"))), 1L)
  expect_error(tfl_read_ard_statistics(fun("'function(x'")), "row 1, `statistic` x: `fun` does not read as R")
  expect_error(tfl_read_ard_statistics(fun("'mean; sd'")), "not several expressions")
  expect_error(tfl_read_ard_statistics(fun("'1 + 1'")), "`fun` is not a function")
  expect_error(tfl_read_ard_statistics(fun("my_cv")), "not a base R function: write it as pkg::name")
  expect_error(tfl_read_ard_statistics(fun("'stats:::var'")), "internal function")
  expect_error(tfl_read_ard_statistics(fun("'stats::no_such_fn'")), "not an exported function of stats")
  expect_error(tfl_read_ard_statistics(fun("'notapkgxyz::f'")), "the package notapkgxyz is not installed")
  # (never run: a fun that would stop when called reads)
  expect_identical(nrow(tfl_read_ard_statistics(fun("'function(x) stop(\"never\")'"))), 1L)
})

test_that("the writer checks what it writes, and takes only the part's columns", {
  f <- withr::local_tempfile(fileext = ".yml")
  bad <- data.frame(statistic = "n", kind = "none", stringsAsFactors = FALSE)
  expect_error(tfl_write_ard_statistics(bad, f), "`kind` none is not a kind")
  expect_false(file.exists(f))
  expect_error(tfl_write_ard_methods(data.frame(method = "a", call = "f", kind = "none", x = 1), f),
               "columns the part does not take: `x`")
  expect_error(tfl_write_ard_methods(list(method = "a"), f), "a data frame")
})

test_that("a path where a catalog is taken: the same program as the data frame", {
  dir <- withr::local_tempdir()
  fm <- file.path(dir, "ard_methods.yml")
  fs <- file.path(dir, "ard_statistics.yml")
  st <- tflspec:::.ard_statistics_builtin()
  st$fmt[st$statistic == "mean" & st$kind == "continuous"] <- "xx.xxx"
  tfl_write_ard_statistics(st, fs)
  tfl_write_ard_methods(tflspec:::.ard_methods_builtin(), fm)
  sheet <- function(n, rows) {
    cols <- .ard_spec_sheets[[n]]
    d <- as.data.frame(lapply(stats::setNames(cols, cols), function(c)
      vapply(rows, function(r) as.character(r[[c]] %||% NA), "")), stringsAsFactors = FALSE)
    d
  }
  rows <- list(study = list(list(key = "id", value = "USUBJID")),
               datasets = list(list(dataset = "ADSL", path = "adsl.rds")),
               populations = list(list(population_id = "SAF", dataset = "ADSL")),
               analyses = list(list(output_id = "T-1", analysis_id = "AGE", population_id = "SAF",
                                    method = "continuous", variables = "AGE", by = "TRT01A")))
  spec <- tfl_ard_spec(lapply(stats::setNames(nm = names(.ard_spec_sheets)), function(n)
    sheet(n, rows[[n]] %||% list())))
  by_df <- tfl_ard_code(spec, "T-1", save = FALSE, statistics = st, methods = tflspec:::.ard_methods_builtin())
  by_path <- tfl_ard_code(spec, "T-1", save = FALSE, statistics = fs, methods = fm)
  expect_identical(by_path, by_df)
  # standards$ard_* of the program makers take the path too
  prog <- function(std) tfl_ard_program(spec, "T-1", standards = std, date = as.Date("2026-01-01"),
                                        generator = "test")
  expect_identical(prog(list(ard_statistics = fs, ard_methods = fm)),
                   prog(list(ard_statistics = st, ard_methods = tflspec:::.ard_methods_builtin())))
  # (anything else stops, saying what it takes)
  expect_error(tfl_ard_code(spec, "T-1", statistics = 1), "a data frame or the path of its file")
  expect_error(tfl_ard_code(spec, "T-1", methods = file.path(dir, "none.yml")),
               "tfl_read_ard_methods\\(\\): no file")
})

test_that("spec/defaults.yml ard_statistics: is an old form: the study's copy is the part file", {
  d <- withr::local_tempdir()
  write_study_yml(d, "study_id: S-1")
  dir.create(file.path(d, "spec"))
  writeLines(c("ard_statistics:", "  n: N"), file.path(d, "spec", "defaults.yml"))
  e <- tryCatch(tfl_read_study_spec(d), tflspec_spec_keys = function(e) e)
  expect_s3_class(e, "tflspec_spec_keys")
  expect_identical(e$keys, "ard_statistics")
  expect_identical(e$problems$form, "defaults_ard_statistics")
  expect_match(conditionMessage(e), "copy of the part file `ard_statistics.yml`", fixed = TRUE)
})

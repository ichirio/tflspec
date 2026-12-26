# The record of an ARD (7-4-1 to 7-4-6): tfl_ard_save(), tfl_ard_record(),
# tfl_ard_check().

# a small study folder: the setup files, a series' R file, a data file
rec_study <- function() {
  d <- withr::local_tempdir(.local_envir = parent.frame())
  dir.create(file.path(d, "programs"))
  dir.create(file.path(d, "spec", "series", "s1", "R"), recursive = TRUE)
  dir.create(file.path(d, "data", "adam"), recursive = TRUE)
  writeLines("# company", file.path(d, "programs", "company_setup.R"))
  writeLines(c("# top", "# ==== common:", "x <- 1", "# ==== page:", "p <- 1"), file.path(d, "programs", "study_setup.R"))
  writeLines("# user", file.path(d, "programs", "study_user.R"))
  writeLines("f <- function() 1", file.path(d, "spec", "series", "s1", "R", "f.R"))
  writeLines(c("settings:", "  adam_levels: none"), file.path(d, "study.yml"))
  writeLines("rounding: sas", file.path(d, "spec", "options.yml"))
  saveRDS(data.frame(a = 1:10), file.path(d, "data", "adam", "adsl.rds"))
  d
}
rec_save <- function(d, id = "T-1", ard = data.frame(x = 1:3), definition = "def1", ...) {
  suppressMessages(utils::capture.output(
    tfl_ard_save(ard, id, definition = definition,
                 sources = c(company = "programs/company_setup.R", setup = "programs/study_setup.R",
                             user = "programs/study_user.R"),
                 data = c("data/adam/adsl.rds" = file.path(d, "data", "adam", "adsl.rds")),
                 how = "run", dir = d, ...)))
}

test_that("a record holds what the ARD was made from; paths are the study's own", {
  d <- rec_study()
  rec_save(d)
  r <- tfl_ard_record("T-1", d)
  expect_named(r, c("item", "key", "value"))
  expect_true(all(c("meta", "file", "definition", "setup", "series", "data", "package", "setting") %in% r$item))
  expect_identical(r$value[r$item == "meta" & r$key == "how"], "run")
  expect_identical(r$value[r$item == "meta" & r$key == "rows"], "3")
  expect_identical(r$key[r$item == "series"], "spec/series/s1/R/f.R")
  expect_identical(r$key[r$item == "data"], "data/adam/adsl.rds")
  expect_false(any(grepl(basename(d), unlist(r), fixed = TRUE)))
  expect_identical(tfl_ard_check("T-1", d, definition = "def1")$status, "same")
})

test_that("a way a program was started that is not known reads other", {
  d <- rec_study()
  withr::local_options(tflspec.ard_sources = NULL)
  suppressMessages(utils::capture.output(tfl_ard_save(data.frame(x = 1), "T-1", how = "by hand", dir = d)))
  r <- tfl_ard_record("T-1", d)
  expect_identical(r$value[r$item == "meta" & r$key == "how"], "other")
})

test_that("the status row <id>.csv is what save_ard() wrote before", {
  d <- rec_study()
  rec_save(d)
  r <- tfl_ard_record("T-1", d)
  row <- data.frame(output_id = "T-1", definition = "def1",
                    built = r$value[r$item == "meta" & r$key == "built"], rows = "3", error = "",
                    stringsAsFactors = FALSE)
  for (k in c("company", "setup", "user")) {
    row[[k]] <- r$value[r$item == "setup" & r$key == k]
  }
  want <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(row, want, row.names = FALSE)
  got <- file.path(d, "output", "ard", "report", "T-1.csv")
  expect_identical(readBin(got, "raw", 1e5), readBin(want, "raw", 1e5))
})

test_that("no record is no record, not an error, and never the same", {
  d <- rec_study()
  rec_save(d)
  f <- file.path(d, "output", "ard", "report", "T-1.record.tsv")
  # one that stops short is none
  x <- readLines(f)
  writeLines(x[-length(x)], f)
  expect_null(tfl_ard_record("T-1", d))
  expect_identical(tfl_ard_check("T-1", d)$status, "no record")
  expect_false(tfl_ard_check("T-1", d)$same)
  # an ARD of before the record: its file and the status row only
  unlink(f)
  expect_null(tfl_ard_record("T-1", d))
  expect_identical(tfl_ard_check("T-1", d, definition = "def1")$status, "no record")
  # no ARD at all
  expect_null(tfl_ard_record("T-9", d))
})

test_that("a record is written whole or not at all, the old one away first", {
  d <- rec_study()
  rec_save(d)
  out <- file.path(d, "output", "ard", "report")
  # the new record cannot be written: the ARD is there, with no record
  local_mocked_bindings(.ard_rec_write = function(...) stop("full"))
  expect_warning(rec_save(d, ard = data.frame(x = 1:5)), "no record|has none|could not")
  expect_identical(nrow(readRDS(file.path(out, "T-1.rds"))), 5L)
  expect_null(tfl_ard_record("T-1", d))
  expect_false(file.exists(file.path(out, "T-1.csv")))
})

test_that("an old record that cannot be taken away stops the save: the old ARD stays", {
  d <- rec_study()
  rec_save(d)
  out <- file.path(d, "output", "ard", "report")
  md5 <- unname(tools::md5sum(file.path(out, "T-1.rds")))
  tsv <- file.path(out, "T-1.record.tsv")
  # (a record that is a folder with a file in it cannot be removed)
  unlink(tsv)
  dir.create(tsv)
  writeLines("x", file.path(tsv, "x"))
  expect_error(rec_save(d, ard = data.frame(x = 1:5)), "cannot be taken away")
  expect_identical(unname(tools::md5sum(file.path(out, "T-1.rds"))), md5)
})

test_that("tabs, line ends, backslashes and Japanese in a value come back as they were", {
  f <- withr::local_tempfile(fileext = ".tsv")
  v <- c("a\tb", "line1\nline2", "back\\slash \\n", "日本語のエラー: 欠測", "")
  rec <- data.frame(item = "meta", key = c("k\t1", "k2", "k3", "k4", "k5"), value = v, stringsAsFactors = FALSE)
  .ard_rec_write(rec, f)
  b <- readBin(f, "raw", 3L)
  expect_false(identical(b, as.raw(c(0xef, 0xbb, 0xbf))))
  got <- .ard_rec_read(f)
  expect_identical(got$value, v)
  expect_identical(got$key, rec$key)
  expect_identical(Encoding(got$value[4L]), "UTF-8")
})

test_that("a study copied or moved is the same study; a changed file is named", {
  d <- rec_study()
  rec_save(d)
  # a copy elsewhere, the files' times kept
  e <- withr::local_tempdir()
  file.copy(d, e, recursive = TRUE, copy.date = TRUE)
  copy <- file.path(e, basename(d))
  chk <- tfl_ard_check("T-1", copy, definition = "def1")
  expect_identical(chk$status, "same")
  # a copy that has new times, the same bytes: the md5 says it is the same
  f <- file.path(copy, "data", "adam", "adsl.rds")
  Sys.setFileTime(f, Sys.time() - 3600)
  expect_identical(tfl_ard_check("T-1", copy, definition = "def1")$status, "same")
  # the same size, other bytes, another time: differs, and the file is named
  x <- readBin(f, "raw", file.size(f))
  x[length(x)] <- as.raw((as.integer(x[length(x)]) + 1L) %% 256L)
  writeBin(x, f)
  Sys.setFileTime(f, Sys.time() - 7200)
  chk <- tfl_ard_check("T-1", copy, definition = "def1")
  expect_identical(chk$status, "differs")
  expect_identical(chk$differs$item, "data")
  expect_identical(chk$differs$key, "data/adam/adsl.rds")
  # the definition that is not the record's, a setup file, a series' file
  expect_true("definition" %in% tfl_ard_check("T-1", d, definition = "other")$differs$item)
  writeLines("# changed", file.path(d, "programs", "study_user.R"))
  expect_identical(tfl_ard_check("T-1", d, definition = "def1")$differs$key, "user")
  writeLines("g <- function() 2", file.path(d, "spec", "series", "s1", "R", "g.R"))
  expect_true("spec/series/s1/R/g.R" %in% tfl_ard_check("T-1", d, definition = "def1")$differs$key)
})

test_that("a data file over the md5 limit is decided by its time alone", {
  d <- rec_study()
  withr::local_options(tflspec.ard_md5_max_mb = 0)
  rec_save(d)
  f <- file.path(d, "data", "adam", "adsl.rds")
  Sys.setFileTime(f, Sys.time() - 3600)
  expect_identical(tfl_ard_check("T-1", d, definition = "def1")$status, "differs")
})

test_that("a change of the setup page alone leaves the ARD's setup the same", {
  d <- rec_study()
  rec_save(d)
  writeLines(c("# top", "# ==== common:", "x <- 1", "# ==== page:", "p <- 2"), file.path(d, "programs", "study_setup.R"))
  expect_identical(tfl_ard_check("T-1", d, definition = "def1")$status, "same")
})

test_that("study_helpers.R's save_ard() writes the record through tfl_ard_save()", {
  d <- rec_study()
  e <- new.env()
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = e)
  withr::local_dir(d)
  withr::local_options(tflspec.ard_sources = NULL)
  utils::capture.output(e$save_ard(data.frame(x = 1:2), "T-2", definition = "d2"))
  expect_false(is.null(tfl_ard_record("T-2", d)))
  expect_true(file.exists(file.path(d, "output", "ard", "report", "T-2.csv")))
})

test_that("same is said only when everything was judged: no spec, no definition: unknown", {
  d <- rec_study()
  rec_save(d)
  chk <- tfl_ard_check("T-1", d)
  expect_identical(chk$status, "unknown")
  expect_false(chk$same)
  expect_identical(chk$not_judged, "definition")
  expect_identical(nrow(chk$differs), 0L)
  # what differs is still named
  writeLines("# changed", file.path(d, "programs", "study_user.R"))
  expect_identical(tfl_ard_check("T-1", d)$status, "differs")
})

test_that("an ARD with no definition has its own program as the code; one with a definition does not", {
  d <- rec_study()
  dir.create(file.path(d, "programs", "ard"), recursive = TRUE)
  prog <- function(date, line) c(strrep("#", 3), "# ================", paste("#  Generated:", date),
                                 "# ================", "x <- 1", line)
  f <- file.path(d, "programs", "ard", "T-1.R")
  writeLines(prog("2026-12-01", "y <- 2"), f)
  # no definition: the person's own program, its text counts, the banner's date does not
  rec_save(d, definition = NA_character_)
  writeLines(prog("2027-01-10", "y <- 2"), f)
  expect_identical(tfl_ard_check("T-1", d, definition = "any")$differs$item, "definition")
  writeLines(prog("2027-01-10", "y <- 3"), f)
  expect_true("code" %in% tfl_ard_check("T-1", d, definition = "any")$differs$item)
  # a definition: a generated program written in another layout (a package
  # update) is no change of the ARD
  writeLines(prog("2026-12-01", "y <- 2"), f)
  rec_save(d)
  writeLines(c(prog("2027-01-10", "y <- 2"), "z <- 5", "# a new layout"), f)
  expect_identical(tfl_ard_check("T-1", d, definition = "def1")$status, "same")
})

test_that("the definition is worked out from the spec files; a label changes nothing, an analysis does", {
  d <- withr::local_tempdir()
  file.copy(test_path("fixtures", "programs-family", "study", "sample"), d, recursive = TRUE)
  st <- file.path(d, "sample")
  now <- .ard_rec_definition_now(st, "T-14-1-1")[1L]
  expect_match(now, "^[0-9a-f]{32}$")
  suppressMessages(utils::capture.output(
    tfl_ard_save(data.frame(x = 1), "T-14-1-1", definition = now, dir = st, how = "run")))
  expect_identical(tfl_ard_check("T-14-1-1", st)$status, "same")
  # a code list's label, the report's label: the same ARD (2-3-6)
  f <- file.path(st, "spec", "outputs", "T-14-1-1.yml")
  x <- readLines(f)
  writeLines(sub("      label: Female", "      label: Woman", x, fixed = TRUE), f)
  expect_identical(tfl_ard_check("T-14-1-1", st)$status, "same")
  # an analysis's variable: another ARD
  writeLines(sub("      - AGE", "      - WEIGHTBL", x, fixed = TRUE), f)
  chk <- tfl_ard_check("T-14-1-1", st)
  expect_identical(chk$status, "differs")
  expect_identical(chk$differs$item, "definition")
})

# the sample study as a study folder, with a record saved the way a program of
# the app does: the definition without the rounding row, with adam_meta
rec_sample <- function() {
  d <- withr::local_tempdir(.local_envir = parent.frame())
  file.copy(test_path("fixtures", "programs-family", "study", "sample"), d, recursive = TRUE)
  file.path(d, "sample")
}

test_that("a record made with the definition the app's programs carry is the same, a rounding change is not", {
  st <- rec_sample()
  v <- .ard_rec_definition_now(st, "T-14-1-1")
  expect_gte(length(v), 2L)
  # (the app's program: without the rounding row, with adam_meta -- the second)
  suppressMessages(utils::capture.output(
    tfl_ard_save(data.frame(x = 1), "T-14-1-1", definition = v[2L], dir = st, how = "run")))
  expect_identical(tfl_ard_check("T-14-1-1", st)$status, "same")
  # the same record after a run of tflspec's own build: the current one
  suppressMessages(utils::capture.output(
    tfl_ard_save(data.frame(x = 1), "T-14-1-1", definition = v[1L], dir = st, how = "run")))
  expect_identical(tfl_ard_check("T-14-1-1", st)$status, "same")
  # the rounding alone (the record of the app's program again)
  suppressMessages(utils::capture.output(
    tfl_ard_save(data.frame(x = 1), "T-14-1-1", definition = v[2L], dir = st, how = "run")))
  writeLines("rounding: r", file.path(st, "spec", "options.yml"))
  chk <- tfl_ard_check("T-14-1-1", st)
  expect_identical(chk$status, "differs")
  expect_identical(chk$differs$item, "setting")
  expect_identical(chk$differs$key, "rounding")
})

test_that("adam_meta: a label changes nothing, a code does", {
  st <- rec_sample()
  v <- .ard_rec_definition_now(st, "T-14-1-1")
  suppressMessages(utils::capture.output(
    tfl_ard_save(data.frame(x = 1), "T-14-1-1", definition = v[2L], dir = st, how = "run")))
  rec <- tfl_ard_record("T-14-1-1", st)
  expect_true(any(grepl("^adam_meta ", rec$key[rec$item == "setting"])))
  f <- file.path(st, "spec", "defaults.yml")
  x <- readLines(f)
  from <- grep("^adam_meta:", x)
  tail_of <- function(fun) {
    r <- x
    r[from:length(x)] <- fun(x[from:length(x)])
    r
  }
  expect_true(any(grepl("decode", x)))
  # a decode (the label) of a code
  y <- tail_of(function(l) sub("(decode: *)['\"]?[^'\"]*['\"]?$", "\\1\"Another label\"", l))
  expect_false(identical(x, y))
  writeLines(y, f)
  expect_identical(tfl_ard_check("T-14-1-1", st)$status, "same")
  # a code: another value
  z <- tail_of(function(l) sub("(value: *)['\"]?[A-Za-z0-9<>]+['\"]?$", "\\1\"ZZ9\"", l))
  expect_false(identical(x, z))
  writeLines(z, f)
  chk <- tfl_ard_check("T-14-1-1", st)
  expect_identical(chk$status, "differs")
  expect_true("setting" %in% chk$differs$item)
  expect_true(any(grepl("^adam_meta ", chk$differs$key)))
})

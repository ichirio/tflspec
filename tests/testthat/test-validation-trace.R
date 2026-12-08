# The traceability kit (inst/validation/, rtfreporter's form plus the column
# "implementation"): the functional spec's requirements (tfl_dev
# spec/tflspec/, IDs SR0001..; requirements.csv is made by tfl_dev
# spec/tools/spec_ids.py from the traced parts, spec/traced.txt), the tests
# that assert them and the code that does them.  Traced so far: chapters 1-3
# and 5-1-20 with its static check rules.  Until tflspec's pre-CRAN release
# this is a development aid that holds two things: the files are consistent
# (C0) and no new gap opens.
#
# traceability_matrix.csv has three kinds of row:
# - a test: file, test, ft, fr (the requirements it asserts, space-separated,
#   as in rtfreporter), no implementation;
# - a requirement: no test, fr, implementation ("R/a.R: f() / man/f.Rd; R/b.R: .g()");
# - an internal function of a traced file that no requirement names: fr
#   "none" (checked: only traced code reaches it) or "todo" (not judged
#   until its chapter is traced), implementation "R/a.R: .g()".

.tr_read <- function(f) {
  p <- system.file("validation", f, package = "tflspec")
  if (!nzchar(p)) p <- test_path("..", "..", "inst", "validation", f)
  utils::read.csv(p, colClasses = "character", na.strings = "", stringsAsFactors = FALSE,
                  encoding = "UTF-8")
}

# The source tree, when the tests run in it (not in R CMD check)
.tr_src <- function(...) {
  p <- test_path("..", "..", ...)
  if (file.exists(p)) p else NA_character_
}

.tr_none <- "\u306a\u3057"  # "none": a function no requirement asks for
.tr_todo <- "todo"

# The files whose every function is judged: no "todo" row may come back
.tr_full <- c("R/check_spec_define_codes.R", "R/check_spec_header_n.R", "R/check_spec_layout.R",
              "R/plan_repeats.R")

# The most implemented requirements with no test (8 when the matrix was
# started, 2026-12-09): it only goes down
.tr_gaps_max <- 8L

# The names of the test_that() blocks of every test file
.tr_test_names <- function() {
  files <- list.files(test_path(), "^test-.*[.]R$", full.names = TRUE)
  out <- lapply(files, function(f) {
    ex <- parse(f, keep.source = FALSE, encoding = "UTF-8")
    nm <- unlist(lapply(ex, function(e) {
      if (is.call(e) && identical(e[[1L]], as.name("test_that")) && is.character(e[[2L]])) e[[2L]]
    }))
    if (length(nm)) data.frame(file = basename(f), test = nm, stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

# "R/a.R: f() / man/f.Rd; R/b.R: .g()" -> file, fn, rd
.tr_impl <- function(x) {
  x <- x[!is.na(x)]
  e <- trimws(unlist(strsplit(x, ";", fixed = TRUE)))
  e <- e[nzchar(e)]
  data.frame(file = sub(":.*$", "", e),
             fn = ifelse(grepl(": [^ ]+\\(\\)", e), sub("^[^:]+: ([^ (]+)\\(\\).*$", "\\1", e), NA),
             rd = ifelse(grepl(" / ", e, fixed = TRUE), sub("^.* / ", "", e), NA),
             stringsAsFactors = FALSE)
}

# The top-level functions a source file defines, but the exported ones
.tr_defined <- function(root, f) {
  src <- readLines(file.path(root, f), encoding = "UTF-8", warn = FALSE)
  fn <- sub("^([A-Za-z.][A-Za-z0-9._]*)\\s*<-\\s*function\\b.*$", "\\1",
            grep("^[A-Za-z.][A-Za-z0-9._]*\\s*<-\\s*function\\b", src, value = TRUE, perl = TRUE),
            perl = TRUE)
  setdiff(fn, getNamespaceExports("tflspec"))
}

test_that("the requirements: unique ids, a parent that is there, a kind and a status", {
  fr <- .tr_read("requirements.csv")
  expect_named(fr, c("id", "parent", "area", "kind", "statement", "functions", "since", "status",
                     "notes"))
  expect_false(anyDuplicated(fr$id) > 0L)
  expect_true(all(grepl("^SR[0-9]{4}$", fr$id)))
  expect_true(all(is.na(fr$parent) | fr$parent %in% fr$id))
  expect_true(all(grepl("^[0-9]+-[0-9]+$", fr$area)))
  expect_true(all(fr$kind %in% c("behaviour", "argument", "data", "guard", "interaction")))
  expect_false(any(is.na(fr$statement)))
  expect_true(all(fr$status %in% c("active", "draft")))
})

test_that("the matrix: its tests are there, one ft each, to implemented requirements", {
  skip_on_cran()
  fr <- .tr_read("requirements.csv")
  map <- .tr_read("traceability_matrix.csv")
  expect_named(map, c("file", "test", "ft", "fr", "implementation"))
  active <- fr$id[fr$status == "active"]
  tst <- map[!is.na(map$test), ]
  expect_true(all(!is.na(tst$file) & is.na(tst$implementation)))
  expect_true(all(grepl("^ST[0-9]{4}$", tst$ft)))
  expect_false(anyDuplicated(tst$ft) > 0L)
  expect_false(anyDuplicated(tst[c("file", "test")]) > 0L)
  ids <- unlist(strsplit(tst$fr, " ", fixed = TRUE))
  expect(all(ids %in% active), paste("Tests mapped to requirements that are not implemented:",
                                     paste(setdiff(ids, active), collapse = " ")))
  tb <- .tr_test_names()
  gone <- !paste(tst$file, tst$test, sep = "\r") %in% paste(tb$file, tb$test, sep = "\r")
  expect(!any(gone), paste0("traceability_matrix.csv names tests that are not there (renamed?):\n",
                            paste(tst$file[gone], tst$test[gone], sep = ": ", collapse = "\n")))
  # the other rows: a requirement's or a function's, with no test
  oth <- map[is.na(map$test), ]
  expect_true(all(is.na(oth$file) & is.na(oth$ft) & !is.na(oth$implementation)))
  expect_true(all(oth$fr %in% c(active, .tr_none, .tr_todo)))
  # one row a requirement, for every implemented one
  rq <- oth$fr[!oth$fr %in% c(.tr_none, .tr_todo)]
  expect_false(anyDuplicated(rq) > 0L)
  expect(all(active %in% rq), paste(
    "Implemented requirements with no row (its implementation) in traceability_matrix.csv:",
    paste(setdiff(active, rq), collapse = " ")))
})

test_that("the implementation column names functions that are there, and their help", {
  skip_on_cran()
  map <- .tr_read("traceability_matrix.csv")
  im <- .tr_impl(map$implementation)
  im <- unique(im[!is.na(im$fn), ])
  ns <- asNamespace("tflspec")
  r <- startsWith(im$file, "R/")
  miss <- im$fn[r][!vapply(im$fn[r], exists, logical(1), envir = ns, inherits = FALSE)]
  expect(!length(miss), paste("Functions not in tflspec:", paste(unique(miss), collapse = " ")))
  # a function in inst/ is defined in its file
  for (f in unique(im$file[!r & grepl("[.]R$", im$file)])) {
    p <- system.file(sub("^inst/", "", f), package = "tflspec")
    src <- paste(readLines(p, encoding = "UTF-8", warn = FALSE), collapse = "\n")
    fns <- im$fn[im$file == f]
    there <- vapply(fns, function(fn) grepl(paste0("(^|\n)", gsub(".", "[.]", fn, fixed = TRUE),
                                                   " *<- *function"), src), logical(1))
    expect(all(there), paste(f, "does not define:", paste(fns[!there], collapse = " ")))
  }
  # an exported function's help page is named (not the dot ones tflplanner uses)
  ex <- grep("^[^.]", getNamespaceExports("tflspec"), value = TRUE)
  no_rd <- unique(im$fn[r & im$fn %in% ex & is.na(im$rd)])
  expect(!length(no_rd), paste("Exported functions with no help page named:",
                               paste(no_rd, collapse = " ")))
  # the source files and help pages (in the source tree)
  root <- .tr_src("DESCRIPTION")
  skip_if(is.na(root), "not in the source tree")
  paths <- unique(c(im$file, stats::na.omit(im$rd)))
  there <- file.exists(file.path(dirname(root), paths))
  expect(all(there), paste("Not there:", paste(paths[!there], collapse = " ")))
})

test_that("no new gap: implemented requirements with no test do not grow", {
  skip_on_cran()
  fr <- .tr_read("requirements.csv")
  map <- .tr_read("traceability_matrix.csv")
  active <- fr$id[fr$status == "active"]
  tested <- unlist(strsplit(map$fr[!is.na(map$test)], " ", fixed = TRUE))
  gap <- setdiff(active, tested)
  expect(length(gap) <= .tr_gaps_max, paste0(
    "Implemented requirements with no test: ", length(gap), " (at most ", .tr_gaps_max,
    "); link a test to: ", paste(gap, collapse = " ")))
})

test_that("no new gap: every internal function of a traced file is in the matrix", {
  skip_on_cran()
  map <- .tr_read("traceability_matrix.csv")
  root <- .tr_src("DESCRIPTION")
  skip_if(is.na(root), "not in the source tree")
  root <- dirname(root)
  im <- .tr_impl(map$implementation)
  files <- unique(im$file[startsWith(im$file, "R/")])
  defined <- unlist(lapply(files, function(f) paste(f, .tr_defined(root, f))))
  new <- setdiff(defined, paste(im$file, im$fn))
  expect(!length(new), paste0(
    "Functions in traced files that traceability_matrix.csv does not list; link them to ",
    "their requirement, or add a row with fr \"", .tr_none, "\" or \"", .tr_todo, "\":\n",
    paste(new, collapse = "\n")))
  # a function's row goes with it
  fun <- .tr_impl(map$implementation[map$fr %in% c(.tr_none, .tr_todo)])
  gone <- setdiff(paste(fun$file, fun$fn), defined)
  expect(!length(gone), paste("Rows for functions that are gone:", paste(gone, collapse = " ")))
  # a fully traced file has no function left to judge
  todo <- .tr_impl(map$implementation[map$fr == .tr_todo])
  back <- todo$file %in% .tr_full
  expect(!any(back), paste("Functions to judge (todo) in fully traced files:",
                           paste(todo$file[back], todo$fn[back], collapse = " ")))
})

test_that("the review and the deviations have rtfreporter's columns", {
  expect_named(.tr_read("traceability_review.csv"),
               c("ft", "fr", "verdict", "evidence", "fr_covered"))
  expect_named(.tr_read("deviations.csv"),
               c("ids", "item", "risk", "risk_basis", "reason", "action"))
})

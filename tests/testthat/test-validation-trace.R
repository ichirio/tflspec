# The traceability kit (inst/validation/, rtfreporter's form plus the column
# "implementation"): the functional spec's requirements (tfl_dev
# spec/tflspec/, IDs SR0001.. and the static check rules K01..), the tests
# that assert them and the code that does them.  Filled so far: chapters 1-3
# and 5-1-20 with its rules.  Until tflspec's pre-CRAN release this is a
# development aid that holds two things: the files are consistent (C0) and no
# new gap opens (an implemented requirement with no test, a function in a
# traced file that the table does not list).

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

.tr_none <- "なし"  # "none": a function no requirement asks for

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

test_that("the requirements: unique ids, a parent that is there, a kind and a status", {
  fr <- .tr_read("requirements.csv")
  expect_named(fr, c("id", "parent", "area", "kind", "statement", "functions", "since", "status",
                     "notes"))
  expect_false(anyDuplicated(fr$id) > 0L)
  expect_true(all(grepl("^(SR[0-9]{4}|K[0-9]{2})$", fr$id)))
  expect_true(all(is.na(fr$parent) | fr$parent %in% fr$id))
  expect_true(all(grepl("^[0-9]+-[0-9]+$", fr$area)))
  expect_true(all(fr$kind %in% c("behaviour", "argument", "data", "guard", "interaction")))
  expect_false(any(is.na(fr$statement)))
  expect_true(all(fr$status %in% c("active", "draft")))
})

test_that("the matrix: its tests are there, one ft per test, known requirements", {
  skip_on_cran()
  fr <- .tr_read("requirements.csv")
  map <- .tr_read("traceability_matrix.csv")
  expect_named(map, c("file", "test", "ft", "fr", "implementation"))
  expect_true(all(map$fr %in% c(fr$id, .tr_none)))
  # (only a gap row may have no implementation: the code does not do it)
  expect_false(any(is.na(map$implementation) & !is.na(map$test)))
  linked <- map[!is.na(map$test), ]
  expect_true(all(grepl("^ST[0-9]{4}$", linked$ft)))
  expect_true(all(is.na(map$ft[is.na(map$test)])))
  # one ft names one test, and a test has one ft
  pair <- unique(linked[c("file", "test", "ft")])
  expect_false(anyDuplicated(pair$ft) > 0L)
  expect_false(anyDuplicated(pair[c("file", "test")]) > 0L)
  # a test is named once per requirement
  expect_false(anyDuplicated(linked[c("ft", "fr")]) > 0L)
  tb <- .tr_test_names()
  gone <- !paste(linked$file, linked$test, sep = "\r") %in% paste(tb$file, tb$test, sep = "\r")
  expect(!any(gone), paste0("traceability_matrix.csv names tests that are not there (renamed?):\n",
                            paste(unique(paste(linked$file[gone], linked$test[gone], sep = ": ")),
                                  collapse = "\n")))
  # a requirement has one implementation
  im <- unique(map[map$fr != .tr_none, c("fr", "implementation")])
  expect_false(anyDuplicated(im$fr) > 0L)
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
  # the source files and help pages (in the source tree)
  root <- .tr_src("DESCRIPTION")
  skip_if(is.na(root), "not in the source tree")
  root <- dirname(root)
  paths <- unique(c(im$file, stats::na.omit(im$rd)))
  expect(all(file.exists(file.path(root, paths))),
         paste("Not there:", paste(paths[!file.exists(file.path(root, paths))], collapse = " ")))
  # an exported function's help page is named (not the dot ones tflplanner uses)
  ex <- grep("^[^.]", getNamespaceExports("tflspec"), value = TRUE)
  no_rd <- unique(im$fn[r & im$fn %in% ex & is.na(im$rd)])
  expect(!length(no_rd), paste("Exported functions with no help page named:",
                               paste(no_rd, collapse = " ")))
})

test_that("no new gap: every implemented requirement is in the matrix, tested or listed", {
  skip_on_cran()
  fr <- .tr_read("requirements.csv")
  map <- .tr_read("traceability_matrix.csv")
  active <- fr$id[fr$status == "active"]
  expect(all(active %in% map$fr), paste(
    "Implemented requirements not in traceability_matrix.csv; link a test, or add a row",
    "with no test (a gap):", paste(setdiff(active, map$fr), collapse = " ")))
  tested <- unique(map$fr[!is.na(map$test)])
  gap <- unique(map$fr[is.na(map$test) & map$fr != .tr_none])
  # a gap row goes when its requirement gets a test
  expect(!length(intersect(gap, tested)), paste(
    "These requirements have a test now; take their gap rows off:",
    paste(intersect(gap, tested), collapse = " ")))
  # the gaps only shrink (10 when the matrix was started, 2026-12-09)
  expect_lte(length(gap), 10L)
  # a requirement not implemented is not in the matrix yet
  expect(all(map$fr %in% c(active, .tr_none)), paste(
    "Rows for requirements that are not implemented:",
    paste(setdiff(map$fr, c(active, .tr_none)), collapse = " ")))
})

test_that("no new gap: every internal function of a traced file is in the matrix", {
  skip_on_cran()
  map <- .tr_read("traceability_matrix.csv")
  root <- .tr_src("DESCRIPTION")
  skip_if(is.na(root), "not in the source tree")
  root <- dirname(root)
  im <- .tr_impl(map$implementation)
  listed <- unique(paste(im$file, im$fn))
  files <- unique(im$file[startsWith(im$file, "R/")])
  ex <- getNamespaceExports("tflspec")
  defined <- unlist(lapply(files, function(f) {
    src <- readLines(file.path(root, f), encoding = "UTF-8", warn = FALSE)
    fn <- sub("^([A-Za-z.][A-Za-z0-9._]*)\\s*<-\\s*function\\b.*$", "\\1",
              grep("^[A-Za-z.][A-Za-z0-9._]*\\s*<-\\s*function\\b", src, value = TRUE, perl = TRUE),
              perl = TRUE)
    if (length(fn)) paste(f, setdiff(fn, ex))
  }))
  new <- setdiff(defined, listed)
  expect(!length(new), paste0(
    "Functions in traced files that traceability_matrix.csv does not list; link them to ",
    "their requirement, or add a row with fr \"", .tr_none, "\":\n", paste(new, collapse = "\n")))
  # a function listed as "none" is still there
  im_none <- .tr_impl(map$implementation[map$fr == .tr_none])
  none <- unique(paste(im_none$file, im_none$fn))
  gone <- setdiff(none, defined)
  expect(!length(gone), paste("Rows for functions that are gone:", paste(gone, collapse = " ")))
})

test_that("the review and the deviations have rtfreporter's columns", {
  expect_named(.tr_read("traceability_review.csv"),
               c("ft", "fr", "verdict", "evidence", "fr_covered"))
  expect_named(.tr_read("deviations.csv"),
               c("ids", "item", "risk", "risk_basis", "reason", "action"))
})

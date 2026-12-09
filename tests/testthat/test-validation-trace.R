# The traceability kit (inst/validation/, rtfreporter's form plus the column
# "implementation"): the functional spec's requirements (tfl_dev
# spec/tflspec/, IDs SR0001..; requirements.csv is tfl_dev
# spec/tools/spec_ids.py's output for the traced parts, spec/traced.txt), the
# tests that assert them and the code that does them.  The rules are in tfl_dev
# spec/tools/README.md.  Traced so far: chapters 1-3 and 5-1-20 with its
# static check rules.  Until tflspec's pre-CRAN release this is a
# development aid that holds two things: the files are consistent (C0) and no
# new gap opens.
#
# traceability_matrix.csv has three kinds of row:
# - a test: file, test, ft, fr (the requirements it asserts, space-separated,
#   as in rtfreporter), no implementation;
# - a requirement: no test, fr, implementation: the functions that do it and
#   at least one entry a user reads ("R/a.R: f() / man/f.Rd; R/b.R: .g()");
# - an internal function of a fully traced file (.tr_full) that no
#   requirement names: fr "none" -- no requirement of its own, a part of
#   its callers', which are all named or "none" themselves.

.tr_read <- function(f) {
  p <- system.file("validation", f, package = "tflspec")
  if (!nzchar(p)) p <- test_path("..", "..", "inst", "validation", f)
  utils::read.csv(p, colClasses = "character", na.strings = "", stringsAsFactors = FALSE,
                  check.names = FALSE, encoding = "UTF-8")
}

# The source tree, when the tests run in it (not in R CMD check)
.tr_root <- function() {
  p <- test_path("..", "..", "DESCRIPTION")
  if (file.exists(p)) dirname(p) else NA_character_
}

.tr_none <- "\u306a\u3057"  # "none"

# The files whose every function is a requirement's or "none"
.tr_full <- c("R/check_spec_define_codes.R", "R/check_spec_header_n.R", "R/check_spec_layout.R",
              "R/plan_repeats.R")

# Functions a requirement's statement names that are not tflspec's: other
# packages' (cards, ggsurvfit), page keys written as calls, the study helpers
.tr_other_fns <- c("add_risktable", "ard_pairwise", "ard_strata", "keep_min_pct", "rtf_figures",
                   "rtf_tables")

# The names of the test_that() blocks of the given test files
.tr_test_names <- function(files) {
  out <- lapply(file.path(test_path(), unique(files)), function(f) {
    ex <- parse(f, keep.source = FALSE, encoding = "UTF-8")
    nm <- unlist(lapply(ex, function(e) {
      if (is.call(e) && identical(e[[1L]], as.name("test_that")) && is.character(e[[2L]])) e[[2L]]
    }))
    if (length(nm)) data.frame(file = basename(f), test = nm, stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

# An implementation entry: a file, its function, its help ("/ man/x.Rd",
# "/ vignettes/articles/x.Rmd")
.tr_entry <- paste0("^((R|inst)/[^ :;]+)(: ([A-Za-z.][A-Za-z0-9._]*)\\(\\))?",
                    "((?: / (?:man/[^ ;]+[.]Rd|vignettes/[^ ;]+[.]Rmd))*)$")

.tr_impl <- function(x) {
  e <- trimws(unlist(strsplit(x[!is.na(x)], ";", fixed = TRUE)))
  e <- e[nzchar(e)]
  ok <- grepl(.tr_entry, e, perl = TRUE)
  help <- sub(.tr_entry, "\\5", e, perl = TRUE)
  data.frame(entry = e, ok = ok,
             file = ifelse(ok, sub(.tr_entry, "\\1", e, perl = TRUE), NA),
             fn = ifelse(ok & grepl(": ", e, fixed = TRUE), sub(.tr_entry, "\\4", e, perl = TRUE),
                         NA),
             help = ifelse(ok & nzchar(help), help, NA), stringsAsFactors = FALSE)
}

# The top-level functions of the package's R files: file, name, and the body
# without its comments (to see whom it calls)
.tr_defs <- function(root) {
  out <- lapply(list.files(file.path(root, "R"), "[.]R$"), function(b) {
    src <- readLines(file.path(root, "R", b), encoding = "UTF-8", warn = FALSE)
    at <- grep("^[A-Za-z.][A-Za-z0-9._]*\\s*<-\\s*function\\b", src, perl = TRUE)
    if (!length(at)) return(NULL)
    end <- c(at[-1L] - 1L, length(src))
    body <- vapply(seq_along(at), function(i) {
      x <- src[at[i]:end[i]]
      paste(x[!grepl("^\\s*#", x)], collapse = "\n")
    }, character(1))
    data.frame(file = paste0("R/", b), fn = sub("^([A-Za-z.][A-Za-z0-9._]*).*$", "\\1", src[at]),
               body = body, stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

.tr_callers <- function(defs, fn) {
  rx <- paste0("(?<![A-Za-z0-9._])", gsub(".", "\\.", fn, fixed = TRUE), "(?![A-Za-z0-9._])")
  hit <- grepl(rx, defs$body, perl = TRUE) & defs$fn != fn
  paste(defs$file[hit], defs$fn[hit])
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
  # an implemented requirement names tflspec's exported functions (or another package's)
  fns <- unique(stats::na.omit(unlist(strsplit(fr$functions[fr$status == "active"], ";",
                                               fixed = TRUE))))
  bad <- setdiff(fns, c(getNamespaceExports("tflspec"), .tr_other_fns))
  expect(!length(bad), paste("functions that are not tflspec's exports:", paste(bad, collapse = " ")))
})

test_that("the kit's CSV files are strict CSV, every record whole", {
  skip_on_cran()
  # (RFC 4180, as rtfreporter's test-validation-kit.R)
  field <- "(\"(?:[^\"]|\"\")*+\"|[^,\"]*+)"
  record <- paste0("^", field, "(?:,", field, ")*+$")
  for (f in c("requirements.csv", "traceability_matrix.csv", "deviations.csv",
              "exports_not_traced.csv")) {
    path <- system.file("validation", f, package = "tflspec")
    if (!nzchar(path)) path <- test_path("..", "..", "inst", "validation", f)
    lines <- readLines(path, encoding = "UTF-8", warn = FALSE)
    expect_identical(which(!grepl(record, lines, perl = TRUE)), integer(0),
                     label = paste(f, "lines that are not strict CSV"))
    n <- utils::count.fields(path, sep = ",", quote = "\"")
    expect_true(all(n == n[1L]), label = paste(f, "has the same number of fields in every record"))
  }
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
  tb <- .tr_test_names(tst$file)
  gone <- !paste(tst$file, tst$test, sep = "\r") %in% paste(tb$file, tb$test, sep = "\r")
  expect(!any(gone), paste0("traceability_matrix.csv names tests that are not there (renamed?):\n",
                            paste(tst$file[gone], tst$test[gone], sep = ": ", collapse = "\n")))
  # the other rows: a requirement's or a function's, with no test
  oth <- map[is.na(map$test), ]
  expect_true(all(is.na(oth$file) & is.na(oth$ft) & !is.na(oth$implementation)))
  expect_true(all(oth$fr %in% c(active, .tr_none)))
  # one row a requirement, for every implemented one, with an entry a user reads
  rq <- oth[oth$fr != .tr_none, ]
  expect_false(anyDuplicated(rq$fr) > 0L)
  expect(all(active %in% rq$fr), paste(
    "Implemented requirements with no row (its implementation) in traceability_matrix.csv:",
    paste(setdiff(active, rq$fr), collapse = " ")))
  no_help <- rq$fr[!vapply(rq$implementation, function(x) any(!is.na(.tr_impl(x)$help)),
                           logical(1))]
  expect(!length(no_help), paste(
    "Requirements with no help page or article in their implementation:",
    paste(no_help, collapse = " ")))
  # a "none" function is in no requirement's row
  fun <- .tr_impl(oth$implementation[oth$fr == .tr_none])
  req_im <- .tr_impl(rq$implementation)
  both <- intersect(paste(fun$file, fun$fn), paste(req_im$file, req_im$fn))
  expect(!length(both), paste("Both a requirement's and \"none\":", paste(both, collapse = " ")))
})

test_that("the implementation column: entries in form, functions in their files, their help", {
  skip_on_cran()
  map <- .tr_read("traceability_matrix.csv")
  im <- .tr_impl(map$implementation)
  expect(all(im$ok), paste("Entries not in the form \"R/a.R: f() / man/f.Rd\":",
                           paste(unique(im$entry[!im$ok]), collapse = " | ")))
  im <- unique(im[im$ok, c("file", "fn", "help")])
  ns <- asNamespace("tflspec")
  r <- startsWith(im$file, "R/") & !is.na(im$fn)
  miss <- im$fn[r][!vapply(im$fn[r], exists, logical(1), envir = ns, inherits = FALSE)]
  expect(!length(miss), paste("Functions not in tflspec:", paste(unique(miss), collapse = " ")))
  # an exported function's help page is named (not the dot ones tflplanner uses)
  ex <- grep("^[^.]", getNamespaceExports("tflspec"), value = TRUE)
  no_rd <- unique(im$fn[r & im$fn %in% ex & is.na(im$help)])
  expect(!length(no_rd), paste("Exported functions with no help page named:",
                               paste(no_rd, collapse = " ")))
  # (in the source tree) each function is defined in its file, each file and
  # help page is there, and a help page is the function's
  root <- .tr_root()
  skip_if(is.na(root), "not in the source tree")
  paths <- unique(c(im$file, unlist(strsplit(sub("^ / ", "", stats::na.omit(im$help)), " / ",
                                             fixed = TRUE))))
  there <- file.exists(file.path(root, paths))
  expect(all(there), paste("Not there:", paste(paths[!there], collapse = " ")))
  fn <- im[!is.na(im$fn) & grepl("[.]R$", im$file) & file.exists(file.path(root, im$file)), ]
  defined <- vapply(seq_len(nrow(fn)), function(i) {
    src <- readLines(file.path(root, fn$file[i]), encoding = "UTF-8", warn = FALSE)
    any(grepl(paste0("^", gsub(".", "\\.", fn$fn[i], fixed = TRUE), "\\s*<-\\s*function\\b"),
              src, perl = TRUE))
  }, logical(1))
  expect(all(defined), paste("Functions not defined in the file named:",
                             paste(fn$file[!defined], fn$fn[!defined], sep = ": ", collapse = " ")))
  rd <- fn[!is.na(fn$help) & grepl("man/", fn$help, fixed = TRUE), ]
  alias <- vapply(seq_len(nrow(rd)), function(i) {
    p <- file.path(root, sub("^.*(man/[^ ]+[.]Rd).*$", "\\1", rd$help[i]))
    any(grepl(paste0("\\alias{", rd$fn[i], "}"), readLines(p, warn = FALSE), fixed = TRUE))
  }, logical(1))
  expect(all(alias), paste("Help pages that are not the function's:",
                           paste(rd$fn[!alias], rd$help[!alias], collapse = " ")))
})

test_that("no new gap: an implemented requirement has a test or a deviation with its risk", {
  skip_on_cran()
  fr <- .tr_read("requirements.csv")
  map <- .tr_read("traceability_matrix.csv")
  dev <- .tr_read("deviations.csv")
  expect_named(dev, c("ids", "item", "risk", "risk_basis", "reason", "action"))
  active <- fr$id[fr$status == "active"]
  tested <- unlist(strsplit(map$fr[!is.na(map$test)], " ", fixed = TRUE))
  assessed <- unlist(strsplit(dev$ids[!is.na(dev$risk)], " ", fixed = TRUE))
  miss <- setdiff(active, c(tested, assessed))
  expect(!length(miss), paste0(
    "Implemented requirements with no test and no deviation; link a test in ",
    "traceability_matrix.csv or add a deviations.csv row with its risk:\n",
    paste(miss, collapse = " ")))
  devs <- unlist(strsplit(dev$ids, " ", fixed = TRUE))
  expect(all(devs %in% active), paste("Deviations for requirements that are not implemented:",
                                      paste(setdiff(devs, active), collapse = " ")))
  stale <- intersect(devs, tested)
  expect(!length(stale), paste("These deviations have a test now; take them off deviations.csv:",
                               paste(stale, collapse = " ")))
})

test_that("no new gap: the fully traced files' functions, and \"none\" only from traced code", {
  skip_on_cran()
  map <- .tr_read("traceability_matrix.csv")
  root <- .tr_root()
  skip_if(is.na(root), "not in the source tree")
  defs <- .tr_defs(root)
  ex <- getNamespaceExports("tflspec")
  req_im <- .tr_impl(map$implementation[map$fr != .tr_none])
  named <- unique(paste(req_im$file, req_im$fn))
  fun <- .tr_impl(map$implementation[map$fr == .tr_none])
  none <- paste(fun$file, fun$fn)
  # every function of a fully traced file is a requirement's or "none"
  full <- defs[defs$file %in% .tr_full & !defs$fn %in% ex, ]
  new <- setdiff(paste(full$file, full$fn), c(named, none))
  expect(!length(new), paste0(
    "Functions of fully traced files that traceability_matrix.csv does not list; name them in ",
    "their requirement's row, or add a row with fr \"", .tr_none, "\":\n",
    paste(new, collapse = "\n")))
  expect(all(fun$file %in% .tr_full), "A \"none\" row is for a function of a fully traced file.")
  gone <- setdiff(none, paste(defs$file, defs$fn))
  expect(!length(gone), paste("Rows for functions that are gone:", paste(gone, collapse = " ")))
  # a "none" function is called only by named or "none" functions
  wrong <- unlist(lapply(fun$fn, function(fn) {
    by <- setdiff(.tr_callers(defs, fn), c(named, none))
    if (length(by)) paste0(fn, " <- ", paste(by, collapse = ", "))
  }))
  expect(!length(wrong), paste0(
    "\"none\" functions called by code no requirement names (trace that code, or give the ",
    "function its own requirement):\n", paste(wrong, collapse = "\n")))
})

test_that("no new gap: an exported function of a traced file is traced or listed", {
  skip_on_cran()
  map <- .tr_read("traceability_matrix.csv")
  later <- .tr_read("exports_not_traced.csv")
  expect_named(later, c("file", "function"))
  root <- .tr_root()
  skip_if(is.na(root), "not in the source tree")
  defs <- .tr_defs(root)
  req_im <- .tr_impl(map$implementation[map$fr != .tr_none])
  named <- unique(paste(req_im$file, req_im$fn))
  files <- unique(req_im$file[startsWith(req_im$file, "R/")])
  exp <- defs[defs$file %in% files & defs$fn %in% getNamespaceExports("tflspec"), ]
  listed <- paste(later$file, later[["function"]])
  new <- setdiff(paste(exp$file, exp$fn), c(named, listed))
  expect(!length(new), paste0(
    "Exported functions of traced files in no requirement's row; name them in their ",
    "requirement's row, or list them in exports_not_traced.csv:\n", paste(new, collapse = "\n")))
  stale <- intersect(listed, named)
  expect(!length(stale), paste("Traced now; take them off exports_not_traced.csv:",
                               paste(stale, collapse = " ")))
  gone <- setdiff(listed, paste(defs$file, defs$fn))
  expect(!length(gone), paste("exports_not_traced.csv rows for functions that are gone:",
                              paste(gone, collapse = " ")))
})

test_that("the review has rtfreporter's columns", {
  expect_named(.tr_read("traceability_review.csv"),
               c("ft", "fr", "verdict", "evidence", "fr_covered"))
})

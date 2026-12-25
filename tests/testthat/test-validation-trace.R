# The traceability kit (inst/validation/, rtfreporter's form plus the column
# "implementation"): the functional spec's requirements (tfl_dev
# spec/tflspec/, IDs SR0001..; requirements.csv is tfl_dev
# spec/tools/spec_ids.py's output for the traced parts, spec/traced.txt), the
# tests that assert them and the code that does them.  The rules are in tfl_dev
# spec/tools/README.md.  Traced so far: the parts spec/traced.txt lists
# (chapters 1, 2, 4, 6, 7, 8, 9 and 10 whole, parts of 3 and 5).  Until tflspec's pre-CRAN release this is a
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
#
# The checks of the source (R/, man/, articles) need the source tree: in the
# quick-check (TFLSPEC_TRACE_SOURCE=true) a missing tree fails; elsewhere
# (R CMD check of the built package) they skip.

# The source tree: this checkout's, when the tests run in it
.tr_root <- function() {
  p <- test_path("..", "..")
  d <- file.path(p, "DESCRIPTION")
  if (file.exists(d) && identical(unname(read.dcf(d, "Package")[1L, 1L]), "tflspec") &&
      dir.exists(file.path(p, "R"))) {
    return(normalizePath(p, winslash = "/"))
  }
  NA_character_
}

.tr_need_root <- function() {
  root <- .tr_root()
  if (is.na(root)) {
    if (identical(Sys.getenv("TFLSPEC_TRACE_SOURCE"), "true")) {
      stop("TFLSPEC_TRACE_SOURCE=true but the tests do not run in tflspec's source tree")
    }
    skip("not in the source tree")
  }
  root
}

# The kit's files: the checkout's when in the source tree (one coherent
# checkout), else the installed package's
.tr_path <- function(f) {
  root <- .tr_root()
  if (!is.na(root)) return(file.path(root, "inst", "validation", f))
  system.file("validation", f, package = "tflspec")
}

.tr_read <- function(f) {
  utils::read.csv(.tr_path(f), colClasses = "character", na.strings = "", stringsAsFactors = FALSE,
                  check.names = FALSE, encoding = "UTF-8")
}

.tr_none <- "\u306a\u3057"  # "none"

# The files whose every function is a requirement's or "none"
.tr_full <- c("R/check_spec_define_codes.R", "R/check_spec_header_n.R", "R/check_spec_layout.R",
              "R/plan_repeats.R")

# Functions a requirement's statement names that are not tflspec's: other
# packages' (cards, ggsurvfit, rtfreporter) and base R's (print), page keys written as
# calls, the study helpers
.tr_other_fns <- c("add_risktable", "ard_pairwise", "ard_strata", "collect_ard", "keep_min_pct",
                   "options", "plan_digits", "print", "rtf_figures", "rtf_tables", "rtfplot", "save_ard",
                   "source",
                   # (rtfreporter's: normalize_ard, listing_col, plan_labels; ggplot2's: labs; base R's:
                   # is.na, nzchar, summary; tflplanner's: add_output, tfl_series_values_set; the
                   # helpers of the programs tflspec writes, inst/helpers and inst/fig: ard_risk_diff,
                   # set_levels, theme_tfl, tfl_num, tfl_setting; the series' own R: sample_dm_ard_rows)
                   "normalize_ard", "listing_col", "plan_labels", "labs", "is.na", "nzchar", "summary",
                   "add_output", "tfl_series_values_set", "ard_risk_diff", "set_levels", "theme_tfl", "tfl_num",
                   "tfl_setting", "sample_dm_ard_rows")

# A deviation whose requirement has a test that asserts only part of it
.tr_partial <- "^Partial test: "

# The test blocks of the given test files: test_that() or testthat::test_that()
# at the top level, with a literal title
.tr_test_names <- function(files) {
  is_tt <- function(f) {
    identical(f, as.name("test_that")) ||
      (is.call(f) && identical(f[[1L]], as.name("::")) && identical(f[[3L]], as.name("test_that")))
  }
  out <- lapply(file.path(test_path(), unique(files)), function(f) {
    ex <- parse(f, keep.source = FALSE, encoding = "UTF-8")
    nm <- unlist(lapply(ex, function(e) {
      if (is.call(e) && is_tt(e[[1L]]) && is.character(e[[2L]])) e[[2L]]
    }))
    if (length(nm)) data.frame(file = basename(f), test = nm, stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

# An implementation entry: a file, its function, its help pages and articles
.tr_entry <- "^((?:R|inst)/[^ :;]+)(?:: ([A-Za-z.][A-Za-z0-9._]*)\\(\\))?((?: / [^ ;]+)*)$"

.tr_impl <- function(x) {
  e <- trimws(unlist(strsplit(x[!is.na(x)], ";", fixed = TRUE)))
  e <- e[nzchar(e)]
  ok <- grepl(.tr_entry, e, perl = TRUE)
  fn <- ifelse(ok, sub(.tr_entry, "\\2", e, perl = TRUE), "")
  help <- ifelse(ok, sub(.tr_entry, "\\3", e, perl = TRUE), "")
  data.frame(entry = e, ok = ok, file = ifelse(ok, sub(.tr_entry, "\\1", e, perl = TRUE), NA),
             fn = ifelse(nzchar(fn), fn, NA), help = help, stringsAsFactors = FALSE)
}

# Each help reference of the entries, one row each: entry's file and function, path
.tr_helps <- function(im) {
  out <- lapply(seq_len(nrow(im)), function(i) {
    h <- trimws(strsplit(im$help[i], " / ", fixed = TRUE)[[1L]])
    h <- h[nzchar(h)]
    if (length(h)) data.frame(file = im$file[i], fn = im$fn[i], path = h, stringsAsFactors = FALSE)
  })
  do.call(rbind, c(list(data.frame(file = character(), fn = character(), path = character())), out))
}

# The package's R code by top-level expression: file, the function it defines
# (NA for other top-level code), and its text without comment lines; and the
# R files under inst/ (scripts and helpers the package runs or writes out)
.tr_code <- function(root) {
  one <- function(path, rel) {
    ex <- parse(path, keep.source = TRUE, encoding = "UTF-8")
    src <- attr(ex, "srcref")
    lapply(seq_along(ex), function(i) {
      e <- ex[[i]]
      txt <- as.character(src[[i]])
      txt <- paste(txt[!grepl("^\\s*#", txt)], collapse = "\n")
      def <- is.call(e) && (identical(e[[1L]], as.name("<-")) || identical(e[[1L]], as.name("="))) &&
        is.name(e[[2L]]) && is.call(e[[3L]]) && identical(e[[3L]][[1L]], as.name("function"))
      data.frame(file = rel, fn = if (def) as.character(e[[2L]]) else NA_character_, body = txt,
                 stringsAsFactors = FALSE)
    })
  }
  r <- list.files(file.path(root, "R"), "[.]R$")
  inst <- list.files(file.path(root, "inst"), "[.]R$", recursive = TRUE)
  do.call(rbind, c(unlist(lapply(r, function(b) one(file.path(root, "R", b), paste0("R/", b))),
                          recursive = FALSE),
                   unlist(lapply(inst, function(b) {
                     one(file.path(root, "inst", b), paste0("inst/", b))
                   }), recursive = FALSE)))
}

# Who calls a function: "file fn" for a function, "file <top level>" for other code
.tr_callers <- function(code, fn) {
  rx <- paste0("(?<![A-Za-z0-9._])", gsub(".", "\\.", fn, fixed = TRUE), "(?![A-Za-z0-9._])")
  hit <- grepl(rx, code$body, perl = TRUE) & !(code$fn %in% fn)
  unique(paste(code$file[hit], ifelse(is.na(code$fn[hit]), "<top level>", code$fn[hit])))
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

test_that("the requirements the package leaves out: each with its reason, none of them active in requirements.csv", {
  # (a row of the spec that no function of the package does, e.g. a tool of the development)
  lo <- .tr_read("requirements_left_out.csv")
  expect_named(lo, c("id", "reason"))
  expect_true(all(grepl("^SR[0-9]{4}$", lo$id)))
  expect_false(anyDuplicated(lo$id) > 0L)
  no_reason <- lo$id[is.na(lo$reason) | !nzchar(trimws(lo$reason))]
  expect(!length(no_reason), paste("Left-out requirements with no reason:", paste(no_reason, collapse = " ")))
  fr <- .tr_read("requirements.csv")
  both <- intersect(lo$id, fr$id)
  expect(!length(both), paste("On the left-out list and in requirements.csv:", paste(both, collapse = " ")))
})

test_that("the kit's CSV files are strict CSV, every record whole", {
  skip_on_cran()
  # (RFC 4180, as rtfreporter's test-validation-kit.R)
  field <- "(\"(?:[^\"]|\"\")*+\"|[^,\"]*+)"
  record <- paste0("^", field, "(?:,", field, ")*+$")
  for (f in c("requirements.csv", "requirements_left_out.csv", "traceability_matrix.csv", "deviations.csv",
              "exports_not_traced.csv", "traceability_review.csv")) {
    lines <- readLines(.tr_path(f), encoding = "UTF-8", warn = FALSE)
    expect_identical(which(!grepl(record, lines, perl = TRUE)), integer(0),
                     label = paste(f, "lines that are not strict CSV"))
    n <- utils::count.fields(.tr_path(f), sep = ",", quote = "\"")
    expect_true(all(n == n[1L]), label = paste(f, "has the same number of fields in every record"))
  }
})

test_that("the matrix: its tests are there, once, one ft each, to implemented requirements", {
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
  key <- paste(tst$file, tst$test, sep = "\r")
  have <- paste(tb$file, tb$test, sep = "\r")
  gone <- !key %in% have
  expect(!any(gone), paste0("traceability_matrix.csv names tests that are not there (renamed?):\n",
                            paste(tst$file[gone], tst$test[gone], sep = ": ", collapse = "\n")))
  twice <- intersect(key, have[duplicated(have)])
  expect(!length(twice), paste("Two test blocks of the same title in a file, one mapped:",
                               paste(sub("\r", ": ", twice, fixed = TRUE), collapse = "; ")))
  # the other rows: a requirement's or a function's, with no test
  oth <- map[is.na(map$test), ]
  expect_true(all(is.na(oth$file) & is.na(oth$ft) & !is.na(oth$implementation)))
  expect_true(all(oth$fr %in% c(active, .tr_none)))
  rq <- oth[oth$fr != .tr_none, ]
  expect_false(anyDuplicated(rq$fr) > 0L)
  expect(all(active %in% rq$fr), paste(
    "Implemented requirements with no row (its implementation) in traceability_matrix.csv:",
    paste(setdiff(active, rq$fr), collapse = " ")))
  # a requirement's row: at least one function, and one help page or article
  short <- rq$fr[!vapply(rq$implementation, function(x) {
    im <- .tr_impl(x)
    any(!is.na(im$fn)) && nrow(.tr_helps(im)) > 0L
  }, logical(1))]
  expect(!length(short), paste(
    "Requirements whose implementation names no function, or no help page or article:",
    paste(short, collapse = " ")))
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
  im <- unique(im[im$ok, ])
  # an R file's entry names its function; a help page belongs to a function
  bare <- im$entry[is.na(im$fn) & (grepl("[.]R$", im$file) | nzchar(im$help))]
  expect(!length(bare), paste("Entries with no function:", paste(bare, collapse = " | ")))
  hp <- .tr_helps(im)
  bad_path <- hp$path[!grepl("^(man/[^/ ]+[.]Rd|vignettes/articles/[^/ ]+[.]Rmd)$", hp$path)]
  expect(!length(bad_path), paste("Help that is not man/<topic>.Rd or vignettes/articles/<name>.Rmd:",
                                  paste(unique(bad_path), collapse = " ")))
  ns <- asNamespace("tflspec")
  r <- startsWith(im$file, "R/") & !is.na(im$fn)
  miss <- im$fn[r][!vapply(im$fn[r], exists, logical(1), envir = ns, inherits = FALSE)]
  expect(!length(miss), paste("Functions not in tflspec:", paste(unique(miss), collapse = " ")))
  # an exported function's help page is named (not the dot ones tflplanner uses)
  ex <- grep("^[^.]", getNamespaceExports("tflspec"), value = TRUE)
  no_rd <- unique(im$fn[r & im$fn %in% ex &
                          !vapply(im$help, function(h) grepl("man/", h, fixed = TRUE), logical(1))])
  expect(!length(no_rd), paste("Exported functions with no help page named:",
                               paste(no_rd, collapse = " ")))
  # (in the source tree) each function is defined in its file, each file
  # and help is there, and each help page is its function's
  root <- .tr_need_root()
  paths <- unique(c(im$file, hp$path))
  there <- file.exists(file.path(root, paths))
  expect(all(there), paste("Not there:", paste(paths[!there], collapse = " ")))
  code <- .tr_code(root)
  fn <- unique(im[!is.na(im$fn) & grepl("[.]R$", im$file), c("file", "fn")])
  defined <- paste(fn$file, fn$fn) %in% paste(code$file, code$fn)
  expect(all(defined), paste("Functions not defined in the file named:",
                             paste(fn$file[!defined], fn$fn[!defined], sep = ": ", collapse = " ")))
  rd <- hp[startsWith(hp$path, "man/") & file.exists(file.path(root, hp$path)), ]
  alias <- vapply(seq_len(nrow(rd)), function(i) {
    any(grepl(paste0("\\alias{", rd$fn[i], "}"), readLines(file.path(root, rd$path[i]), warn = FALSE),
              fixed = TRUE))
  }, logical(1))
  expect(all(alias), paste("Help pages that are not the function's:",
                           paste(rd$fn[!alias], rd$path[!alias], collapse = " ")))
})

test_that("the deviations: one whole record per requirement, each with its risk", {
  skip_on_cran()
  fr <- .tr_read("requirements.csv")
  dev <- .tr_read("deviations.csv")
  expect_named(dev, c("ids", "item", "risk", "risk_basis", "reason", "action"))
  blank <- function(x) is.na(x) | !nzchar(trimws(x))
  whole <- !blank(dev$ids) & !blank(dev$item) & dev$risk %in% c("low", "medium", "high") &
    !blank(dev$risk_basis) & !blank(dev$reason) & !blank(dev$action)
  expect(all(whole), paste("Deviation records not whole (risk low, medium or high; basis, reason",
                           "and action written):", paste(which(!whole), collapse = " ")))
  ids <- unlist(strsplit(dev$ids, " ", fixed = TRUE))
  expect(!anyDuplicated(ids), paste("Requirements in two deviation records:",
                                    paste(unique(ids[duplicated(ids)]), collapse = " ")))
  active <- fr$id[fr$status == "active"]
  expect(all(ids %in% active), paste("Deviations for requirements that are not implemented:",
                                     paste(setdiff(ids, active), collapse = " ")))
})

test_that("no new gap: an implemented requirement is tested, or a deviation with its risk", {
  skip_on_cran()
  fr <- .tr_read("requirements.csv")
  map <- .tr_read("traceability_matrix.csv")
  dev <- .tr_read("deviations.csv")
  active <- fr$id[fr$status == "active"]
  tested <- unique(unlist(strsplit(map$fr[!is.na(map$test)], " ", fixed = TRUE)))
  ids <- strsplit(dev$ids, " ", fixed = TRUE)
  devs <- unlist(ids)
  partial <- unlist(ids[grepl(.tr_partial, dev$reason)])
  # a requirement is covered when tested and none below it deviates (a
  # parent rolls up its children's deviations)
  below <- function(id) {
    kids <- fr$id[fr$parent %in% id]
    if (length(kids)) c(kids, below(kids)) else character()
  }
  rolls <- vapply(active, function(id) any(below(id) %in% devs), logical(1))
  covered <- active[active %in% tested & !rolls]
  miss <- setdiff(active, c(covered, devs))
  expect(!length(miss), paste0(
    "Implemented requirements not covered (no test, or a part below them deviates) and with no ",
    "deviation; link a test in traceability_matrix.csv or add a deviations.csv record:\n",
    paste(miss, collapse = " ")))
  stale <- setdiff(intersect(devs, covered), partial)
  expect(!length(stale), paste("These deviations are covered by tests now; take them off:",
                               paste(stale, collapse = " ")))
  lone <- setdiff(partial, tested)
  expect(!length(lone), paste("\"Partial test\" deviations with no test linked:",
                              paste(lone, collapse = " ")))
})

test_that("no new gap: the fully traced files' functions, and \"none\" only from traced code", {
  skip_on_cran()
  map <- .tr_read("traceability_matrix.csv")
  root <- .tr_need_root()
  code <- .tr_code(root)
  defs <- code[!is.na(code$fn) & startsWith(code$file, "R/"), ]
  ex <- getNamespaceExports("tflspec")
  req_im <- .tr_impl(map$implementation[map$fr != .tr_none])
  named <- unique(paste(req_im$file, req_im$fn))
  fun <- .tr_impl(map$implementation[map$fr == .tr_none])
  none <- paste(fun$file, fun$fn)
  # every function of a fully traced file is a requirement's, or "none" when internal
  full <- defs[defs$file %in% .tr_full, ]
  new <- setdiff(paste(full$file, full$fn), c(named, none))
  expect(!length(new), paste0(
    "Functions of fully traced files that traceability_matrix.csv does not list; name them in ",
    "their requirement's row, or (internal ones) add a row with fr \"", .tr_none, "\":\n",
    paste(new, collapse = "\n")))
  expect(all(fun$file %in% .tr_full), "A \"none\" row is for a function of a fully traced file.")
  expect(!any(fun$fn %in% ex), paste("Exported functions cannot be \"none\":",
                                     paste(fun$fn[fun$fn %in% ex], collapse = " ")))
  gone <- setdiff(none, paste(defs$file, defs$fn))
  expect(!length(gone), paste("Rows for functions that are gone:", paste(gone, collapse = " ")))
  # a "none" function is called only by named or "none" functions (any R
  # code of the package, top-level code and inst/ scripts included)
  wrong <- unlist(lapply(unique(fun$fn), function(fn) {
    by <- setdiff(.tr_callers(code, fn), c(named, none))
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
  ex <- getNamespaceExports("tflspec")
  listed <- paste(later$file, later[["function"]])
  expect(all(later[["function"]] %in% ex), paste(
    "exports_not_traced.csv lists functions that are not exported:",
    paste(listed[!later[["function"]] %in% ex], collapse = " ")))
  expect(!any(later$file %in% .tr_full), "A fully traced file has no untraced export.")
  root <- .tr_need_root()
  code <- .tr_code(root)
  defs <- code[!is.na(code$fn) & startsWith(code$file, "R/"), ]
  req_im <- .tr_impl(map$implementation[map$fr != .tr_none])
  named <- unique(paste(req_im$file, req_im$fn))
  files <- unique(req_im$file[startsWith(req_im$file, "R/")])
  exp <- defs[defs$file %in% files & defs$fn %in% ex, ]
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

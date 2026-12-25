# An ARD's fingerprint is the same on every platform (#954,
# R/fingerprint.R): no print(), UTF-8 bytes with \n line ends, the C
# locale's order, a function file's line ends as \n and its path with `/`.

fp_spec <- function(source = NULL, ...) {
  exact_spec(utils::modifyList(list(method = "categorical", dataset = "ADSL",
                                    population_id = "SAF", by = "ARM",
                                    variables = "AGEGR1 | SEX"), list(...)),
             source = source)
}

# a study folder with R/fns.R of these bytes
fp_study <- function(bytes) {
  d <- tempfile("fp")
  dir.create(file.path(d, "R"), recursive = TRUE)
  writeBin(charToRaw(bytes), file.path(d, "R", "fns.R"))
  d
}

test_that("the fingerprint of a small definition is pinned (the same on every OS)", {
  # (CI runs this on ubuntu, macOS and Windows: one value on all three)
  expect_identical(tfl_ard_spec_hash(fp_spec(), "T"), "de38167293f5e73af63bf5929a4ddc47")
  d <- fp_study("f <- function(x) {\n  x + 1\n}\n")
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  expect_identical(tfl_ard_spec_hash(fp_spec(source = "fns.R"), "T", dir = d), "9f5c36676754ae41b1130ff731c088e9")
})

test_that("a function file is the same in CRLF and LF, its path with \\ or /", {
  lf <- fp_study("f <- function(x) {\n  x + 1\n}\n")
  crlf <- fp_study("f <- function(x) {\r\n  x + 1\r\n}\r\n")
  on.exit(unlink(c(lf, crlf), recursive = TRUE), add = TRUE)
  sp <- fp_spec(source = "fns.R")
  h <- tfl_ard_spec_hash(sp, "T", dir = lf)
  expect_identical(tfl_ard_spec_hash(sp, "T", dir = crlf), h)
  # (the study key `source` written with a backslash: the same file)
  bs <- sp
  bs$study$value[bs$study$key == "source"] <- "R\\fns.R"
  expect_identical(tfl_ard_spec_hash(bs, "T", dir = lf), h)
  expect_identical(tfl_ard_spec_hash(bs, "T", dir = crlf), h)
  # the file's content still counts
  other <- fp_study("f <- function(x) {\n  x + 2\n}\n")
  on.exit(unlink(other, recursive = TRUE), add = TRUE)
  expect_false(identical(tfl_ard_spec_hash(sp, "T", dir = other), h))
  # (and a file not there)
  expect_false(identical(tfl_ard_spec_hash(sp, "T", dir = tempfile("none")), h))
})

test_that("the console width does not change the fingerprint", {
  # (vectors of several values, which print() wrapped at the width: a code
  # list of 12 codes, and three analyses)
  sp <- fp_spec(where = paste(rep("AGE > 18 & SEX == \"F\"", 12L), collapse = " | "))
  a <- sp$analyses[rep(1L, 3L), , drop = FALSE]
  a$analysis_id <- c("A1", "A2", "A3")
  sp$analyses <- a
  cl <- data.frame(output_id = "T", variable = "AGEGR1",
                   value = sprintf("Group %02d", 1:12), order = as.character(1:12),
                   stringsAsFactors = FALSE)
  old <- options(width = 40L)
  on.exit(options(old), add = TRUE)
  h40 <- tfl_ard_spec_hash(sp, "T", codelists = cl)
  options(width = 200L)
  expect_identical(tfl_ard_spec_hash(sp, "T", codelists = cl), h40)
})

test_that("odd inputs give a fingerprint, as before", {
  # (an output with no analysis)
  expect_type(tfl_ard_spec_hash(fp_spec(), "NONE"), "character")
  # (a `source` that names a folder: NA in the text, as md5sum() gave)
  d <- fp_study("f <- 1\n")
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  sp <- fp_spec(source = "fns.R")
  sp$study$value[sp$study$key == "source"] <- "R"
  expect_type(tfl_ard_spec_hash(sp, "T", dir = d), "character")
  # (NaN is not NA; a function has its kind only)
  expect_false(identical(.fp_lines(NaN), .fp_lines(NA_real_)))
  expect_identical(.fp_lines(list(f = function(x) x)), c("list 1", "\"f\": <closure>", "end"))
})

test_that("mixed-case analysis ids are in the C locale's order, whatever the row order", {
  two <- function(ids) {
    sp <- fp_spec()
    a <- sp$analyses[c(1L, 1L), , drop = FALSE]
    a$analysis_id <- ids
    a$variables <- c("AGEGR1", "SEX")[match(ids, c("a", "B"))]
    sp$analyses <- a
    sp
  }
  # ("B" before "a" in the C locale, after it in en_US)
  h <- tfl_ard_spec_hash(two(c("a", "B")), "T")
  # (the same two analyses, their rows the other way round)
  expect_identical(tfl_ard_spec_hash(two(c("B", "a")), "T"), h)
  old <- Sys.getlocale("LC_COLLATE")
  on.exit(Sys.setlocale("LC_COLLATE", old), add = TRUE)
  for (loc in c("C", "en_US.UTF-8", "English_United States.1252")) {
    if (nzchar(suppressWarnings(Sys.setlocale("LC_COLLATE", loc)))) {
      expect_identical(tfl_ard_spec_hash(two(c("a", "B")), "T"), h, label = loc)
    }
  }
})

test_that("the text is one line a value, its strings escaped", {
  expect_identical(.fp_lines(c("a", NA, "x\ty\n\"z\"\\")),
                   "chr 3 \"a\" NA \"x\\ty\\n\\\"z\\\"\\\\\"")
  expect_identical(.fp_lines(list(n = c(1, 0.1, NA), b = TRUE, i = 2L, z = NULL), "x"),
                   c("\"x\": list 4", "\"n\": num 3 1 0.1 NA", "\"b\": lgl 1 TRUE",
                     "\"i\": int 1 2", "\"z\": NULL", "end"))
  # (CRLF inside a value is \n; non-ASCII is its UTF-8 text)
  expect_identical(.fp_lines("a\r\nb"), .fp_lines("a\nb"))
  expect_identical(.fp_lines("\u5e74"), enc2utf8("chr 1 \"\u5e74\""))
  # values that print alike but differ give different fingerprints
  expect_false(identical(.fp_md5(.fp_lines(c("a b", "c"))), .fp_md5(.fp_lines(c("a", "b c")))))
  expect_false(identical(.fp_md5(.fp_lines("1")), .fp_md5(.fp_lines(1))))
  expect_false(identical(.fp_md5(.fp_lines("a\nb")), .fp_md5(.fp_lines(c("a", "b")))))
  # the md5 is of the UTF-8 bytes, lines joined by \n
  expect_identical(.fp_md5(c("a", "b")), "dd8c6a395b5dd36c56d23275028f526c")
})

test_that("the fingerprint of a definition with non-ASCII text is its UTF-8 bytes", {
  # (pinned: the same in every locale and on every OS; print() wrote
  # <U+5E74> in the C locale)
  sp <- fp_spec(where = "AGEGR1 == \"\u5e74\"")
  expect_identical(tfl_ard_spec_hash(sp, "T"), "98409632d9c0acbb38fa5bbe2c571ba0")
  # (the same text in the native encoding, where that can hold it)
  if (isTRUE(l10n_info()[["UTF-8"]])) {
    sp2 <- sp
    sp2$analyses$where <- enc2native(sp2$analyses$where)
    expect_identical(tfl_ard_spec_hash(sp2, "T"), "98409632d9c0acbb38fa5bbe2c571ba0")
  }
})

test_that("an md5 worked out in memory is the md5 of the file the bytes were written to", {
  # (a fingerprint made before is the same after)
  lines <- c("# a program", "x <- \"caf\u00e9\"", "", "y <- 1 # two\nlines", "z <- \"\u65e5\u672c\"")
  f <- withr::local_tempfile()
  b <- charToRaw(enc2utf8(paste(lines, collapse = "\n")))
  writeBin(b, f)
  expect_identical(.fp_bytes_md5(b), unname(tools::md5sum(f)))
  # (an R without md5sum(bytes =): the file route, the same md5)
  was <- .hash_memo$bytes
  on.exit(.hash_memo$bytes <- was, add = TRUE)
  .hash_memo$bytes <- FALSE
  expect_identical(.fp_bytes_md5(b), unname(tools::md5sum(f)))
})

test_that("the subjects with a record (ANY_RECORD), which tflspec adds, are no part of the fingerprint", {
  s <- fp_spec()
  h <- tfl_ard_spec_hash(s, "T")
  r <- s$analyses[1L, , drop = FALSE]
  r$analysis_id <- "ANY_RECORD"
  r$method <- "subjects"
  r$label <- "Subjects with a record"
  s2 <- s
  s2$analyses <- rbind(s$analyses, r)
  expect_identical(tfl_ard_spec_hash(s2, "T"), h)
})

test_that("`by` \"(none)\" and no `by` are one definition: read by tfl_ard_spec() or not yet, one fingerprint", {
  h <- tfl_ard_spec_hash(fp_spec(by = NA_character_), "T")
  # (as the app holds it, before tfl_ard_spec() has made it blank)
  sp <- fp_spec()
  sp$analyses$by <- "(none)"
  expect_identical(tfl_ard_spec_hash(sp, "T"), h)
  # what a run records (the program is made of the definition as read) is what
  # the definition not yet read gives: the report is not outdated after its run
  expect_identical(tfl_ard_spec_hash(tfl_ard_spec(unclass(sp)), "T"), tfl_ard_spec_hash(sp, "T"))
  # a real change of `by` still counts, from none and between two
  one <- sp
  one$analyses$by <- "ARM"
  two <- sp
  two$analyses$by <- "SEX"
  expect_length(unique(c(h, tfl_ard_spec_hash(one, "T"), tfl_ard_spec_hash(two, "T"))), 3L)
})

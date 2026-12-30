# The records of a toxicity grade shift table (t_lab_shift_grade): one record a
# subject and test, the highest grade in the direction asked for; the
# direction of a grade from the pair named, the sign or ANRIND.

grade_fn <- function() {
  e <- new.env()
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = e)
  e$lab_grade_shift
}

grade_data <- function(signed = FALSE) {
  d <- data.frame(
    USUBJID = c("S1", "S1", "S1", "S2", "S2", "S3", "S3"),
    PARAMCD = c("ALT", "ALT", "HGB", "ALT", "ALT", "ALT", "HGB"),
    ONTRTFL = "Y",
    ATOXGR = c(1, 3, 2, 2, 0, 0, 1),
    BTOXGR = c(0, 0, 1, 1, 1, NA, 0),
    ANRIND = c("HIGH", "HIGH", "LOW", "HIGH", "NORMAL", "NORMAL", "LOW"),
    BNRIND = c("NORMAL", "NORMAL", "LOW", "HIGH", "HIGH", NA, "NORMAL"),
    stringsAsFactors = FALSE)
  if (signed) {
    d$ATOXGR[d$ANRIND == "LOW"] <- -d$ATOXGR[d$ANRIND == "LOW"]
    d$BTOXGR[d$BNRIND %in% "LOW"] <- -d$BTOXGR[d$BNRIND %in% "LOW"]
  }
  d
}

test_that("SR1467, SR1493: lab_grade_shift(): one record a subject and test, the highest grade of the direction, Not High (Not Low) and 1 to 4 as levels", {
  f <- grade_fn()
  r <- f(grade_data(), "high", param = "ALT", keep = ONTRTFL == "Y")
  expect_equal(nrow(r), 3L)
  r <- r[order(r$USUBJID), ]
  expect_equal(as.character(r$ATOXGR_GP), c("3", "2", "Not High"))
  expect_equal(as.character(r$BTOXGR_GP), c("Not High", "1", NA))
  expect_equal(levels(r$ATOXGR_GP), c("Not High", "1", "2", "3", "4"))
  expect_equal(levels(r$BTOXGR_GP), c("Not High", "1", "2", "3", "4"))
  low <- f(grade_data(), "low", param = "HGB")
  expect_equal(as.character(low$ATOXGR_GP[order(low$USUBJID)]), c("2", "1"))
})

test_that("SR1490, SR1491: lab_grade_shift(): a dataset with a negative grade is read by the sign; a grade against its ANRIND stops", {
  f <- grade_fn()
  r <- f(grade_data(signed = TRUE), "low", param = "HGB")
  expect_equal(as.character(r$ATOXGR_GP[order(r$USUBJID)]), c("2", "1"))
  d <- grade_data(signed = TRUE)
  d$ANRIND[d$USUBJID == "S1" & d$PARAMCD == "HGB"] <- "HIGH"
  expect_error(f(d, "low", param = "HGB"), "1 record with a post-baseline grade.*contradict.*subject S1, parameter HGB")
})

test_that("SR1490, SR1491: lab_grade_shift(): without a negative grade, a grade above 0 with ANRIND NORMAL stops and says what to write", {
  f <- grade_fn()
  d <- grade_data()
  d$ANRIND[1L] <- "NORMAL"
  expect_error(f(d, "high", param = "ALT"), "1 record with a post-baseline grade.*cannot be told.*subject S1.*ATOXGRH and BTOXGRH")
})

test_that("SR1467, SR1490: lab_grade_shift(): the pair named (ATOXGRH, BTOXGRH) is used as it is, and a quote in a parameter is only a value", {
  f <- grade_fn()
  d <- grade_data()
  d$ATOXGRH <- c(1, 3, NA, 2, 0, 0, NA)
  d$BTOXGRH <- c(0, 0, NA, 1, 1, NA, NA)
  d$ANRIND[1L] <- "NORMAL"
  r <- f(d, "high", param = "ALT", grade = "ATOXGRH", base_grade = "BTOXGRH")
  expect_equal(as.character(r$ATOXGR_GP[order(r$USUBJID)]), c("3", "2", "Not High"))
  d$PARAMCD[d$PARAMCD == "ALT"] <- "A\"L'T"
  expect_equal(nrow(f(d, "high", param = "A\"L'T", grade = "ATOXGRH", base_grade = "BTOXGRH")), 3L)
  expect_error(f(d, "up"), "high or low")
})

test_that("SR1492: group_n_labels(): a group's label from its code list with its N, in the list's order; a code with no label is its own; no group of the ARD has no N", {
  e <- new.env()
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = e)
  f <- e$group_n_labels
  bign <- function(codes, n) {
    d <- data.frame(analysis_id = "BIGN", variable = "TRT01A", stat_name = "n", stringsAsFactors = FALSE)
    d <- d[rep(1L, length(codes)), ]
    d$variable_level <- as.list(codes)
    d$stat <- as.list(n)
    d
  }
  ard <- bign(c("A", "P", "Z"), c(80, 78, 5))
  # (the list's order, not the alphabet's; Z has no label: its code)
  expect_identical(unname(f(ard, "TRT01A", c(P = "Placebo", A = "Drug X"))), c("Placebo (N=78)", "Drug X (N=80)", "Z (N=5)"))
  expect_identical(names(f(ard, "TRT01A", c(P = "Placebo", A = "Drug X"))), c("P", "A", "Z"))
  # (no list: the codes; the program's cl_<variable>)
  expect_identical(unname(f(ard, "TRT01A")), c("A (N=80)", "P (N=78)", "Z (N=5)"))
  cl_trt01a <- c(A = "Drug X", P = "Placebo")
  expect_identical(unname(f(ard, "TRT01A")), c("Drug X (N=80)", "Placebo (N=78)", "Z (N=5)"))
  # (a label with %, quotes, braces or Japanese is only text)
  lab <- c(A = "Drug \"A\" 10%", P = "\u30d7\u30e9\u30bb\u30dc {x}")
  expect_identical(unname(f(ard, "TRT01A", lab))[1:2], c("Drug \"A\" 10% (N=80)", "\u30d7\u30e9\u30bb\u30dc {x} (N=78)"))
  # (a table's ARD has them set aside)
  kept <- ard
  attr(kept, "tfl_bign") <- ard
  kept <- kept[0L, ]
  attr(kept, "tfl_bign") <- ard
  expect_identical(unname(f(kept, "TRT01A", c(P = "Placebo", A = "Drug X")))[1:2], c("Placebo (N=78)", "Drug X (N=80)"))
  expect_error(f(ard, "ARM"), "no BIGN rows of `ARM`")
})

lsg_study <- function(d, arms = NULL, drop_arm_of = NULL) {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("rtfreporter")
  adsl <- tflspec::adsl
  adlb <- tflspec::adlb
  if (!is.null(arms)) {
    old <- unique(as.character(adsl$TRT01A))
    stopifnot(length(old) == length(arms))
    adsl$TRT01A <- arms[match(as.character(adsl$TRT01A), old)]
    adlb$TRT01A <- arms[match(as.character(adlb$TRT01A), old)]
  }
  if (!is.null(drop_arm_of)) {
    gone <- adlb$PARAMCD == drop_arm_of$param & adlb$TRT01A == drop_arm_of$arm
    adlb <- adlb[!gone, , drop = FALSE]
  }
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adlb")) {
    haven::write_xpt(tflspec:::.ai_chr(get(x)), file.path(d, "adam", paste0(x, ".xpt")))
  }
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "T3-1"))
  copy_series_templates(d, series = "tflspec_v1")
  dir.create(file.path(d, "spec", "outputs"), showWarnings = FALSE)
  d
}

lsg_run <- function(d, tpl, id = "G-1", extra = NULL) {
  f <- file.path(d, "spec", "outputs", paste0(id, ".yml"))
  writeLines(c(paste0("id: ", id), "kind: table", "label: A report", "tokens:", "  DATACUT: 30JUN2026", extra, "template:", tpl), f)
  st <- tfl_read_study_spec(d)
  ard <- suppressWarnings(suppressMessages(tfl_build_ard(st, dir = d, output_id = id, save = FALSE)))
  rtf <- suppressWarnings(suppressMessages(tfl_run_output(id, dir = d)))
  list(ard = as.data.frame(ard), text = paste(readLines(rtf, warn = FALSE), collapse = "\n"))
}

.lsg_groups <- function(ard) {
  g <- unlist(lapply(ard[grepl("^group[0-9]+_level$", names(ard))],
                     function(col) vapply(col, function(v) if (length(v)) as.character(v[[1L]]) else NA_character_, "")), use.names = FALSE)
  unique(g[!is.na(g)])
}

lsg_tpl <- c("  name: tflspec_v1/t_lab_shift_grade", "  param: [ALT]", "  direction: high")

test_that("SR1466, SR1492, SR1493, SR1494: a block a group with its N, Not High and 1 to 4, a Total row and column; the ARD keeps the codes", {
  d <- withr::local_tempdir()
  lsg_study(d)
  r <- lsg_run(d, lsg_tpl)
  # (its own template: no parent but the page and the style)
  y <- yaml::read_yaml(file.path(tfl_series_dir("tflspec_v1"), "templates", "t_lab_shift_grade.yml"))
  expect_false("t_shift" %in% unlist(y$extends))
  expect_false(any(grepl("(N=", .lsg_groups(r$ard), fixed = TRUE)))
  expect_equal(lengths(regmatches(r$text, gregexpr("(N=", r$text, fixed = TRUE))), 2L)
  expect_match(r$text, "Highest post-baseline grade [a]", fixed = TRUE)
  expect_match(r$text, "Percentages are based on the subjects of the group with a post-baseline record for the test.", fixed = TRUE)
  expect_false(grepl("Missing: no grade", r$text, fixed = TRUE))
  # (Not High: its column heading, a row a group (the sample has two), the note)
  expect_equal(lengths(regmatches(r$text, gregexpr("Not High", r$text, fixed = TRUE))), 2L + 2L)
})

lsg_list <- c("codelists:", "  TRT01A:",
              "    - {value: HIGH, label: 'Drug \"A\" 20%'}",
              "    - {value: PBO, label: \"\u30d7\u30e9\u30bb\u30dc {x}\"}",
              "    - {value: LOW}")

test_that("SR1492: coded groups: the report's code list over the study's, its order, a group with no label shows its code, %, quotes and Japanese; the N by code; a group with no record of a test has no block; a block is not cut at a page end", {
  d <- withr::local_tempdir()
  codes <- c("PBO", "HIGH", "LOW")
  lsg_study(d, arms = codes, drop_arm_of = list(param = "HGB", arm = "PBO"))
  # (the study's list: PBO named another way, the report's own list goes over it)
  writeLines(c("codelists:", "  TRT01A:", "    - {value: PBO, label: Study placebo}"),
             file.path(d, "spec", "defaults.yml"))
  r <- lsg_run(d, c("  name: tflspec_v1/t_lab_shift_grade", "  param: [ALT, HGB]", "  direction: low", "  max_rows: 20"),
               extra = lsg_list)
  # (the data and the ARD keep the codes)
  expect_setequal(intersect(.lsg_groups(r$ard), codes), codes)
  pos <- function(x) regexpr(x, r$text, fixed = TRUE)[[1L]]
  hi <- "Drug \"A\" 20% (N="
  # (the Japanese label as RTF writes it: the code point of its first character, \u12503)
  pb <- "\\u12503"
  lo <- "LOW (N="
  expect_true(all(c(pos(hi), pos(pb), pos(lo)) > 0L))
  expect_false(grepl("Study placebo", r$text, fixed = TRUE))
  # (the list's order: HIGH, PBO, then the code it has no label for)
  expect_lt(pos(hi), pos(pb))
  expect_lt(pos(pb), pos(lo))
  # (a page ends between blocks: each page has as many group headings as Total rows less the Total column's heading)
  pages <- strsplit(r$text, "\\sbkpage", fixed = TRUE)[[1L]]
  pages <- pages[grepl("(N=", pages, fixed = TRUE)]
  expect_gt(length(pages), 1L)
  for (p in pages) {
    heads <- lengths(regmatches(p, gregexpr("(N=", p, fixed = TRUE)))
    totals <- lengths(regmatches(p, gregexpr("Total", p, fixed = TRUE)))
    expect_equal(totals, heads + 1L)
  }
  # (every group of the list has its block, a group with no subject of the set or no record of the test too: N 0 or all-zero rows)
  expect_equal(lengths(regmatches(r$text, gregexpr("(N=", r$text, fixed = TRUE))), 6L)
  expect_match(r$text, "(N=0)", fixed = TRUE)
})

test_that("SR1546 SR1548: the study's list of tests orders and names the pages; a listed test the report does not ask for, or with no record, has no page", {
  d <- withr::local_tempdir()
  lsg_study(d)
  writeLines(c("codelists:", "  PARAMCD:", "    - {value: AST, label: Study Ast}", "    - {value: HGB, label: Study Hgb}",
               "    - {value: ZZZ, label: Study Nothing}", "    - {value: ALT, label: Study Alt}"),
             file.path(d, "spec", "defaults.yml"))
  r <- lsg_run(d, c("  name: tflspec_v1/t_lab_shift_grade", "  param: [ALT, AST]", "  direction: high"))
  pos <- function(x) regexpr(x, r$text, fixed = TRUE)[[1L]]
  expect_gt(pos("Study Ast"), 0L)
  expect_lt(pos("Study Ast"), pos("Study Alt"))
  expect_false(grepl("Study Hgb|Study Nothing|ZZZ", r$text))
})

# The shift of the laboratory reference range category (t_lab_shift, spec
# 3-34-3-8, 3-34-5): the tests and the records are the report's; a subject with
# two or more records for a test stops the table.

test_that("SR1468: one_record_each(): the data as it is with one record a subject and test; else an error with the count, the first subject and test, and what to write", {
  e <- new.env()
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = e)
  f <- e$one_record_each
  d <- data.frame(USUBJID = c("S1", "S1", "S2", "S2"), PARAMCD = c("ALT", "HGB", "ALT", "ALT"), ANRIND = "NORMAL")
  expect_identical(f(d[1:3, ]), d[1:3, ])
  expect_error(f(d), "^1 subject has more than one record for a test\\. The first: subject S2, test ALT\\..*narrow `where`")
  d2 <- rbind(d, data.frame(USUBJID = c("S3", "S3"), PARAMCD = "HGB", ANRIND = "LOW"))
  expect_error(f(d2), "^2 subjects have more than one record for a test\\. The first: subject S2, test ALT\\.")
})

lsl_run <- function(d, where = "  where: AVISIT == \"WORST POST-BASELINE\"", edit = identity, extra = NULL, param = "[ALT]") {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("rtfreporter")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  adlb <- edit(tflspec::adlb)
  for (x in c("adsl", "adlb")) {
    haven::write_xpt(tflspec:::.ai_chr(get(x)), file.path(d, "adam", paste0(x, ".xpt")))
  }
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "T3-2"))
  copy_series_templates(d, series = "tflspec_v1")
  dir.create(file.path(d, "spec", "outputs"), showWarnings = FALSE)
  writeLines(c("id: S-1", "kind: table", "label: A report", "tokens:", "  DATACUT: 30JUN2026", extra, "template:",
               "  name: tflspec_v1/t_lab_shift", paste0("  param: ", param), where),
             file.path(d, "spec", "outputs", "S-1.yml"))
  rtf <- suppressWarnings(suppressMessages(tfl_run_output("S-1", dir = d)))
  paste(readLines(rtf, warn = FALSE), collapse = "\n")
}

# the place of a cell's text in the RTF (the first), -1 for none
lsl_pos <- function(txt, w) regexpr(paste0(w, "\\cell"), txt, fixed = TRUE)[[1L]]

test_that("SR1459: t_lab_shift: LOW, NORMAL and HIGH always, in this order, also with nobody in LOW (ALT has no LOW subject here)", {
  d <- withr::local_tempdir()
  txt <- lsl_run(d)
  expect_true(all(c(lsl_pos(txt, "LOW"), lsl_pos(txt, "NORMAL"), lsl_pos(txt, "HIGH")) > 0L))
  expect_lt(lsl_pos(txt, "LOW"), lsl_pos(txt, "NORMAL"))
  expect_lt(lsl_pos(txt, "NORMAL"), lsl_pos(txt, "HIGH"))
})

test_that("SR1459: t_lab_shift: the code list for BNRIND and ANRIND decides alone: its labels and order; a list of L, N, H gives no LOW, NORMAL, HIGH columns", {
  d <- withr::local_tempdir()
  lists <- c("codelists:", "  BNRIND:", "    - {value: HIGH, label: Above}", "    - {value: NORMAL, label: Within}",
             "  ANRIND:", "    - {value: HIGH, label: Above}", "    - {value: NORMAL, label: Within}")
  txt <- lsl_run(d, extra = lists)
  expect_lt(lsl_pos(txt, "Above"), lsl_pos(txt, "Within"))
  # (the list has no LOW: no LOW column, nobody has one)
  expect_equal(lsl_pos(txt, "LOW"), -1L)
  # (a study that codes the categories L, N, H: its list's, labelled, and no empty LOW, NORMAL, HIGH behind)
  d2 <- withr::local_tempdir()
  code <- function(a) {
    for (v in c("ANRIND", "BNRIND")) a[[v]] <- unname(c(LOW = "L", NORMAL = "N", HIGH = "H")[a[[v]]])
    a
  }
  one <- c("    - {value: L, label: Below}", "    - {value: N, label: Within}", "    - {value: H, label: Above}")
  txt2 <- lsl_run(d2, edit = code, extra = c("codelists:", "  BNRIND:", one, "  ANRIND:", one))
  expect_false(any(grepl("NORMAL", txt2, fixed = TRUE)))
  expect_lt(lsl_pos(txt2, "Below"), lsl_pos(txt2, "Within"))
  expect_lt(lsl_pos(txt2, "Within"), lsl_pos(txt2, "Above"))
})

test_that("SR1459: t_lab_shift: a value outside the three is a column of its own after them; with a code list that lacks it, an error", {
  d <- withr::local_tempdir()
  edit <- function(a) {
    i <- which(a$PARAMCD == "ALT" & a$AVISIT == "WORST POST-BASELINE" & a$ANRIND == "NORMAL")[1:3]
    a$ANRIND[i] <- "LOW LOW"
    a
  }
  txt <- lsl_run(d, edit = edit)
  expect_gt(lsl_pos(txt, "LOW LOW"), lsl_pos(txt, "HIGH"))
  d2 <- withr::local_tempdir()
  expect_error(lsl_run(d2, edit = edit, extra = c("codelists:", "  ANRIND:", "    - {value: LOW}", "    - {value: NORMAL}", "    - {value: HIGH}")),
               "ANRIND has values its code list does not")
})

test_that("SR1459: t_lab_shift: a subject with no baseline category is in the Missing row", {
  d <- withr::local_tempdir()
  edit <- function(a) {
    i <- which(a$PARAMCD == "ALT" & a$AVISIT == "WORST POST-BASELINE")[1:4]
    a$BNRIND[i] <- NA
    a
  }
  txt <- lsl_run(d, edit = edit)
  expect_gt(lsl_pos(txt, "Missing"), 0L)
})

test_that("SR1468: t_lab_shift with two or more records for a subject and test stops and says to narrow where", {
  d <- withr::local_tempdir()
  expect_error(lsl_run(d, where = "  where: ~"), "more than one record for a test.*narrow `where`")
})

test_that("SR1459: t_lab_shift: the percentages divide by the group's subjects with a post-baseline record for the test (as t_lab_shift_grade); a group nobody was tested in keeps 0 and shows no percent", {
  wst <- function(a, p, g) a[a$PARAMCD == p & a$AVISIT == "WORST POST-BASELINE" & a$TRT01A == g, ]
  ctl <- function(a, p) wst(a, p, "Control")
  # five subjects of Control have no ALT record: the group's N stays, the tested are fewer
  gone <- ctl(tflspec::adlb, "ALT")$USUBJID[1:5]
  edit <- function(a) a[!(a$PARAMCD == "ALT" & a$USUBJID %in% gone), ]
  sp <- ctl(edit(tflspec::adlb), "ALT")
  n_all <- length(unique(tflspec::adsl$USUBJID[tflspec::adsl$TRT01A == "Control" & tflspec::adsl$SAFFL == "Y"]))
  n_nn <- sum(sp$BNRIND == "NORMAL" & sp$ANRIND == "NORMAL")
  cell <- function(n, den) sprintf("%d (%.1f)", n, 100 * n / den)
  expect_lt(nrow(sp), n_all)
  txt <- gsub("\\u160?", " ", lsl_run(withr::local_tempdir(), edit = edit), fixed = TRUE)
  expect_true(grepl(cell(n_nn, nrow(sp)), txt, fixed = TRUE))
  expect_false(grepl(cell(n_nn, n_all), txt, fixed = TRUE))
  # two tests, HGB with nobody tested in Drug X: its cells stay 0, with no percent of 0
  drop <- function(a) a[!(a$PARAMCD == "HGB" & a$TRT01A == "Drug X"), ]
  txt2 <- gsub("\\u160?", " ", lsl_run(withr::local_tempdir(), edit = drop, param = "[ALT, HGB]"), fixed = TRUE)
  expect_false(grepl("NaN|Inf|NA\\b", txt2))
  hg <- wst(drop(tflspec::adlb), "HGB", "Control")
  expect_true(grepl(cell(sum(hg$BNRIND == "NORMAL" & hg$ANRIND == "NORMAL"), nrow(hg)), txt2, fixed = TRUE))
})

test_that("SR1319, #1326: t_lab_shift by two variables: the table builds, a header line each, the cells and the Total by plain R", {
  d <- withr::local_tempdir()
  txt <- lsl_run(d, where = c("  where: AVISIT == \"WORST POST-BASELINE\"", "  by: [TRT01A, SEX]", "  total: true"))
  txt <- gsub("\\u160?", " ", txt, fixed = TRUE)
  lb <- tflspec::adlb[tflspec::adlb$PARAMCD == "ALT" & tflspec::adlb$AVISIT == "WORST POST-BASELINE", ]
  lb <- merge(as.data.frame(lb)[c("USUBJID", "BNRIND", "ANRIND")],
              as.data.frame(tflspec::adsl)[c("USUBJID", "TRT01A", "SEX")])
  cell <- function(x) {
    n <- sum(x$BNRIND == "NORMAL" & x$ANRIND == "HIGH")
    sprintf("%d (%.1f)", n, 100 * n / nrow(x))
  }
  # the body's rows as their cells; the NORMAL (baseline) row, whose HIGH is the third of each column's three
  rows <- lapply(strsplit(txt, "\\row", fixed = TRUE)[[1L]], function(r)
    regmatches(r, gregexpr("(?<=li0\\\\ri0 )[^\\\\{}]*(?=\\\\cell)", r, perl = TRUE))[[1L]])
  got <- trimws(Filter(function(r) identical(r[1L], "NORMAL"), rows)[[1L]][-1L])
  arms <- expand.grid(sex = c("F", "M"), arm = c("Drug X", "Control"), stringsAsFactors = FALSE)
  want <- vapply(seq_len(nrow(arms)), function(i) cell(lb[lb$TRT01A == arms$arm[i] & lb$SEX == arms$sex[i], ]), "")
  expect_identical(got[c(3, 6, 9, 12)], want)
  expect_identical(got[15], cell(lb))
  # the header: each group with its N once, then its two values of the second variable
  head <- gsub("[^A-Za-z0-9()=]", "", substr(txt, 1L, lsl_pos(txt, "Baseline")))
  expect_match(head, "DrugX(N=80)cellqcli0ri0Control(N=78)", fixed = TRUE)
  expect_match(head, "Fcellqcli0ri0Mcellqcli0ri0Fcellqcli0ri0Mcell", fixed = TRUE)
})

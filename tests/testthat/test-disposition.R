# The disposition of the subjects (t_disposition, spec 3-34-3-9, SR1460): the
# treatment and the study status, the reasons under Discontinued.

dsp_run <- function(d, edit = identity, extra = NULL, study_lists = NULL, report_lists = NULL) {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("rtfreporter")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  adsl <- edit(tflspec::adsl)
  haven::write_xpt(tflspec:::.ai_chr(adsl), file.path(d, "adam", "adsl.xpt"))
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "T3-3"))
  if (length(study_lists)) cat(c("codelists:", study_lists), file = file.path(d, "spec", "defaults.yml"), sep = "\n", append = TRUE)
  copy_series_templates(d, series = "tflspec_v1")
  dir.create(file.path(d, "spec", "outputs"), showWarnings = FALSE)
  writeLines(c("id: S-1", "kind: table", "label: Disposition", if (length(report_lists)) c("codelists:", report_lists), "template:",
               "  name: tflspec_v1/t_disposition", "  population: ENRL", extra),
             file.path(d, "spec", "outputs", "S-1.yml"))
  rtf <- suppressWarnings(suppressMessages(tfl_run_output("S-1", dir = d)))
  paste(readLines(rtf, warn = FALSE), collapse = "\n")
}

dsp_pos <- function(txt, w) regexpr(paste0(w, "\\cell"), txt, fixed = TRUE)[[1L]]

# the numbers (the n of "n (p)" cells) of the row with this label
dsp_row <- function(txt, label) {
  rows <- strsplit(gsub("\\\\u160\\?", " ", txt), "\\row", fixed = TRUE)[[1L]]
  r <- rows[grepl(paste0(label, "\\cell"), rows, fixed = TRUE)][1L]
  cells <- regmatches(r, gregexpr("li0\\\\ri0 [^\\\\]*\\\\cell", r))[[1L]]
  as.numeric(sub("^\\s*(\\d+).*", "\\1", sub("^li0\\\\ri0 ", "", sub("\\\\cell$", "", cells[-1L]))))
}

dsp_edit <- function(a) {
  # 20 of the ongoing are completed; 3 discontinued have no reason
  i <- which(a$EOSSTT == "ONGOING" & a$ENRLFL == "Y")[1:20]
  a$EOSSTT[i] <- "COMPLETED"
  a$DCSREAS[which(a$EOSSTT == "DISCONTINUED" & a$ENRLFL == "Y")[1:3]] <- NA
  a
}

test_that("SR1460: t_disposition: both blocks, the heading Disposition, the base footnote, the statuses in the order COMPLETED, ONGOING, DISCONTINUED and the others after them, the reasons under Discontinued", {
  txt <- dsp_run(withr::local_tempdir(), edit = dsp_edit)
  expect_true(all(c(dsp_pos(txt, "Study treatment, n (%)"), dsp_pos(txt, "Study status, n (%)")) > 0L))
  expect_gt(dsp_pos(txt, "Disposition"), 0L)
  expect_false(grepl("Characteristic", txt, fixed = TRUE))
  expect_true(grepl("Percentages are based on the number of subjects in the group (N).", txt, fixed = TRUE))
  # (the study block: COMPLETED, ONGOING, DISCONTINUED, then its reasons)
  st <- dsp_pos(txt, "Study status, n (%)")
  p <- vapply(c("COMPLETED", "ONGOING", "DISCONTINUED"), function(w) regexpr(paste0(w, "\\cell"), substring(txt, st), fixed = TRUE)[[1L]], 0L)
  expect_true(all(p > 0L))
  expect_true(!is.unsorted(p, strictly = TRUE))
  # (the treatment block: a status the order does not know, after the three)
  tr <- substring(txt, dsp_pos(txt, "Study treatment, n (%)"), st)
  expect_gt(regexpr("NOT STARTED\\cell", tr, fixed = TRUE)[[1L]], regexpr("DISCONTINUED\\cell", tr, fixed = TRUE)[[1L]])
  expect_gt(regexpr("DEATH\\cell", tr, fixed = TRUE)[[1L]], regexpr("DISCONTINUED\\cell", tr, fixed = TRUE)[[1L]])
})

test_that("SR1460: t_disposition: a subject still taking part is not a missing reason; a reason nobody has gets no row", {
  txt <- dsp_run(withr::local_tempdir(), edit = dsp_edit)
  st <- substring(txt, dsp_pos(txt, "Study status, n (%)"))
  # (3 discontinued subjects without a reason; the 47 ongoing and completed ones with none are no one's)
  expect_equal(sum(dsp_row(substring(st, dsp_pos(st, "DISCONTINUED")), "Missing")), 3)
  expect_false(grepl("WITHDRAWAL", txt, fixed = TRUE))
})

test_that("SR1460: t_disposition: the study's code list plans a reason nobody has, it stays with 0; a status list decides the order alone", {
  # (the report's list: order, labels and a reason nobody has, with 0)
  lists <- c("  DCSREAS:", "    - {value: WITHDRAWAL BY SUBJECT, label: Withdrawal by subject}", "    - {value: DEATH, label: Death}")
  txt <- dsp_run(withr::local_tempdir(), report_lists = lists)
  st <- substring(txt, dsp_pos(txt, "Study status, n (%)"))
  expect_equal(sum(dsp_row(st, "Withdrawal by subject")), 0)
  expect_lt(dsp_pos(st, "Withdrawal by subject"), dsp_pos(st, "Death"))
})

test_that("SR1460: t_disposition: the study's code list labels Discontinued and nothing else is written: the reasons stay under it", {
  lists <- c("  EOSSTT:", "    - {value: ONGOING, label: Ongoing}", "    - {value: DISCONTINUED, label: Discontinued}")
  noreason <- function(a) {
    a$DCSREAS[which(a$EOSSTT == "DISCONTINUED" & a$ENRLFL == "Y")[1:3]] <- NA
    a
  }
  txt <- dsp_run(withr::local_tempdir(), edit = noreason, study_lists = lists)
  st <- substring(txt, dsp_pos(txt, "Study status, n (%)"))
  # (the three without a reason are the Missing row of the reasons, under the label)
  expect_equal(sum(dsp_row(substring(st, dsp_pos(st, "Discontinued")), "Missing")), 3)
  expect_gt(dsp_pos(st, "Discontinued"), 0L)
  expect_gt(dsp_pos(st, "DEATH"), dsp_pos(st, "Discontinued"))
  expect_false(grepl("has no row", txt, fixed = TRUE))
})

test_that("SR1460: t_disposition: a study with one block writes the variables; the other block's nest and labels leave no trace", {
  txt <- dsp_run(withr::local_tempdir(), extra = "  categorical: [EOSSTT, DCSREAS]")
  expect_gt(dsp_pos(txt, "Study status, n (%)"), 0L)
  expect_false(grepl("Study treatment", txt, fixed = TRUE))
  expect_false(grepl("Reason for stopping", txt, fixed = TRUE))
  expect_gt(dsp_pos(txt, "DEATH"), dsp_pos(txt, "DISCONTINUED"))
})

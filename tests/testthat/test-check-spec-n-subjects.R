# tfl_check_spec(adam = ): an n of subjects that counts a subject more than
# once in a group (SR1212-SR1214).  A summary by arm, parameter and visit
# of laboratory data with a retest at a visit (fictional data).

nsub_study <- function(where = NA_character_, derive = NA_character_, then = NA_character_,
                       by = c("TRT01A", "PARAMCD", "AVISIT")) {
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  d <- file.path(withr::local_tempdir(.local_envir = parent.frame()), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  sl <- tflspec:::.ai_chr(tflspec::adsl)
  lb <- tflspec:::.ai_chr(tflspec::adlb)
  lb <- lb[lb$PARAMCD %in% "ALT", , drop = FALSE]
  lb$ANL01FL <- "Y"
  # one subject's retest at a visit: a second record of the visit, not flagged
  k <- which(lb$SAFFL %in% "Y" & lb$AVISIT %in% "CYCLE 2 DAY 1")[1L]
  rt <- lb[k, , drop = FALSE]
  rt$ANL01FL <- ""
  lb <- rbind(lb, rt)
  haven::write_xpt(sl, file.path(d, "adam", "adsl.xpt"))
  haven::write_xpt(lb, file.path(d, "adam", "adlb.xpt"))
  .test_study_init(d, adam = "adam", study_id = "NS-1")
  copy_series_templates(d, series = "tflspec_v1")
  dat <- list(id = "adlb_alt", from = "ADLB", population = "SAF")
  if (!is.na(where)) dat$where <- where
  if (!is.na(derive)) dat$derive <- derive
  if (!is.na(then)) dat$then <- then
  o <- tfl_set_report_set(spec_output("table", "T-LB", label = "ALT by visit",
    ard = list(analysis_data = list(dat),
               analyses = list(list(id = "VALUE", method = "continuous", data = "adlb_alt",
                                    by = by, variables = "AVAL"))),
    content = list(tfl_item("table_plan", list(cols = "TRT01A")))), "SAF")
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-LB.yml"))
  list(dir = d, adam = list(ADSL = sl, ADLB = lb), retest = rt)
}

nsub_rows <- function(s) {
  p <- tfl_check_spec(s$dir, "T-LB", adam = s$adam)
  p[grepl("n counts records", p$message, fixed = TRUE), , drop = FALSE]
}

test_that("SR1212 SR1213 a retest at a visit: the n of subjects counts records, a warning with what to check", {
  s <- nsub_study()
  w <- nsub_rows(s)
  expect_identical(nrow(w), 1L)
  expect_identical(c(w$output_id, w$part, w$item, w$level), c("T-LB", "ard", "analysis VALUE", "warning"))
  g <- s$adam$ADLB[s$adam$ADLB$TRT01A %in% s$retest$TRT01A & s$adam$ADLB$AVISIT %in% "CYCLE 2 DAY 1" &
                     s$adam$ADLB$SAFFL %in% "Y", , drop = FALSE]
  expect_match(w$message, "^n counts records, not subjects, in 1 of [0-9]+ groups: e[.]g[.] ")
  expect_match(w$message, sprintf(paste0(
    "TRT01A=%s, PARAMCD=ALT, AVISIT=CYCLE 2 DAY 1 has %d records of %d subjects ",
    "(subject: USUBJID; groups: TRT01A, PARAMCD, AVISIT). Check the subject variable, ",
    "the group variables, the data row's where, and duplicates in the data."),
    s$retest$TRT01A, nrow(g), nrow(g) - 1L), fixed = TRUE)
})

test_that("the data row's where keeps one record a visit: no warning", {
  expect_identical(nrow(nsub_rows(nsub_study(where = "ANL01FL == \"Y\""))), 0L)
})

test_that("SR1214 a then of more steps than a mutate(): nothing is said, also when the last one is a mutate()", {
  one <- "dplyr::distinct(USUBJID, PARAMCD, AVISIT, .keep_all = TRUE)"
  mut <- "dplyr::mutate(AVALC = as.character(AVAL))"
  expect_identical(nrow(nsub_rows(nsub_study(then = paste(one, "|>", mut)))), 0L)
  # (the mutate() alone changes nobody's number of records)
  expect_identical(nrow(nsub_rows(nsub_study(then = mut))), 1L)
})

test_that("a group the data row's derive makes is looked at", {
  s <- nsub_study(where = "ANL01FL == \"Y\"", derive = "PERIOD = ifelse(AVISITN <= 0, \"BASE\", \"ON\")",
                  by = c("TRT01A", "PARAMCD", "PERIOD"))
  w <- nsub_rows(s)
  expect_identical(nrow(w), 1L)
  expect_match(w$message, "PERIOD=ON has [0-9]+ records of [0-9]+ subjects")
  expect_match(w$message, "groups: TRT01A, PARAMCD, PERIOD)", fixed = TRUE)
})

# The study helpers a figure reads an ARD with (#293): ard_value(),
# ard_stats(), ard_fingerprint() -- base R, as the generated programs call
# them, on a cards ARD as a table's ARD program saves it.

helper_env <- function() {
  e <- new.env()
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = e)
  e
}

km_ard <- function() {
  skip_if_not_installed("cardx")
  skip_if_not_installed("survival")
  d <- data.frame(time = c(5, 8, 12, 20, 25, 3, 9, 15, 30, 40),
                  status = c(1, 1, 0, 1, 0, 1, 0, 1, 1, 0),
                  ARM = rep(c("A", "B"), each = 5))
  fit <- survival::survfit(survival::Surv(time, status) ~ ARM, data = d)
  a <- cards::bind_ard(cardx::ard_survival_survfit(fit, probs = 0.5),
                       cardx::ard_survival_survfit(fit, times = c(0, 10, 20)),
                       .quiet = TRUE)
  a <- cards::apply_fmt_fun(a)
  dplyr::mutate(a, output_id = "T-1", analysis_id = "KM", .before = 1L)
}

test_that("ard_value() gives one statistic: its text, its value, or stops", {
  e <- helper_env()
  a <- km_ard()
  est <- unlist(a$stat[a$variable == "prob" & a$stat_name == "estimate" &
                         vapply(a$group1_level, as.character, "") == "A"])
  expect_identical(e$ard_value(a, "KM", "prob", "estimate", ARM = "A", level = 0.5),
                   unlist(a$stat_fmt[a$variable == "prob" & a$stat_name == "estimate" &
                                       vapply(a$group1_level, as.character, "") == "A"]))
  # with digits: the study's rounding, as a table cell "{estimate:.1f}"
  expect_identical(e$ard_value(a, "KM", "prob", "estimate", ARM = "A", level = 0.5, digits = 1),
                   sprintf("%.1f", rtfreporter::round_num(est, 1)))
  # no group: a row each, so not one
  expect_error(e$ard_value(a, "KM", "prob", "estimate", level = 0.5), "2 rows .* not one")
  expect_error(e$ard_value(a, "KM", "prob", "estimate", ARM = "C", level = 0.5), "0 rows")
  # a missing value: `na`
  a$stat[a$variable == "prob" & a$stat_name == "conf.high"] <- list(NA_real_)
  expect_identical(e$ard_value(a, "KM", "prob", "conf.high", ARM = "B", level = 0.5), "NE")
  expect_identical(e$ard_value(a, "KM", "prob", "conf.high", ARM = "B", level = 0.5, na = "-"), "-")
})

test_that("fmt_num() rounds by the study's rule, as a table cell does", {
  e <- helper_env()
  withr::local_options(rtfreporter.rounding = "sas")
  expect_identical(e$fmt_num(0.125, 2), "0.13")
  expect_identical(e$fmt_num(120.5, 0), "121")
  expect_identical(e$fmt_num(c(2.675, NA, -0.125), 2), c("2.68", "NE", "-0.13"))
  expect_identical(e$fmt_num(NA, 1, na = "-"), "-")
  expect_identical(e$fmt_num("1.25", 1), "1.3")
  withr::local_options(rtfreporter.rounding = "r")
  expect_identical(e$fmt_num(0.125, 2), "0.12")
  expect_identical(e$fmt_num(120.5, 0), "120")
  expect_identical(e$fmt_num(NA_real_, 2), "NE")
})

test_that("fmt_pvalue(): <0.001, else 3 decimals by the study's rounding", {
  e <- helper_env()
  withr::local_options(rtfreporter.rounding = "sas")
  expect_identical(e$fmt_pvalue(c(0.0004, 0.0125, 0.5, NA)),
                   c("<0.001", "0.013", "0.500", NA))
  expect_identical(e$fmt_pvalue(0.0125, na = "NE"), "0.013")
})

test_that("ard_stats() gives statistics as a data frame, a row per group and level", {
  e <- helper_env()
  a <- km_ard()
  nr <- e$ard_stats(a, "KM", "time", "n.risk", by = "ARM")
  expect_identical(names(nr), c("ARM", "time", "n.risk"))
  expect_identical(as.character(nr$ARM), rep(c("A", "B"), each = 3))
  expect_identical(nr$time, rep(c(0, 10, 20), 2))
  expect_identical(nr$n.risk[nr$time == 0], c(5, 5))
  two <- e$ard_stats(a, "KM", "time", c("estimate", "conf.low"))
  expect_identical(names(two), c("ARM", "time", "estimate", "conf.low"))
  expect_error(e$ard_stats(a, "KM", stats = "nope"), "no rows")
})

test_that("ard_stats() keeps the order of a factor's levels; levels that are numbers stay text", {
  e <- helper_env()
  d <- data.frame(ARM = factor(c("X", "X", "C", "C"), levels = c("X", "C")),
                  DAY = factor(c(10, 2, 10, 2), levels = c(2, 10)), AVAL = 1:4)
  a <- cards::ard_summary(d, by = c(ARM, DAY), variables = AVAL)
  a$analysis_id <- "A"
  s <- e$ard_stats(a, "A", "AVAL", "mean", by = c("ARM", "DAY"))
  expect_identical(levels(s$ARM), c("X", "C"))
  expect_setequal(as.numeric(s$DAY), c(2, 10))
})

test_that("ard_fingerprint() reads the report's record (output/ard/report/<id>.csv)", {
  e <- helper_env()
  withr::local_dir(withr::local_tempdir())
  expect_identical(e$ard_fingerprint("T-1"), "")
  dir.create("output/ard/report", recursive = TRUE)
  utils::write.csv(data.frame(output_id = "T-1", definition = "abc"),
                   "output/ard/report/T-1.csv", row.names = FALSE)
  utils::write.csv(data.frame(output_id = "T-2", definition = ""),
                   "output/ard/report/T-2.csv", row.names = FALSE)
  expect_identical(e$ard_fingerprint("T-1"), "abc")
  expect_identical(e$ard_fingerprint("T-2"), "")
  expect_identical(e$ard_fingerprint("T-3"), "")
})

test_that("read_ard() gives a report's own ARD file, or stops naming the ARD program", {
  e <- helper_env()
  withr::local_dir(withr::local_tempdir())
  # no file yet
  expect_error(e$read_ard("T-1"),
               "There is no ARD of T-1 (output/ard/report/T-1.rds): run programs/ard/T-1.R first.",
               fixed = TRUE)
  ard <- data.frame(output_id = "T-1", analysis_id = "A",
                    stat_name = c("n", "p"), stat = c(1, 0.5))
  dir.create("output/ard/report", recursive = TRUE)
  saveRDS(ard, "output/ard/report/T-1.rds")
  got <- e$read_ard("T-1")
  expect_identical(got, ard)
  # a file with no rows stops and says so: the ARD was made, no record meets the
  # report's analysis set and `where` (never "run it first"); a file never made
  # says which program to run (its name made from the id as tflplanner makes it)
  saveRDS(ard[0, ], "output/ard/report/T_3.rds")
  expect_error(e$read_ard("T 3"),
               "The ARD of T 3 has no rows: no record meets its analysis set and `where`.",
               fixed = TRUE)
  expect_error(e$read_ard("T 4"), "There is no ARD of T 4", fixed = TRUE)
  expect_error(e$read_ard("T 4"), "programs/ard/T_4.R first", fixed = TRUE)
  expect_error(e$read_ard(c("T-1", "T-2")), "one output id")
})

test_that("save_ard() writes the report's own file and record, collect_ard() the study's", {
  e <- helper_env()
  withr::local_dir(withr::local_tempdir())
  a1 <- data.frame(output_id = "T-1", analysis_id = "A", stat_name = "n", stat = 1)
  a2 <- data.frame(output_id = "T-2", analysis_id = "B", stat_name = c("n", "p"), stat = c(2, 0.5))
  a0 <- data.frame(output_id = "T-0", analysis_id = "C", stat_name = "n", stat = 3)
  utils::capture.output({
    e$save_ard(a2, "T-2", definition = "d2")
    e$save_ard(a1, "T-1", definition = "d1")
    e$save_ard(a0, "T-0", definition = "d0")
  })
  expect_identical(sort(list.files("output/ard/report")),
                   c("T-0.csv", "T-0.rds", "T-1.csv", "T-1.rds", "T-2.csv", "T-2.rds"))
  # no shared file is written by a report
  expect_false(file.exists("output/ard/ard.rds"))
  expect_false(file.exists("output/ard/ard_status.csv"))
  expect_identical(readRDS("output/ard/report/T-2.rds"), a2)
  expect_identical(e$ard_fingerprint("T-2"), "d2")
  rec <- utils::read.csv("output/ard/report/T-2.csv", colClasses = "character")
  expect_identical(rec$rows, "2")
  # a failed ARD program's record (the runner's): an error, no definition
  utils::write.csv(data.frame(output_id = "T-9", definition = "", built = "x", rows = "",
                              error = "failed"),
                   "output/ard/report/T-9.csv", row.names = FALSE)
  # the study ARD: `ids` first, in their order, then the other files
  out <- utils::capture.output(ard <- e$collect_ard(c("T-1", "T-2")))
  expect_match(out, "3 report(s), 4 rows into output/ard/ard.rds", fixed = TRUE)
  expect_identical(ard, dplyr::bind_rows(a1, a2, a0))
  expect_identical(readRDS("output/ard/ard.rds"), ard)
  st <- utils::read.csv("output/ard/ard_status.csv", colClasses = "character")
  expect_identical(st$output_id, c("T-1", "T-2", "T-0", "T-9"))
  expect_identical(st$definition, c("d1", "d2", "d0", ""))
  expect_identical(st$error, c("", "", "", "failed"))
  # the reports' files are left as they are
  expect_true(file.exists("output/ard/report/T-1.rds"))
})

test_that("drop_empty_groups(): a group with N = 0 and nothing else loses its rows", {
  e <- new.env()
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = e)
  ard <- data.frame(group1 = "AVISIT", group1_level = I(list("BASELINE", "BASELINE", "WEEK 2", "WEEK 2")),
                    variable = "CHG", stat_name = c("N", "mean", "N", "mean"),
                    stat = I(list(0, NA_real_, 12, 1.5)), stringsAsFactors = FALSE)
  r <- e$drop_empty_groups(ard)
  expect_identical(unlist(r$group1_level), c("WEEK 2", "WEEK 2"))
  expect_identical(nrow(e$drop_empty_groups(ard[0L, ])), 0L)
  no_group <- data.frame(variable = "AGE", stat_name = "N", stat = I(list(0)))
  expect_identical(nrow(e$drop_empty_groups(no_group)), 1L)
})

test_that("SR0130: keep_min_pct(): the terms of a percentage of subjects or more, in any / all / the Total column", {
  skip_if_not_installed("cards")
  e <- helper_env()
  saf <- adsl[adsl$SAFFL == "Y", ]
  ae <- adae[adae$SAFFL == "Y" & adae$TRTEMFL == "Y", ]
  stack <- function(...) cards::ard_stack_hierarchical(ae, variables = c(AEBODSYS, AEDECOD), ...,
                                                      denominator = saf, id = USUBJID, over_variables = TRUE)
  # (the arms' ARD with the Total column bound under it, as a template's program makes it)
  ard <- dplyr::bind_rows(stack(by = TRT01A), stack())
  lv <- function(x) vapply(x, function(v) if (length(v)) as.character(v[[1L]]) else NA_character_, "")
  # a term's percentage in each column: the Total's rows have no `by` group
  # (the term's SOC is group1), an arm's have TRT01A as group1 (its SOC group2)
  pct <- function(by) {
    r <- ard[ard$variable %in% "AEDECOD" & ard$stat_name == "p" &
               (ard$group1 %in% "TRT01A") == by, ]
    split(unlist(r$stat), lv(r$variable_level))
  }
  arm <- pct(TRUE)
  tot <- pct(FALSE)
  pts <- function(x) sort(unique(lv(x$variable_level[x$variable %in% "AEDECOD"])))
  soc <- function(x) sort(unique(lv(x$variable_level[x$variable %in% "AEBODSYS"])))
  expect_gt(length(arm), 10L)
  for (pct_ in c(5, 20, 40)) {
    p <- pct_ / 100
    k_any <- e$keep_min_pct(ard, pct_)
    expect_identical(pts(k_any), sort(names(arm)[vapply(arm, function(v) any(v >= p), NA)]))
    expect_identical(pts(e$keep_min_pct(ard, pct_, "all")),
                     sort(names(arm)[vapply(arm, function(v) all(v >= p), NA)]))
    expect_identical(pts(e$keep_min_pct(ard, pct_, "total")),
                     sort(names(tot)[vapply(tot, function(v) v >= p, NA)]))
  }
  # a term keeps its rows in every column, the Total's too; what is not a term stays
  k <- e$keep_min_pct(ard, 20)
  kept <- pts(k)
  expect_gt(nrow(k[k$variable %in% "AEDECOD" & !k$group1 %in% "TRT01A", ]), 0L)
  expect_identical(sum(k$variable %in% "AEDECOD"), sum(ard$variable %in% "AEDECOD" &
    lv(ard$variable_level) %in% kept))
  expect_identical(sum(!k$context %in% "hierarchical" | startsWith(k$variable, "..")),
                   sum(!ard$context %in% "hierarchical" | startsWith(ard$variable, "..")))
  # a SOC stays when a term below it passes (not on its own percentage)
  under <- k$variable %in% "AEDECOD" & k$group1 %in% "TRT01A"
  expect_identical(soc(k), sort(unique(lv(k$group2_level[under]))))
  r <- ard[ard$variable %in% "AEBODSYS" & ard$stat_name == "p" & ard$group1 %in% "TRT01A", ]
  soc_arm <- split(unlist(r$stat), lv(r$variable_level))
  own <- names(soc_arm)[vapply(soc_arm, function(v) any(v >= 0.2), NA)]
  expect_gt(length(setdiff(own, soc(k))), 0L)
  # "total" on an ARD with no Total column stops, naming the way out;
  # no records, nothing to drop
  expect_error(e$keep_min_pct(stack(by = TRT01A), 5, "total"), "Total column.*\"any\"")
  expect_identical(e$keep_min_pct(ard[0L, ], 5), ard[0L, ])
})

test_that("set_levels() makes a factor of the codes: no labels, and a data made from another keeps them", {
  e <- new.env()
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = e)
  cl <- c(LOW = "Low", NORMAL = "Normal", HIGH = "High")
  d <- data.frame(WORST = c("HIGH", "LOW", NA), stringsAsFactors = FALSE)
  once <- e$set_levels(d, WORST = cl)
  expect_identical(levels(once$WORST), c("LOW", "NORMAL", "HIGH"))
  expect_identical(as.character(once$WORST), c("HIGH", "LOW", NA))
  twice <- e$set_levels(once, WORST = cl)
  expect_identical(twice$WORST, once$WORST)
  # a list without names: the values themselves; a narrowed list: its levels only
  expect_identical(levels(e$set_levels(d, WORST = names(cl))$WORST), c("LOW", "NORMAL", "HIGH"))
  expect_identical(levels(e$set_levels(d, WORST = cl[c("LOW", "HIGH")])$WORST), c("LOW", "HIGH"))
  # a label is no code: it stops
  expect_error(e$set_levels(data.frame(WORST = "High"), WORST = cl), "WORST has values its code list does not")
  expect_error(e$set_levels(data.frame(WORST = "Mid"), WORST = cl), "WORST has values its code list does not")
})

test_that("set_levels(): a blank text value is missing, not a value the list lacks; an unknown one still stops", {
  e <- new.env()
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = e)
  cl <- c(LOW = "Low", NORMAL = "Normal", HIGH = "High")
  d <- data.frame(WORST = c("HIGH", "", NA, "  ", "LOW"), stringsAsFactors = FALSE)
  r <- e$set_levels(d, WORST = cl)
  expect_identical(levels(r$WORST), c("LOW", "NORMAL", "HIGH"))
  expect_identical(is.na(r$WORST), c(FALSE, TRUE, TRUE, TRUE, FALSE))
  expect_identical(as.character(r$WORST[c(1L, 5L)]), c("HIGH", "LOW"))
  expect_error(e$set_levels(data.frame(WORST = c("", "Mid")), WORST = cl),
               "WORST has values its code list does not: \"Mid\"", fixed = TRUE)
  # a factor with the codes already still works, its blank staying missing
  f <- e$set_levels(r, WORST = cl)
  expect_identical(f$WORST, r$WORST)
})

test_that("tag_ard() refuses what is not a cards ARD (a custom analysis's plain data frame)", {
  e <- new.env()
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = e)
  expect_error(e$tag_ard(data.frame(AEBODSYS = "x", p.value = 0.5), "T", "FISHER"),
               "analysis FISHER: its code must return a cards ARD.*columns AEBODSYS, p.value")
  expect_error(e$tag_ard(0.5, "T", "FISHER"), "an object of class numeric")
  ok <- e$tag_ard(data.frame(variable = "x", stat_name = "n", stat = 1), "T", "A")
  expect_identical(ok$output_id, "T")
})

test_that("save_ard(): a file it cannot replace stops it before its record says built", {
  # the shipped text has the check
  expect_true(any(grepl("if (!file.rename(tmp, f)) {", tfl_helpers_code(), fixed = TRUE)))
  e <- helper_env()
  withr::local_dir(withr::local_tempdir())
  a1 <- data.frame(output_id = "T-1", stat = 1)
  expect_output(e$save_ard(a1, "T-1", sources = NULL), "T-1: 1 rows into")
  f <- e$report_ard_file("T-1")
  expect_identical(readRDS(f), a1)
  # the file open in another program (Windows): file.rename() gives FALSE
  e$file.rename <- function(from, to) FALSE
  a2 <- data.frame(output_id = "T-1", stat = 2)
  expect_error(e$save_ard(a2, "T-1", sources = NULL), "could not be written")
  # the report's ARD file as it was
  expect_identical(readRDS(f), a1)
})

# fictional time-to-event records, one parameter
tte_data <- function(aval, unit) {
  data.frame(USUBJID = sprintf("S-%02d", seq_along(aval)), PARAMCD = "OS",
             AVAL = aval, AVALU = unit, CNSR = c(0, 1, 2)[seq_along(aval)])
}

test_that("tte_time() converts AVAL from its AVALU to the unit asked for", {
  e <- helper_env()
  d <- e$tte_time(tte_data(c(1, 2, 0.5), "MONTHS"), "days")
  expect_equal(d$AVAL, c(1, 2, 0.5) * 30.4375)
  expect_identical(d$AVALU, rep("DAYS", 3))
  # the other columns as they were (CNSR is not touched)
  expect_identical(d$CNSR, c(0, 1, 2))
  expect_identical(d$USUBJID, c("S-01", "S-02", "S-03"))
  m <- e$tte_time(tte_data(c(30.4375, 365.25), "DAYS"), "months")
  expect_equal(m$AVAL, c(1, 12))
  expect_identical(m$AVALU, c("MONTHS", "MONTHS"))
  expect_equal(e$tte_time(tte_data(c(14, 7), "DAYS"), "weeks")$AVAL, c(2, 1))
  expect_equal(e$tte_time(tte_data(2, "WEEKS"), "days")$AVAL, 14)
  expect_equal(e$tte_time(tte_data(c(12, 6), "MONTHS"), "years")$AVAL, c(1, 0.5))
  expect_equal(e$tte_time(tte_data(1, "YEARS"), "days")$AVAL, 365.25)
  # the unit asked for in any case; the same unit leaves AVAL as it is
  i <- tte_data(c(5L, 9L), "DAYS")
  expect_identical(e$tte_time(i, "DAYS")$AVAL, c(5L, 9L))
  expect_identical(e$tte_time(i)$AVALU, c("DAYS", "DAYS"))
})

test_that("tte_time(): AVALU in any case, none is DAYS, an empty data passes", {
  e <- helper_env()
  low <- e$tte_time(tte_data(c(1, 3), c("months", "Months")), "days")
  expect_equal(low$AVAL, c(1, 3) * 30.4375)
  expect_identical(low$AVALU, c("DAYS", "DAYS"))
  f <- tte_data(2, "MONTHS")
  f$AVALU <- factor(f$AVALU)
  expect_equal(e$tte_time(f)$AVAL, 2 * 30.4375)
  # no AVALU column: the times are days
  no <- tte_data(c(61, 30), "DAYS")
  no$AVALU <- NULL
  r <- e$tte_time(no, "weeks")
  expect_equal(r$AVAL, c(61, 30) / 7)
  expect_identical(r$AVALU, c("WEEKS", "WEEKS"))
  # an empty data: as it is, whatever its unit column
  empty <- tte_data(c(1, 2), c("DAYS", "MONTHS"))[0, ]
  expect_identical(e$tte_time(empty, "months"), empty)
})

test_that("tte_time() stops on two units, an unknown or a missing unit", {
  e <- helper_env()
  expect_error(e$tte_time(tte_data(c(1, 30), c("MONTHS", "DAYS"))),
               "two or more units (AVALU DAYS, MONTHS)", fixed = TRUE)
  expect_error(e$tte_time(tte_data(c(1, 30), c("MONTHS", "HOURS"))),
               "AVALU HOURS is not DAYS, WEEKS, MONTHS or YEARS", fixed = TRUE)
  expect_error(e$tte_time(tte_data(c(1, 30), c("MONTHS", NA))),
               "AVALU is missing on 1 record(s)", fixed = TRUE)
  expect_error(e$tte_time(tte_data(c(1, 30), c("", " "))),
               "AVALU is missing on 2 record(s)", fixed = TRUE)
  expect_error(e$tte_time(data.frame(AVALU = "DAYS")), "the data has no AVAL", fixed = TRUE)
  for (u in list("hours", NA_character_, c("days", "months"), character())) {
    expect_error(e$tte_time(tte_data(1, "DAYS"), u),
                 "the unit must be one of days, weeks, months, years", info = toString(u))
  }
})

test_that("tte_time(): the study's days_per_* win; else tfl_time_unit_days()", {
  e <- helper_env()
  one <- function(unit) e$tte_time(tte_data(1, unit), "days")$AVAL
  d <- tfl_time_unit_days()
  expect_identical(c(days_per_week = one("WEEKS"), days_per_month = one("MONTHS"),
                     days_per_year = one("YEARS")), d)
  # the study's setup sets one: it is used, the others stay
  e$days_per_month <- 30
  expect_identical(one("MONTHS"), 30)
  expect_identical(e$tte_time(tte_data(60, "DAYS"), "months")$AVAL, 2)
  expect_identical(one("YEARS"), d[["days_per_year"]])
  # a function of that name is not a number of days
  e$days_per_week <- function() 5
  expect_identical(one("WEEKS"), d[["days_per_week"]])
})

test_that(".tte_surv() writes the event as CNSR == 0, and the method help says it", {
  expect_identical(tflspec:::.tte_surv("AVAL", "CNSR"), "survival::Surv(AVAL, CNSR == 0)")
  expect_identical(tflspec:::.tte_surv("time", "cens"), "survival::Surv(time, cens == 0)")
  m <- tfl_ard_methods()
  note <- m$note[m$method %in% c("km", "logrank", "regression", "km_diff")]
  expect_length(note, 4L)
  expect_true(all(grepl("survival::Surv(AVAL, CNSR == 0)", note, fixed = TRUE)))
  expect_false(any(grepl("1 - CNSR", m$note, fixed = TRUE)))
  # the helper is one a program calls by name
  expect_true("tte_time" %in% tflspec:::.ard_helper_names)
})

test_that("SR1019 ard_risk_diff(): an ARD with no hierarchical or subjects rows is an error naming the rows it reads; an empty one is not", {
  skip_if_not_installed("cards")
  skip_if_not_installed("ratesci")
  e <- helper_env()
  cont <- cards::ard_summary(adsl, by = TRT01A, variables = AGE)
  expect_error(e$ard_risk_diff(cont, "Control", "Drug X"), "hierarchical.*subjects")
  expect_error(e$ard_risk_diff(cont, "Control", "Drug X"), "\"summary\"")
  # no record is no error (SR1278): no rows, or the groups' own counts only
  expect_identical(nrow(e$ard_risk_diff(cont[0L, ], "Control", "Drug X")), 0L)
  none <- cards::ard_tabulate(adsl, variables = TRT01A)
  expect_identical(nrow(e$ard_risk_diff(none, "Control", "Drug X")), 0L)
})

test_that("SR1021 keep_min_pct(): met_in total on subjects rows with no Total row is an error that says to put the Total in the ARD", {
  skip_if_not_installed("cards")
  e <- helper_env()
  arms <- cards::ard_tabulate_value(adsl, by = TRT01A, variables = SAFFL, value = list(SAFFL = "Y"))
  expect_error(e$keep_min_pct(arms, 5, "total"), "Total.*total: true")
  # (with the Total's rows bound under it, or with any / all, the ARD is as it was)
  both <- dplyr::bind_rows(arms, cards::ard_tabulate_value(adsl, variables = SAFFL, value = list(SAFFL = "Y")))
  expect_identical(e$keep_min_pct(both, 5, "total"), both)
  expect_identical(e$keep_min_pct(arms, 5, "any"), arms)
  expect_identical(e$keep_min_pct(arms, 5, "all"), arms)
})

# SR1011-SR1018, SR1020: the subjects rows (a condition's n, N, p per group)
subj_ard <- function(total = TRUE) {
  d <- adsl[adsl$SAFFL == "Y", ]
  d$FEM <- ifelse(d$SEX == "F", "Y", "N")
  d$OLD <- ifelse(d$AGE >= 65, "Y", "N")
  d$NOBODY <- factor("N", levels = c("N", "Y"))
  v <- list(FEM = "Y", OLD = "Y", NOBODY = "Y")
  a <- cards::ard_tabulate_value(d, by = TRT01A, variables = c(FEM, OLD, NOBODY), value = v)
  if (total) a <- dplyr::bind_rows(a, cards::ard_tabulate_value(d, variables = c(FEM, OLD, NOBODY), value = v))
  list(ard = a, data = d)
}

test_that("SR1323 ard_risk_diff(): an arm that is no level of the by column stops, naming the levels the data have", {
  skip_if_not_installed("cards")
  skip_if_not_installed("ratesci")
  e <- helper_env()
  x <- subj_ard()
  msg <- tryCatch(e$ard_risk_diff(x$ard, "Placebo", "Drug X"), error = function(e) conditionMessage(e))
  expect_match(msg, "Drug X and Placebo are not both levels of the by column (", fixed = TRUE)
  expect_match(msg, "Control", fixed = TRUE)
  # (the control group alone: not a level of the by column)
  msg <- tryCatch(e$ard_risk_diff(x$ard, "Placebo"), error = function(e) conditionMessage(e))
  expect_match(msg, "Placebo is not a level of the by column (", fixed = TRUE)
})

test_that("SR1323 ard_risk_diff(): compare not written is the other group of two", {
  skip_if_not_installed("cards")
  skip_if_not_installed("ratesci")
  e <- helper_env()
  x <- subj_ard()
  two <- x$ard
  lv <- unique(stats::na.omit(as.character(unlist(lapply(two$group1_level, as.character)))))
  # (two groups: the other one, as written; the sample data's groups)
  expect_length(lv, 2L)
  same <- function(a, b) expect_identical(as.data.frame(a)$stat, as.data.frame(b)$stat)
  same(e$ard_risk_diff(two, lv[[2L]]), e$ard_risk_diff(two, lv[[2L]], lv[[1L]]))
  expect_error(e$ard_risk_diff(two, "Control", "Control"), "the control group itself")
  expect_error(e$ard_risk_diff(two, "Control", c("Drug X", "Drug X")), "twice")
})

# three groups: a third one of the safety set's subjects
subj_ard3 <- function() {
  d <- adsl[adsl$SAFFL == "Y", ]
  d$TRT01A <- factor(c("Drug X", "Control", "Drug Y")[seq_len(nrow(d)) %% 3L + 1L], levels = c("Control", "Drug X", "Drug Y"))
  d$FEM <- ifelse(d$SEX == "F", "Y", "N")
  d$OLD <- ifelse(d$AGE >= 65, "Y", "N")
  cards::ard_tabulate_value(d, by = TRT01A, variables = c(FEM, OLD), value = list(FEM = "Y", OLD = "Y"))
}

test_that("SR1464 ard_risk_diff(): several groups compared are a pair each, as one comparison is, named by a column", {
  skip_if_not_installed("cards")
  skip_if_not_installed("ratesci")
  e <- helper_env()
  a3 <- subj_ard3()
  one <- e$ard_risk_diff(a3, "Control", "Drug X")
  y <- e$ard_risk_diff(a3, "Control", "Drug Y")
  both <- as.data.frame(e$ard_risk_diff(a3, "Control", c("Drug X", "Drug Y")))
  # (one comparison: no column of the pair, the rows as ever)
  expect_false("COMPARISON" %in% names(one))
  expect_identical(unique(both$COMPARISON), c("Drug X vs Control", "Drug Y vs Control"))
  same <- function(a, b) expect_identical(as.data.frame(a)$stat, as.data.frame(b)$stat)
  same(both[both$COMPARISON == "Drug X vs Control", ], one)
  same(both[both$COMPARISON == "Drug Y vs Control", ], y)
  # (not written: every group but the control group, found from the ARD)
  all <- as.data.frame(e$ard_risk_diff(a3, "Control"))
  expect_identical(unique(all$COMPARISON), c("Drug X vs Control", "Drug Y vs Control"))
  expect_identical(all$stat, both$stat)
  # (one_other: the table's columns are made for written groups: three groups stop, named)
  msg <- tryCatch(e$ard_risk_diff(a3, "Control", one_other = TRUE), error = function(er) conditionMessage(er))
  expect_match(msg, "write the groups compared with the control group (Control) in `compare`", fixed = TRUE)
  expect_match(msg, "Drug X, Drug Y", fixed = TRUE)
})

test_that("SR1011 SR1012 SR1016 SR1017 ard_risk_diff(): a subjects ARD gives each condition's difference and interval, as ratesci does, Total unused", {
  skip_if_not_installed("cards")
  skip_if_not_installed("ratesci")
  e <- helper_env()
  x <- subj_ard()
  arms <- c("Drug X", "Control")
  r <- as.data.frame(e$ard_risk_diff(x$ard, arms[[2L]], arms[[1L]]))
  expect_setequal(unique(as.character(r$variable)), c("FEM", "OLD", "NOBODY"))
  expect_true(all(r$context == "diff_subjects"))
  expect_false("group1" %in% names(r))
  expect_setequal(r$stat_name, c("estimate", "conf.low", "conf.high"))
  for (v in c("FEM", "OLD", "NOBODY")) {
    y <- x$data[[v]] == "Y"
    n <- tapply(y, x$data$TRT01A, sum)[arms]
    big <- table(x$data$TRT01A)[arms]
    want <- ratesci::moverci(n[[1]], big[[1]], n[[2]], big[[2]], contrast = "RD", type = "wilson",
                             level = 0.95)$estimates
    got <- function(s) unlist(r$stat[r$variable == v & r$stat_name == s])
    expect_equal(got("estimate"), want[, "est"][[1]], ignore_attr = TRUE, label = v)
    expect_equal(got("conf.low"), want[, "lower"][[1]], ignore_attr = TRUE, label = v)
    expect_equal(got("conf.high"), want[, "upper"][[1]], ignore_attr = TRUE, label = v)
  }
  # (nobody in either arm: 0 with ratesci's interval, not NA: SR1015 is about N)
  z <- r[r$variable == "NOBODY", ]
  expect_equal(unlist(z$stat[z$stat_name == "estimate"]), 0, ignore_attr = TRUE)
  expect_lt(unlist(z$stat[z$stat_name == "conf.low"]), 0)
  # (the Total column makes no difference: the same rows without it)
  r0 <- as.data.frame(e$ard_risk_diff(subj_ard(FALSE)$ard, arms[[2L]], arms[[1L]]))
  expect_identical(r$stat, r0$stat)
})

test_that("SR1013 SR1014 SR1015 ard_risk_diff(): a row's own N, a missing n is 0, an arm with N 0 gives NA", {
  skip_if_not_installed("cards")
  skip_if_not_installed("ratesci")
  e <- helper_env()
  x <- subj_ard(FALSE)$ard
  arms <- c("Drug X", "Control")
  # (Control has no n row of FEM: its n is 0)
  drop <- x$variable == "FEM" & vapply(x$group1_level, function(l) as.character(l[[1L]]) %in% "Control", NA) &
    x$stat_name == "n"
  r <- as.data.frame(e$ard_risk_diff(x[!drop, ], arms[[2L]], arms[[1L]]))
  n1 <- unlist(x$stat[x$variable == "FEM" & x$stat_name == "n" &
                        vapply(x$group1_level, function(l) as.character(l[[1L]]) %in% "Drug X", NA)])
  big <- function(a) unlist(x$stat[x$variable == "FEM" & x$stat_name == "N" &
                                     vapply(x$group1_level, function(l) as.character(l[[1L]]) %in% a, NA)])
  want <- ratesci::moverci(n1, big("Drug X"), 0, big("Control"), contrast = "RD", type = "wilson")$estimates
  expect_equal(unlist(r$stat[r$variable == "FEM" & r$stat_name == "estimate"]), want[, "est"][[1]],
               ignore_attr = TRUE)
  # (an arm's N of 0: the row's three statistics are missing, no error)
  z <- x
  hit <- z$variable == "OLD" & z$stat_name %in% c("n", "N") & vapply(z$group1_level, function(l) as.character(l[[1L]]) %in% "Control", NA)
  z$stat[hit] <- list(0L)
  r0 <- as.data.frame(e$ard_risk_diff(z, arms[[2L]], arms[[1L]]))
  expect_true(all(is.na(unlist(r0$stat[r0$variable == "OLD"]))))
  expect_false(anyNA(unlist(r0$stat[r0$variable == "FEM"])))
  # (a different N in each row of one group: the row's own N)
  y <- x
  hit <- y$variable == "OLD" & y$stat_name == "N" & vapply(y$group1_level, function(l) as.character(l[[1L]]) %in% "Drug X", NA)
  y$stat[hit] <- list(200L)
  ry <- as.data.frame(e$ard_risk_diff(y, arms[[2L]], arms[[1L]]))
  nn <- unlist(y$stat[y$variable == "OLD" & y$stat_name == "n" &
                        vapply(y$group1_level, function(l) as.character(l[[1L]]) %in% "Drug X", NA)])
  nc <- unlist(y$stat[y$variable == "OLD" & y$stat_name == "n" &
                        vapply(y$group1_level, function(l) as.character(l[[1L]]) %in% "Control", NA)])
  w2 <- ratesci::moverci(nn, 200, nc, big("Control"), contrast = "RD", type = "wilson")$estimates
  expect_equal(unlist(ry$stat[ry$variable == "OLD" & ry$stat_name == "estimate"]), w2[, "est"][[1]],
               ignore_attr = TRUE)
})

test_that("SR1018 ard_risk_diff(): the nested counts' result is as it was before the subjects rows were read", {
  skip_if_not_installed("cards")
  skip_if_not_installed("ratesci")
  e <- helper_env()
  saf <- adsl[adsl$SAFFL == "Y", ]
  ae <- adae[adae$SAFFL == "Y" & adae$TRTEMFL == "Y", ]
  a <- cards::ard_stack_hierarchical(ae, variables = c(AEBODSYS, AEDECOD), by = TRT01A,
                                     denominator = saf, id = USUBJID, over_variables = TRUE)
  r <- e$ard_risk_diff(a, "Control", "Drug X")
  expect_true(all(r$context == "diff_hierarchical"))
  expect_gt(nrow(r), 30L)
  # (and a subjects ARD beside it adds its rows, the nested rows unchanged)
  both <- as.data.frame(e$ard_risk_diff(dplyr::bind_rows(a, subj_ard()$ard), "Control", "Drug X"))
  expect_identical(both[both$context == "diff_hierarchical", ], as.data.frame(r), ignore_attr = TRUE)
})

test_that("SR1020 keep_min_pct(): a subjects ARD keeps the conditions that reach the percentage in any / all / the Total column", {
  skip_if_not_installed("cards")
  e <- helper_env()
  x <- subj_ard()
  vars <- function(a) sort(unique(as.character(a$variable[a$context == "tabulate_value"])))
  pc <- function(v) {
    d <- x$data
    y <- d[[v]] == "Y"
    c(tapply(y, d$TRT01A, mean), Total = mean(y))
  }
  p <- vapply(c("FEM", "OLD", "NOBODY"), pc, c(0, 0, 0))
  for (pct in c(1, 30, 50, 60)) {
    k <- function(f) names(which(apply(p, 2, f)))
    expect_identical(vars(e$keep_min_pct(x$ard, pct, "any")), sort(k(function(v) any(v >= pct / 100))), info = pct)
    expect_identical(vars(e$keep_min_pct(x$ard, pct, "all")), sort(k(function(v) all(v >= pct / 100))), info = pct)
    expect_identical(vars(e$keep_min_pct(x$ard, pct, "total")), sort(k(function(v) v[3] >= pct / 100)), info = pct)
  }
  # (the groups' own counts and every other row stay)
  b <- cards::ard_tabulate(adsl, variables = TRT01A)
  expect_identical(nrow(e$keep_min_pct(dplyr::bind_rows(b, x$ard), 99, "any")), nrow(b))
})

test_that("the study helpers' file is read once a session", {
  one <- .study_helper_defs()
  local_mocked_bindings(tfl_helpers_code = function() stop("read again"))
  expect_identical(.study_helper_defs(), one)
  expect_true(all(c("tfl_check_groups", "fmt_num") %in% .study_helper_fns()))
})

# tflspec#1462 point 7: the any row of a hierarchy ("Subjects with at least
# one event") counts a subject whose only record has no term (SR0752).

op_env <- function() {
  e <- new.env()
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = e)
  e
}

any_n <- function(ard) {
  ov <- ard[ard$variable %in% "..ard_hierarchical_overall.." & ard$stat_name == "n", ]
  n <- vapply(ov$stat, function(z) z[[1L]], 0)
  # (by arm: the group1 level; worst adds a level in group2: the sum is the arm's)
  tapply(n, vapply(ov$group1_level, function(z) as.character(z[[1L]]), ""), sum)
}

test_that("the any row counts a subject whose only record has no term", {
  skip_if_not_installed("cards")
  e <- op_env()
  ae <- data.frame(USUBJID = c("S1", "S2", "S3", "S4"), TRT = c("A", "A", "B", "B"),
                   SOC = c("X", NA, "X", "Y"), PT = c("x1", NA, "x1", "y1"),
                   stringsAsFactors = FALSE)
  den <- data.frame(USUBJID = paste0("S", 1:5), TRT = c("A", "A", "B", "B", "B"),
                    stringsAsFactors = FALSE)
  ard <- e$ard_hierarchical_or_none(ae, by = "TRT", variables = c("SOC", "PT"), id = "USUBJID",
                                    denominator = den, over_variables = TRUE)
  n <- any_n(ard)
  # arm A: S1 and S2 (S2's term is missing); arm B: S3, S4
  expect_identical(unname(n[["A"]]), 2)
  expect_identical(unname(n[["B"]]), 2)
  # the SOC rows are as cards gives them: S2 is in none
  soc <- ard[ard$variable %in% "SOC" & ard$stat_name == "n", ]
  expect_identical(sum(vapply(soc$stat, function(z) z[[1L]], 0)), 3)
})

test_that("the worst-grade any row counts such a subject too", {
  skip_if_not_installed("cards")
  e <- op_env()
  ae <- data.frame(USUBJID = c("S1", "S2", "S3", "S4"), TRT = c("A", "A", "B", "B"),
                   SOC = c("X", NA, "X", "Y"), PT = c("x1", NA, "x1", "y1"),
                   SEV = factor(c("MILD", "SEVERE", "MILD", "MILD"), levels = c("MILD", "SEVERE")),
                   stringsAsFactors = FALSE)
  den <- data.frame(USUBJID = paste0("S", 1:5), TRT = c("A", "A", "B", "B", "B"),
                    stringsAsFactors = FALSE)
  ard <- e$ard_hierarchical_worst(ae, by = TRT, variables = c(SOC, PT), worst = SEV,
                                  id = USUBJID, denominator = den, over_variables = TRUE)
  n <- any_n(ard)
  expect_identical(unname(n[["A"]]), 2)
  expect_identical(unname(n[["B"]]), 2)
})

# The first row's subjects and events against plain counts of the records: a missing PT, SOC or
# both, by arm and without one (the Total column's call)
any_events <- function(e, ae, den, by = TRUE, events = "Events") {
  vars <- c("SOC", "PT")
  a <- if (by) {
    e$ard_hierarchical_or_none(ae, by = "TRT", variables = vars, id = "USUBJID", denominator = den, over_variables = TRUE, events = events)
  } else {
    e$ard_hierarchical_or_none(ae, variables = vars, id = "USUBJID", denominator = den, over_variables = TRUE, events = events)
  }
  ov <- a[a$variable %in% "..ard_hierarchical_overall..", ]
  arm <- if (by) vapply(ov$group1_level, function(z) as.character(z[[1L]]), "") else rep("all", nrow(ov))
  of <- function(s) vapply(ov$stat[ov$stat_name == s], function(z) as.numeric(z[[1L]]), 0)[order(arm[ov$stat_name == s])]
  list(n = of("n"), events = of("events"), ard = a)
}

test_that("SR0752 the first row's events are of the same records as its subjects, whatever term is missing", {
  skip_if_not_installed("cards")
  e <- op_env()
  den <- data.frame(USUBJID = paste0("S", 1:6), TRT = rep(c("A", "B"), each = 3))
  ae <- data.frame(USUBJID = c("S1", "S1", "S2", "S2", "S4", "S5", "S5"), TRT = c("A", "A", "A", "A", "B", "B", "B"),
                   SOC = c("X", "X", "X", "X", "X", "Y", "Y"), PT = c("x1", "x2", "x1", "x1", "x1", "y1", "y1"))
  no <- function(i, v) {
    ae[i, v] <- NA
    ae
  }
  sets <- list(none = ae, PT = no(3:4, "PT"), one_PT = no(c(1, 7), "PT"), SOC = no(c(3, 5), "SOC"), both = no(3:4, c("SOC", "PT")),
               arm = no(5:7, c("SOC", "PT")), arm_PT = no(5:7, "PT"),
               all = no(1:7, "PT"), all_both = no(1:7, c("SOC", "PT")), mixed = local({
                 x <- no(3, "PT")
                 x[6, c("SOC", "PT")] <- NA
                 x
               }))
  for (s in names(sets)) for (fct in c(FALSE, TRUE)) {
    x <- sets[[s]]
    if (fct) x <- transform(x, SOC = factor(SOC, c("Y", "X")), PT = factor(PT, c("y1", "x2", "x1")))
    info <- paste(s, if (fct) "code list")
    r <- suppressMessages(any_events(e, x, den))
    expect_equal(r$n, c(length(unique(x$USUBJID[x$TRT == "A"])), length(unique(x$USUBJID[x$TRT == "B"]))), info = info)
    expect_equal(r$events, c(sum(x$TRT == "A"), sum(x$TRT == "B")), info = info)
    t <- suppressMessages(any_events(e, x, den, by = FALSE))
    expect_equal(c(t$n, t$events), c(length(unique(x$USUBJID)), nrow(x)), info = info)
    # the other rows' events: of the records with both terms
    a <- r$ard
    pt <- a[a$variable %in% "PT" & a$stat_name == "events", ]
    expect_equal(sum(unlist(pt$stat)), sum(!is.na(x$SOC) & !is.na(x$PT)), info = info)
    # `events` not asked for: no such row, the subjects the same
    o <- suppressMessages(any_events(e, x, den, events = NULL))
    expect_equal(o$n, r$n, info = info)
    expect_length(o$events, 0L)
  }
})

test_that("SR0752 t_hierarchy: subjects and events of the first row, with a Total, and for a crossover study", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- xo_study(withr::local_tempdir())
  f <- file.path(d, "adam", "adae.xpt")
  ae <- haven::read_xpt(f)
  run <- function(more = NULL) {
    x <- pg_run(d, c(
      "spec_version: 3", "kind: table", "label: Events", "template:", "  name: tflspec_v1/t_hierarchy", "  subject_from: ADPER",
      "  by: [TRTA]", "  hierarchy: [AEBODSYS, AEDECOD]", "  total: true", more,
      "data:", "  - {id: rec_sub, subjects_by: [USUBJID, TRTA]}", "content: []"), "XO")
    expect_null(x$stop)
    as.character(Filter(nzchar, pg_row(x, "Subjects with at least one event")))
  }
  ev <- "  event_count: true"
  whole <- run(ev)
  # (helper-crossover.R: 3, 3 and 4 subjects, 4, 5 and 9 records)
  expect_identical(whole, c("3 (60.0)", "4", "3 (75.0)", "5", "4 (80.0)", "9"))
  # S2's only event under Drug A without a term, S3's two under Drug B without a class either
  ae$AEDECOD[ae$USUBJID %in% c("S2", "S3") & ae$AEDECOD == "Nausea"] <- ""
  ae$AEBODSYS[ae$USUBJID %in% "S3"] <- ""
  haven::write_xpt(ae, f)
  expect_identical(run(ev), whole)
  expect_identical(run(), whole[c(1, 3, 5)])
  # Drug A has no record with a term: its column stays, and so it does when no record has one
  for (rec in list(ae$TRTA == "Drug A", TRUE)) {
    ae$AEDECOD[rec] <- ""
    haven::write_xpt(ae, f)
    expect_identical(run(ev), whole)
  }
})

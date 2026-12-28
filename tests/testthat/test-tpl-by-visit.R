# tflspec_v1/t_by_visit: a BDS summary by parameter and visit, the
# columns each group's value and change from baseline, a page a parameter
# (canon 11-18 V1-V6, 11-23 Q3, 12-11).  The package's sample data
# (fictional) only; the study: helper-tpl-bds.R.
# Spec: tfl_dev spec/tflspec/03-series-tflspec-v1.md 3-24, SR0964-SR0976.

bv_report <- function(id, tpl) {
  c(paste0("id: ", id), "kind: table", "label: Vital signs by visit",
    "template:", "  name: tflspec_v1/t_by_visit", tpl)
}

bv_tpl <- c("  population: SAF", "  from: ADVS", "  param: [SYSBP, WEIGHT]", "  by: [TRT01A]")

bv_resolve <- function(tpl) {
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f))
  writeLines(bv_report("T-1", tpl), f)
  tfl_template_resolve(.series_read_yaml(f), study = list(settings = list()))
}

test_that("t_by_visit resolves: its rows, its items, its cards", {
  o <- bv_resolve(bv_tpl)
  r <- stats::setNames(o$ard$analysis_data, vapply(o$ard$analysis_data, `[[`, "", "id"))
  expect_identical(r$adsl_sub$population, "SAF")
  expect_identical(r$rec_sub$from, "ADVS")
  expect_identical(as.character(r$rec_sub$where), "PARAMCD %in% c(\"SYSBP\", \"WEIGHT\")")
  ids <- vapply(o$ard$analyses, `[[`, "", "id")
  expect_identical(ids, c("BIGN", "VALUE", "CHANGE"))
  # the where param after the parameters
  o2 <- bv_resolve(c(bv_tpl, "  where: !r ANL01FL == \"Y\""))
  r2 <- stats::setNames(o2$ard$analysis_data, vapply(o2$ard$analysis_data, `[[`, "", "id"))
  expect_identical(as.character(r2$rec_sub$where),
                   "PARAMCD %in% c(\"SYSBP\", \"WEIGHT\") & ANL01FL == \"Y\"")
})

test_that("t_by_visit's value_labels: the study's code list PARAMCD by default (SR0976)", {
  dflt <- tfl_arg_defs(template = "tflspec_v1/t_by_visit")
  vl <- dflt$default[[match("value_labels", dflt$name)]]
  expect_identical(names(vl), "PARAMCD")
  expect_identical(vl$PARAMCD$value, "study$codelists$PARAMCD")
})

test_that("t_by_visit prints a parameter's text from the study's code list PARAMCD", {
  bds_skip()
  d <- bds_study(withr::local_tempdir())
  f <- file.path(d, "spec", "defaults.yml")
  writeLines(c(readLines(f), "codelists:",
               "  PARAMCD: [{value: SYSBP, label: Systolic Blood Pressure}, {value: WEIGHT, label: Weight}]"), f)
  r <- bds_run(d, "T-1", bv_report("T-1", bv_tpl))
  txt <- readLines(r$rtf, warn = FALSE)
  # (the page heading: the parameter's text; a study without the list
  # prints the codes, as the other tests' studies)
  expect_true(any(grepl("Parameter: Systolic Blood Pressure", txt, fixed = TRUE)))
  expect_false(any(grepl("Parameter: SYSBP", txt, fixed = TRUE)))
})

test_that("t_by_visit with the study's code list PARAMCD passes tfl_check_spec and builds (SR0976)", {
  bds_skip()
  d <- bds_study(withr::local_tempdir())
  f <- file.path(d, "spec", "defaults.yml")
  writeLines(c(readLines(f), "codelists:",
               "  PARAMCD: [{value: SYSBP, label: Systolic Blood Pressure}, {value: WEIGHT, label: Weight}]"), f)
  writeLines(bv_report("T-1", bv_tpl), file.path(d, "spec", "outputs", "T-1.yml"))
  r <- as.data.frame(suppressWarnings(suppressMessages(tfl_check_spec(d, build = TRUE))))
  expect_identical(r$message[r$output_id %in% "T-1" & r$level == "error"], character())
})

test_that("SR0972 t_by_visit: population, from, param and by are required (canon 12-11)", {
  for (p in c("population", "from", "param", "by")) {
    tpl <- bv_tpl[!startsWith(bv_tpl, paste0("  ", p, ":"))]
    expect_error(bv_resolve(tpl), p, info = p)
  }
})

test_that("t_by_visit on two arms: the ARD as dplyr's, the baseline's change empty, a page a parameter", {
  bds_skip()
  d <- bds_study(withr::local_tempdir())
  r <- bds_run(d, "T-1", bv_report("T-1", bv_tpl))
  # an analysis a parameter (its code), BIGN first
  expect_identical(unique(r$ard$analysis_id), c("BIGN", "SYSBP", "WEIGHT", "ANY_RECORD"))
  h <- bds_helpers()
  for (v in c("AVAL", "CHG")) {
    got <- h$ard_stats(r$ard, "SYSBP", variable = v, stats = c("N", "mean", "mean_lcl"),
                       by = c("TRT01A", "AVISIT"))
    want <- bds_direct("SYSBP", v)
    got <- got[order(as.character(got$TRT01A), as.character(got$AVISIT)), ]
    want <- want[order(want$TRT01A, want$AVISIT), ]
    expect_identical(as.integer(got$N), want$N, info = v)
    expect_equal(got$mean, want$mean, info = v)
    expect_equal(got$mean_lcl, want$mean_lcl, info = v)
  }
  # the change at baseline: no row (its cells empty)
  chg <- h$ard_stats(r$ard, "SYSBP", variable = "CHG", stats = "N", by = c("TRT01A", "AVISIT"))
  expect_false("BASELINE" %in% chg$AVISIT)
  txt <- readLines(r$rtf, warn = FALSE)
  # (no list: each page is headed by PARAM's text, SR1549)
  expect_true(any(grepl("Parameter: Systolic Blood Pressure (mmHg)", txt, fixed = TRUE)))
  expect_true(any(grepl("Parameter: Weight (kg)", txt, fixed = TRUE)))
  for (s in c("Drug X (N=80)", "Control (N=78)", "Change from Baseline", "BASELINE", "CYCLE 3 DAY 1")) {
    expect_true(any(grepl(s, txt, fixed = TRUE)), info = s)
  }
})

test_that("t_by_visit on one arm, and its Total column", {
  bds_skip()
  d <- bds_study(withr::local_tempdir(), one_arm = TRUE)
  r <- bds_run(d, "T-1", bv_report("T-1", bv_tpl))
  h <- bds_helpers()
  got <- h$ard_stats(r$ard, "WEIGHT", variable = "CHG", stats = "N", by = c("TRT01A", "AVISIT"))
  want <- bds_direct("WEIGHT", "CHG", one_arm = TRUE)
  expect_identical(unique(as.character(got$TRT01A)), "Drug X")
  expect_identical(as.integer(got$N[order(as.character(got$AVISIT))]), want$N[order(want$AVISIT)])
  txt <- readLines(r$rtf, warn = FALSE)
  expect_true(any(grepl("Drug X (N=80)", txt, fixed = TRUE)))
  expect_false(any(grepl("Control", txt, fixed = TRUE)))
  # total: the overall rows, a Total column
  d2 <- bds_study(withr::local_tempdir())
  r2 <- bds_run(d2, "T-2", bv_report("T-2", c(bv_tpl, "  total: true")))
  txt2 <- readLines(r2$rtf, warn = FALSE)
  expect_true(any(grepl("Total", txt2, fixed = TRUE)))
})

# A study of the sample ADVS with nine visits (BASELINE, CYCLE 2-9 DAY 1) of
# two parameters, the visits and the parameters with texts of their own
bv_study_visits <- function(d, visits = c("BASELINE", paste0("CYCLE ", 2:9, " DAY 1"))) {
  d <- bds_study(d)
  vs <- tflspec::advs
  vs <- vs[vs$PARAMCD %in% c("SYSBP", "WEIGHT") & vs$AVISIT %in% visits, ]
  haven::write_xpt(tflspec:::.ai_chr(vs), file.path(d, "adam", "advs.xpt"))
  f <- file.path(d, "spec", "defaults.yml")
  writeLines(c(readLines(f), "codelists:",
               "  PARAMCD: [{value: SYSBP, label: Systolic Blood Pressure}, {value: WEIGHT, label: Weight}]",
               paste0("  AVISIT: [", paste(sprintf("{value: '%s', label: 'Visit %d'}", visits, seq_along(visits)),
                                           collapse = ", "), "]")), f)
  d
}

# the RTF's pages: each starts at a parameter's heading line
bv_pages <- function(txt) {
  at <- grep("Parameter: ", txt, fixed = TRUE)
  lapply(seq_along(at), function(i) txt[at[i]:(c(at[-1L], length(txt) + 1L)[i] - 1L)])
}

test_that("t_by_visit max_rows (SR1405): a parameter's pages break between visits, each with its heading and column header", {
  bds_skip()
  d <- bv_study_visits(withr::local_tempdir())
  rpt <- function(id, extra) c(bv_report(id, c(bv_tpl, extra)),
                               "  value_labels:", "    PARAMCD: !r study$codelists$PARAMCD",
                               "    AVISIT: !r study$codelists$AVISIT")
  # 13 rows: a visit's block is 6 rows (its name, four statistics, a blank
  # row), the page's blank first row counts too: two visits to a page
  r <- bds_run(d, "T-1", rpt("T-1", "  max_rows: 13"))
  pages <- bv_pages(readLines(r$rtf, warn = FALSE))
  st <- tfl_read_study_spec(d)
  n_plan <- length(rtfreporter::plan_apply(withr::with_dir(d, tflspec:::.output_build_content(
    tfl_read_outputs(d)[["T-1"]], st))))
  # nine visits, two parameters: five pages each, as many as the plan has
  expect_length(pages, 10L)
  expect_identical(n_plan, 10L)
  n_in <- function(p, s) sum(grepl(s, p, fixed = TRUE))
  for (p in pages) {
    expect_gte(n_in(p, "Parameter: "), 1L)
    expect_equal(n_in(p, "Visit\\cell"), 1L)
    expect_equal(n_in(p, "Drug X (N=80)"), 1L)
    # whole visits: as many names as blocks, at most two
    k <- sum(grepl("Visit [0-9]\\\\cell", p))
    expect_lte(k, 2L)
    expect_equal(n_in(p, "Mean (SD)\\cell"), k)
    expect_equal(n_in(p, "Min, Max\\cell"), k)
  }
  # the nine visits once each, in order, under each parameter
  vis <- function(ps) unlist(lapply(ps, function(p) sub(".*(Visit [0-9]).*", "\\1", grep("Visit [0-9]\\\\cell", p, value = TRUE))))
  expect_identical(vis(pages[1:5]), paste("Visit", 1:9))
  expect_identical(vis(pages[6:10]), paste("Visit", 1:9))
  # the headings' N: BIGN counts the groups, not the parameters, so the
  # program's call has no page: the arm's N on every page
  code <- tfl_content_code(tfl_resolve_output(tfl_read_outputs(d)[["T-1"]], st), study = st)
  expect_true("bign <- bign_values(ard)" %in% code)
  expect_false(any(grepl("page = ", code, fixed = TRUE)))
  expect_match(pages[[1L]][1L], "Systolic Blood Pressure", fixed = TRUE)
  expect_match(pages[[6L]][1L], "Weight", fixed = TRUE)
  # a visit longer than a page: cut inside, its name again on the next page
  r2 <- bds_run(d, "T-2", rpt("T-2", "  max_rows: 4"))
  p2 <- bv_pages(readLines(r2$rtf, warn = FALSE))
  expect_gt(length(p2), 18L)
  expect_true(any(grepl("Visit 1 (Cont.)", p2[[2L]], fixed = TRUE)))
})

test_that("SR1412: t_by_visit has a blank row under the column header, between the visits and after the last one", {
  bds_skip()
  d <- bds_study(withr::local_tempdir())
  pages <- bv_pages(readLines(bds_run(d, "T-1", bv_report("T-1", bv_tpl))$rtf, warn = FALSE))
  expect_length(pages, 2L)
  p <- pages[[1L]]
  body <- p[seq(grep("Visit\\cell", p, fixed = TRUE)[1L] + 1L, length(p))]
  body <- body[grepl("\\row", body, fixed = TRUE)]
  what <- ifelse(grepl("(BASELINE|DAY 1)[\\]cell", body), "visit",
                 ifelse(grepl("(n|SD[)]|Median|Max)[\\]cell", body), "stat",
                        # (one empty cell of the table's whole width)
                        ifelse(grepl("cellx13680 \\cell\\row", body, fixed = TRUE), "blank", "page")))
  what <- what[what != "page"]
  # three visits, four statistics each
  expect_identical(what, c("blank", rep(c("visit", rep("stat", 4L), "blank"), 3L)))
})

test_that("a report's own where on an analysis item is added to the template's, joined with and (SR1379)", {
  o <- bv_resolve(c(bv_tpl, "analysis:", "  - {id: CHANGE, where: !r AVISITN > 0}"))
  it <- stats::setNames(o$ard$analyses, vapply(o$ard$analyses, `[[`, "", "id"))
  w <- as.character(unclass(it$CHANGE$where))
  expect_length(w, 1L)
  expect_identical(lengths(regmatches(w, gregexpr("AVISITN > 0", w, fixed = TRUE))), 1L)
  expect_match(w, "!is.na(", fixed = TRUE)
  expect_match(w, " &\n", fixed = TRUE)
  expect_silent(parse(text = w))
  # (a row of the report with no where of its own: the template's alone)
  o0 <- bv_resolve(bv_tpl)
  it0 <- stats::setNames(o0$ard$analyses, vapply(o0$ard$analyses, `[[`, "", "id"))
  expect_false(grepl("AVISITN", as.character(unclass(it0$CHANGE$where)), fixed = TRUE))
})

test_that("a single condition with a comment is written without it; a # inside a quoted text stays", {
  expect_identical(tflspec:::.tpl_and('AESER == "Y"  # serious only'), 'AESER == "Y"')
  expect_identical(tflspec:::.tpl_and('AETERM == "a # b"'), 'AETERM == "a # b"')
  o <- bv_resolve(c(bv_tpl, "data:", "  - id: rec_sub", "    where: !r 'AVISITN > 0  # after baseline'"))
  r <- stats::setNames(o$ard$analysis_data, vapply(o$ard$analysis_data, `[[`, "", "id"))
  w <- as.character(unclass(r$rec_sub$where))
  expect_false(grepl("after baseline", w, fixed = TRUE))
  expect_match(w, "AVISITN > 0", fixed = TRUE)
  expect_silent(parse(text = paste0("dplyr::filter(", w, ")")))
})

test_that("a report's own where on an analysis item is added to the template's, joined with and (SR1379)", {
  o <- bv_resolve(c(bv_tpl, "analysis:", "  - {id: CHANGE, where: !r AVISITN > 0}"))
  it <- stats::setNames(o$ard$analyses, vapply(o$ard$analyses, `[[`, "", "id"))
  w <- as.character(unclass(it$CHANGE$where))
  expect_length(w, 1L)
  expect_identical(lengths(regmatches(w, gregexpr("AVISITN > 0", w, fixed = TRUE))), 1L)
  expect_match(w, "!is.na(", fixed = TRUE)
  expect_match(w, " &\n", fixed = TRUE)
  expect_silent(parse(text = w))
  # (a row of the report with no where of its own: the template's alone)
  o0 <- bv_resolve(bv_tpl)
  it0 <- stats::setNames(o0$ard$analyses, vapply(o0$ard$analyses, `[[`, "", "id"))
  expect_false(grepl("AVISITN", as.character(unclass(it0$CHANGE$where)), fixed = TRUE))
})

test_that("a single condition with a comment is written without it; a # inside a quoted text stays", {
  expect_identical(tflspec:::.tpl_and('AESER == "Y"  # serious only'), 'AESER == "Y"')
  expect_identical(tflspec:::.tpl_and('AETERM == "a # b"'), 'AETERM == "a # b"')
  o <- bv_resolve(c(bv_tpl, "data:", "  - id: rec_sub", "    where: !r 'AVISITN > 0  # after baseline'"))
  r <- stats::setNames(o$ard$analysis_data, vapply(o$ard$analysis_data, `[[`, "", "id"))
  w <- as.character(unclass(r$rec_sub$where))
  expect_false(grepl("after baseline", w, fixed = TRUE))
  expect_match(w, "AVISITN > 0", fixed = TRUE)
  expect_silent(parse(text = paste0("dplyr::filter(", w, ")")))
})

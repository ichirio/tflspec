# Special cases of the shipped templates on difficult data (#1462): a subject
# with no group, a Total column with such a subject, a sample's totals and
# column order.

tc_study <- function(root, series = "tflspec_v1/t_pk_conc") {
  d <- file.path(root, "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  set.seed(3)
  n <- 12
  adsl <- data.frame(STUDYID = "DMY-001", USUBJID = sprintf("DMY-%03d", seq_len(n)),
                     TRT01A = rep(c("Placebo", "Drug 10"), n / 2), SAFFL = "Y",
                     SEX = rep(c("F", "M"), each = n / 2), stringsAsFactors = FALSE)
  # (an enrolled subject with no treatment group: in the enrolled set, not the safety set)
  adsl$TRT01A[n] <- NA_character_
  adsl$ENRLFL <- "Y"
  adsl$SAFFL[n] <- "N"
  pc <- merge(adsl[c("USUBJID", "TRT01A")],
              data.frame(PARAMCD = "DRUGX", ATPT = c("1 hr", "2 hr"), ATPTN = 1:2, stringsAsFactors = FALSE))
  pc$AVAL <- round(stats::runif(nrow(pc), 1, 9), 2)
  adsl$AGE <- c(31, 45, 52, 60, 67, 39, 48, 55, 62, 71, 44, NA)
  adsl$AGEGR1 <- ifelse(adsl$AGE < 50, "<50", ">=50")
  adsl$RACE <- rep(c("WHITE", "ASIAN", "WHITE"), 4)
  lb <- data.frame(USUBJID = adsl$USUBJID, PARAMCD = "ALT", AVISIT = "Week 4",
                   BNRIND = c("NORMAL", "NORMAL", "HIGH", "NORMAL", "LOW", "NORMAL", "HIGH", NA, "NORMAL", "NORMAL", "LOW", "HIGH"),
                   ANRIND = c("NORMAL", "HIGH", "HIGH", "LOW", "NORMAL", "NORMAL", NA, "NORMAL", "HIGH", "NORMAL", "NORMAL", "HIGH"),
                   stringsAsFactors = FALSE)
  haven::write_xpt(adsl, file.path(d, "adam", "adsl.xpt"))
  haven::write_xpt(pc, file.path(d, "adam", "adpc.xpt"))
  haven::write_xpt(lb, file.path(d, "adam", "adlb.xpt"))
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "TC-1"))
  suppressMessages(copy_series_templates(d, series))
  d
}

tc_run <- function(d, id, lines) {
  writeLines(c(paste("id:", id), "kind: table", "label: x", "template:", lines),
             file.path(d, "spec", "outputs", paste0(id, ".yml")))
  msgs <- character()
  withCallingHandlers(
    tfl_run_output(id, dir = d),
    message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    })
  msgs
}

test_that("#1462 point 2: t_pk_conc leaves a subject with no group out, with one message", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tc_study(withr::local_tempdir())
  msgs <- tc_run(d, "T-1", c("  name: tflspec_v1/t_pk_conc", "  population: ENRL", "  from: ADPC",
                             "  by: [TRT01A]", "  across: ATPT"))
  expect_equal(sum(grepl("1 subject(s) with no TRT01A left out", msgs, fixed = TRUE)), 1L)
})

test_that("SR1380: t_pk_conc with a report's own then on pc_sub still leaves the subject with no group out; then: !unset takes the step away", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tc_study(withr::local_tempdir())
  tpl <- c("  name: tflspec_v1/t_pk_conc", "  population: ENRL", "  from: ADPC", "  by: [TRT01A]", "  across: ATPT")
  own <- function(then) c("data:", "  - id: pc_sub", paste0("    then: ", then))
  writeLines(c("id: T-1B", "kind: table", "label: x", "template:", tpl, own("!r 'dplyr::mutate(AVAL2 = AVAL * 2)'")),
             file.path(d, "spec", "outputs", "T-1B.yml"))
  msgs <- character()
  withCallingHandlers(tfl_run_output("T-1B", dir = d),
                      message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") })
  expect_equal(sum(grepl("1 subject(s) with no TRT01A left out", msgs, fixed = TRUE)), 1L)
  writeLines(c("id: T-1C", "kind: table", "label: x", "template:", tpl, own("!unset")),
             file.path(d, "spec", "outputs", "T-1C.yml"))
  msgs <- character()
  withCallingHandlers(suppressWarnings(try(tfl_run_output("T-1C", dir = d), silent = TRUE)),
                      message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") })
  expect_equal(sum(grepl("left out", msgs, fixed = TRUE)), 0L)
})

test_that("SR1379: conditions of the template's and the report's row that leave no record: a message in the program, a warning row in the check", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tc_study(withr::local_tempdir())
  writeLines(c("id: T-N", "kind: table", "label: x", "template:", "  name: tflspec_v1/t_pk_conc", "  population: SAF",
               "  from: ADPC", "  by: [TRT01A]", "  across: ATPT", "  where: !r ATPT == \"1 hr\"",
               "data:", "  - id: pc_sub", "    where: !r ATPT == \"2 hr\""),
             file.path(d, "spec", "outputs", "T-N.yml"))
  msgs <- character()
  withCallingHandlers(suppressWarnings(try(tfl_run_output("T-N", dir = d), silent = TRUE)),
                      message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") })
  hit <- grep("no record meets all the conditions", msgs, value = TRUE)
  expect_length(hit, 1L)
  expect_match(hit, "the template t_pk_conc: ATPT == \"1 hr\"", fixed = TRUE)
  expect_match(hit, "the report: ATPT == \"2 hr\"", fixed = TRUE)
  p <- suppressMessages(tfl_check_spec(d, "T-N", build = TRUE))
  w <- p[p$item %in% "data.where", ]
  expect_equal(nrow(w), 1L)
  expect_identical(w$level, "warning")
  expect_match(w$message, "ATPT == \"1 hr\".*ATPT == \"2 hr\"")
})

test_that("SR1380: t_shift with the report's own rec_sub then (the worst record) keeps the Missing column, with and without missing_row", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tc_study(withr::local_tempdir())
  suppressMessages(copy_series_templates(d, c("tflspec_v1/t_shift")))
  rule <- "dplyr::arrange(match(ANRIND, c(\"HIGH\", \"LOW\", \"NORMAL\"))) |> dplyr::distinct(USUBJID, PARAMCD, .keep_all = TRUE)"
  for (mr in c("true", "false")) {
    writeLines(c("id: T-M6", "kind: table", "label: x", "template:", "  name: tflspec_v1/t_shift", "  by: [TRT01A]",
                 "  total: true", "  post_total: true", paste0("  missing_row: ", mr),
                 "data:", "  - id: rec_sub", paste0("    then: !r '", rule, "'")),
               file.path(d, "spec", "outputs", "T-M6.yml"))
    ard <- as.data.frame(suppressMessages(tfl_build_ard(tfl_read_study_spec(d), dir = d, output_id = "T-M6", save = FALSE)))
    ard <- ard[ard$stat_name %in% "n" & ard$analysis_id %in% "ALT", ]
    gl <- grep("^group[0-9]+_level$", names(ard), value = TRUE)
    chr <- function(col) vapply(col, function(z) if (length(z)) as.character(z)[1L] else NA_character_, "")
    x <- data.frame(grp = chr(ard[[gl[1L]]]), post = chr(ard[[gl[length(gl)]]]), base = chr(ard$variable_level),
                    n = as.integer(unlist(ard$stat)), stringsAsFactors = FALSE)
    cells <- x[x$post %in% c("HIGH", "LOW", "NORMAL", "Missing"), ]
    expect_equal(cells$n[cells$grp %in% "Placebo" & cells$post %in% "Missing" & cells$base %in% "HIGH"], 1L, info = mr)
    expect_true(all(c("Placebo", "Drug 10") %in% cells$grp[cells$post %in% "Missing"]), info = mr)
    expect_equal(sum(cells$n[cells$grp %in% "Placebo"]), 6L, info = mr)
    expect_equal(sum(cells$n[cells$grp %in% "Drug 10"]), if (mr == "true") 5L else 4L, info = mr)
  }
})

test_that("#1462 point 2: t_listing_summary leaves a subject with no group out, with one message", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tc_study(withr::local_tempdir(), "tflspec_v1/t_listing_summary")
  msgs <- tc_run(d, "T-2", c("  name: tflspec_v1/t_listing_summary", "  population: ENRL", "  from: ADPC",
                             "  by: [TRT01A]", "  param_var: PARAMCD", "  across: ATPT"))
  expect_equal(sum(grepl("1 subject(s) with no TRT01A left out", msgs, fixed = TRUE)), 1L)
})

# the report's RTF as text, the ids of the compared reports and the time taken out
# The report's code lists of a table with the sex in its columns or pages: every study has
# one, so these tests read labelled values.  The plain data hold the codes (F, M; Placebo,
# Drug 10).  Columns: the codes' order; a table paged by the sex (page_by): an order that
# is neither the alphabet's nor the data's, M before F and Placebo before Drug 10
tc_codelists <- c("codelists:",
                  "  SEX: [{value: F, label: Female}, {value: M, label: Male}]",
                  "  TRT01A: [Drug 10, Placebo]")
tc_codelists_page <- c("codelists:",
                       "  SEX: [{value: M, label: Male}, {value: F, label: Female}]",
                       "  TRT01A: [{value: Placebo, label: PBO}, {value: Drug 10, label: Drug ten}]")
tc_text <- function(d, id, lines, kind = "table") {
  cl <- if (any(grepl("^  page_by:", lines))) tc_codelists_page else if (any(grepl("^  by:.*SEX", lines))) tc_codelists
  writeLines(c(paste("id:", id), paste("kind:", kind), "label: x", "template:", lines, cl),
             file.path(d, "spec", "outputs", paste0(id, ".yml")))
  f <- suppressWarnings(suppressMessages(tfl_run_output(id, dir = d)))
  x <- paste(readLines(f, warn = FALSE), collapse = "\n")
  x <- gsub("\\\\[A-Za-z0-9*-]+ ?|[{}]", "", x)
  # (the minute it was made is not the table's)
  x <- gsub("Generated on: [0-9A-Za-z]+ +[0-9:]+", "Generated on:", x)
  gsub("Table [0-9]+", "Table", gsub("T-[A-Z]+[0-9]", "T", x))
}

test_that("#1462 point 3: sample_dm_rows and sample_dm_fn have t_summary's Total (no subject of no group in it)", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tc_study(withr::local_tempdir())
  suppressMessages(copy_series_templates(d, c("tflspec_v1/t_summary", "tflspec_v1/sample_dm_rows", "tflspec_v1/sample_dm_fn")))
  common <- c("  population: ENRL", "  by: [TRT01A]", "  total: true")
  a <- tc_text(d, "T-A1", c("  name: tflspec_v1/t_summary", common, "  continuous: [AGE]", "  categorical: [AGEGR1, SEX, RACE]"))
  b <- tc_text(d, "T-A2", c("  name: tflspec_v1/sample_dm_rows", common))
  e <- tc_text(d, "T-A3", c("  name: tflspec_v1/sample_dm_fn", common))
  expect_identical(b, a)
  expect_identical(e, a)
})

test_that("#1462 point 4: sample_shift_fn has t_shift's Total column, column order and counts", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tc_study(withr::local_tempdir())
  suppressMessages(copy_series_templates(d, c("tflspec_v1/t_shift", "tflspec_v1/sample_shift_fn")))
  common <- c("  by: [TRT01A]", "  total: true", "  post_total: true")
  a <- tc_text(d, "T-S1", c("  name: tflspec_v1/t_shift", common))
  b <- tc_text(d, "T-S2", c("  name: tflspec_v1/sample_shift_fn", common,
                            "  conditions:", "    - {analysis_id: ALT, param: ALT}"))
  expect_identical(b, a)
})

# the cells of the shift ARD as (group, baseline, post, n)
tc_shift_cells <- function(d, id, lines) {
  writeLines(c(paste("id:", id), "kind: table", "label: x", "template:", lines),
             file.path(d, "spec", "outputs", paste0(id, ".yml")))
  ard <- as.data.frame(suppressMessages(tfl_build_ard(tfl_read_study_spec(d), dir = d, output_id = id, save = FALSE)))
  ard <- ard[ard$stat_name %in% "n" & ard$analysis_id %in% "ALT", ]
  gl <- grep("^group[0-9]+_level$", names(ard), value = TRUE)
  chr <- function(col) vapply(col, function(z) if (length(z)) as.character(z)[1L] else NA_character_, "")
  data.frame(grp = chr(ard[[gl[1L]]]), post = chr(ard[[gl[length(gl)]]]), base = chr(ard$variable_level),
             n = as.integer(unlist(ard$stat)), stringsAsFactors = FALSE)
}

test_that("SR1376: t_shift has a Missing column when a record lacks the category after baseline, in every group", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tc_study(withr::local_tempdir())
  suppressMessages(copy_series_templates(d, c("tflspec_v1/t_shift")))
  for (tot in c("true", "false")) {
    x <- tc_shift_cells(d, "T-M1", c("  name: tflspec_v1/t_shift", "  by: [TRT01A]", paste0("  total: ", tot)))
    cells <- x[x$post %in% c("HIGH", "LOW", "NORMAL", "Missing"), ]
    # the one record with no category after baseline: Placebo, baseline HIGH
    expect_equal(cells$n[cells$grp %in% "Placebo" & cells$post %in% "Missing" & cells$base %in% "HIGH"], 1L)
    # the column is there in the other group too (a count of 0), under every baseline
    expect_true(all(c("Placebo", "Drug 10") %in% cells$grp[cells$post %in% "Missing"]))
    expect_equal(sum(cells$n[cells$grp %in% "Drug 10" & cells$post %in% "Missing"]), 0L)
    # a group's cells add up to its records: 6 and 5 subjects
    expect_equal(sum(cells$n[cells$grp %in% "Placebo"]), 6L)
    expect_equal(sum(cells$n[cells$grp %in% "Drug 10"]), 5L)
  }
})

test_that("SR1376: the Missing column is there also when the report writes its own data row, with and without missing_row", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tc_study(withr::local_tempdir())
  suppressMessages(copy_series_templates(d, c("tflspec_v1/t_shift")))
  rule <- "dplyr::arrange(match(ANRIND, c(\"HIGH\", \"LOW\", \"NORMAL\"))) |> dplyr::distinct(USUBJID, PARAMCD, .keep_all = TRUE)"
  for (mr in c("true", "false")) {
    writeLines(c("id: T-M6", "kind: table", "label: x", "template:", "  name: tflspec_v1/t_shift", "  by: [TRT01A]",
                 "  total: true", "  post_total: true", paste0("  missing_row: ", mr),
                 "data:", "  - id: rec_sub", paste0("    then: !r '", rule, "'")),
               file.path(d, "spec", "outputs", "T-M6.yml"))
    ard <- as.data.frame(suppressMessages(tfl_build_ard(tfl_read_study_spec(d), dir = d, output_id = "T-M6", save = FALSE)))
    ard <- ard[ard$stat_name %in% "n" & ard$analysis_id %in% "ALT", ]
    gl <- grep("^group[0-9]+_level$", names(ard), value = TRUE)
    chr <- function(col) vapply(col, function(z) if (length(z)) as.character(z)[1L] else NA_character_, "")
    x <- data.frame(grp = chr(ard[[gl[1L]]]), post = chr(ard[[gl[length(gl)]]]), base = chr(ard$variable_level),
                    n = as.integer(unlist(ard$stat)), stringsAsFactors = FALSE)
    cells <- x[x$post %in% c("HIGH", "LOW", "NORMAL", "Missing"), ]
    # the one record with no category after baseline: Placebo, baseline HIGH; and the column in every group
    expect_equal(cells$n[cells$grp %in% "Placebo" & cells$post %in% "Missing" & cells$base %in% "HIGH"], 1L, info = mr)
    expect_true(all(c("Placebo", "Drug 10") %in% cells$grp[cells$post %in% "Missing"]), info = mr)
    # a group's cells add up to its subjects (6 and 5), the missing ones in them; the one Drug 10
    # subject with no baseline category is a row of its own, so it is not there without missing_row
    expect_equal(sum(cells$n[cells$grp %in% "Placebo"]), 6L, info = mr)
    expect_equal(sum(cells$n[cells$grp %in% "Drug 10"]), if (mr == "true") 5L else 4L, info = mr)
  }
})

test_that("SR1376: t_shift without such a record has no Missing column, and the code list order stays", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tc_study(withr::local_tempdir())
  suppressMessages(copy_series_templates(d, c("tflspec_v1/t_shift")))
  lb <- haven::read_xpt(file.path(d, "adam", "adlb.xpt"))
  lb$ANRIND[is.na(lb$ANRIND) | lb$ANRIND == ""] <- "NORMAL"
  haven::write_xpt(lb, file.path(d, "adam", "adlb.xpt"))
  x <- tc_shift_cells(d, "T-M2", c("  name: tflspec_v1/t_shift", "  by: [TRT01A]", "  total: true"))
  expect_false("Missing" %in% x$post)
})

test_that("SR1376: the Missing column is after the categories and before Total", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tc_study(withr::local_tempdir())
  suppressMessages(copy_series_templates(d, c("tflspec_v1/t_shift")))
  x <- tc_text(d, "T-M3", c("  name: tflspec_v1/t_shift", "  by: [TRT01A]", "  total: false", "  post_total: true"))
  at <- function(w) regexpr(w, x, fixed = TRUE)[[1L]]
  expect_true(at("HIGH") > 0 && at("HIGH") < at("NORMAL") && at("NORMAL") < at("Missing"))
  expect_lt(at("Missing"), at("Total"))
})

test_that("SR1376: a parameter with no category after baseline at all comes out, Missing alone; with a code list the categories are 0", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tc_study(withr::local_tempdir())
  suppressMessages(copy_series_templates(d, c("tflspec_v1/t_shift")))
  lb <- haven::read_xpt(file.path(d, "adam", "adlb.xpt"))
  lb$ANRIND <- NA_character_
  haven::write_xpt(lb, file.path(d, "adam", "adlb.xpt"))
  tpl <- c("template:", "  name: tflspec_v1/t_shift", "  by: [TRT01A]", "  total: true", "  post_total: true")
  x <- tc_text(d, "T-M4", tpl[-1L])
  expect_match(x, "Missing", fixed = TRUE)
  expect_false(grepl("No observations", x, fixed = TRUE))
  # the categories of the study's code list stay, with count 0, beside Missing
  cl <- c("codelists:", "  ANRIND:", paste0("    - value: ", c("HIGH", "LOW", "NORMAL")),
          "  BNRIND:", paste0("    - value: ", c("HIGH", "LOW", "NORMAL")))
  writeLines(c("id: T-M5", "kind: table", "label: x", cl, tpl), file.path(d, "spec", "outputs", "T-M5.yml"))
  ard <- as.data.frame(suppressMessages(tfl_build_ard(tfl_read_study_spec(d), dir = d, output_id = "T-M5", save = FALSE)))
  ard <- ard[ard$stat_name %in% "n" & ard$analysis_id %in% "ALT", ]
  gl <- grep("^group[0-9]+_level$", names(ard), value = TRUE)
  post <- vapply(ard[[gl[length(gl)]]], function(z) as.character(z)[1L], "")
  expect_true(all(c("HIGH", "LOW", "NORMAL", "Missing") %in% post))
  n <- as.integer(unlist(ard$stat))
  expect_equal(sum(n[post %in% c("HIGH", "LOW", "NORMAL")]), 0L)
  expect_gt(sum(n[post %in% "Missing"]), 0L)
})

test_that("#1462 point 8: t_shift warns for a subject with two records in one group, whatever their categories", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  d <- tc_study(withr::local_tempdir())
  suppressMessages(copy_series_templates(d, "tflspec_v1/t_shift"))
  writeLines(c("id: T-W", "kind: table", "label: x", "template:", "  name: tflspec_v1/t_shift", "  by: [TRT01A]"),
             file.path(d, "spec", "outputs", "T-W.yml"))
  adam <- function(lb) list(ADSL = tflspec:::.ai_chr(haven::read_xpt(file.path(d, "adam", "adsl.xpt"))),
                            ADLB = tflspec:::.ai_chr(lb))
  lb <- haven::read_xpt(file.path(d, "adam", "adlb.xpt"))
  rows <- function(lb) {
    p <- tfl_check_spec(d, "T-W", adam = adam(lb))
    p[grepl("n counts records", p$message, fixed = TRUE), , drop = FALSE]
  }
  expect_identical(nrow(rows(lb)), 0L)
  # a second Week 4 record of one subject, in another cell (its category after baseline differs)
  lb2 <- rbind(lb, transform(lb[3L, ], ANRIND = "LOW"))
  w <- rows(lb2)
  expect_identical(nrow(w), 1L)
  expect_identical(w$level, "warning")
  expect_match(w$message, "groups: TRT01A, PARAMCD)", fixed = TRUE)
})

test_that("#1462 point 8: a `then` with a filter after its mutate is no mutate-only step", {
  only <- tflspec:::.only_mutate
  expect_true(only("dplyr::mutate(A = f(B, \"|>\"))"))
  expect_false(only("dplyr::mutate(A = 1) |> dplyr::filter(A > 0)"))
  expect_false(only("drop_no_group(c(\"TRT01A\"))"))
  expect_false(only("dplyr::mutate(A = "))
})

# Two by variables (SR1319): the safety set has Placebo F (subjects 1, 3, 5),
# Placebo M (7, 9, 11), Drug 10 F (2, 4, 6) and Drug 10 M (8, 10); subject 12 has no
# group and is not in it.  So the N: Placebo 6 (cells 3 and 3), Drug 10 5 (cells 3
# and 2), the Total's 11.  AGEGR1 "<50": subjects 1, 2, 6, 7, 11; ADLB's ANRIND "HIGH":
# 2, 3, 9, "LOW": 4 and 5, "NORMAL": 1, 6, 7?, 8, 10, 11 (subject 7 has none).
tc_by2_cells <- function(d, id, lines, variable, level = NULL, stat = "n") {
  writeLines(c(paste("id:", id), "kind: table", "label: x", "template:", lines),
             file.path(d, "spec", "outputs", paste0(id, ".yml")))
  ard <- as.data.frame(suppressMessages(tfl_build_ard(tfl_read_study_spec(d), dir = d, output_id = id, save = FALSE)))
  ard <- ard[ard$stat_name %in% stat & ard$variable %in% variable, , drop = FALSE]
  chr <- function(col) vapply(col, function(z) if (length(z)) as.character(z)[1L] else NA_character_, "")
  lv <- chr(ard$variable_level)
  if (!is.null(level)) ard <- ard[lv %in% level, , drop = FALSE]
  g1 <- if ("group1_level" %in% names(ard)) chr(ard$group1_level) else rep(NA_character_, nrow(ard))
  g2 <- if ("group2_level" %in% names(ard)) chr(ard$group2_level) else rep(NA_character_, nrow(ard))
  data.frame(arm = g1, sex = g2, n = as.numeric(unlist(ard$stat)), stringsAsFactors = FALSE)
}
tc_n <- function(x, arm = NA_character_, sex = NA_character_) {
  x$n[(is.na(arm) & is.na(x$arm) | x$arm %in% arm) & (is.na(sex) & is.na(x$sex) | x$sex %in% sex)]
}
# the header as the plain text of the table: the letters, digits and (N=)
tc_flat <- function(x) gsub("[^A-Za-z0-9()=.]", "", x)
# the heading's two lines: each arm's N once, each cell's N under it, nothing under the Total
tc_by2_header <- function(x, tot) {
  x <- tc_flat(x)
  expect_false(grepl("N=NA", x, fixed = TRUE))
  expect_match(x, "Drug10(N=5)", fixed = TRUE)
  expect_match(x, "Placebo(N=6)", fixed = TRUE)
  # (form B: each cell's N under the arm, the cell under the Total empty)
  expect_match(x, "Female(N=3)Male(N=2)", fixed = TRUE)
  expect_match(x, "Female(N=3)Male(N=3)", fixed = TRUE)
  expect_equal(lengths(regmatches(x, gregexpr("Total", x, fixed = TRUE))), 1L * (tot == "true"))
  # (the heading line says "Total" once, the cell under it is empty)
  expect_equal(grepl("Total(N=11)", x, fixed = TRUE), tot == "true")
}

test_that("SR1319: t_summary by two variables: a header line each, N of the arm and of each cell, one Total over both", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tc_study(withr::local_tempdir())
  suppressMessages(copy_series_templates(d, c("tflspec_v1/t_summary")))
  for (tot in c("true", "false")) {
    tpl <- c("  name: tflspec_v1/t_summary", "  population: SAF", "  by: [TRT01A, SEX]",
             "  categorical: [AGEGR1]", paste0("  total: ", tot))
    tc_by2_header(tc_text(d, "T-B1", tpl), tot)
    c1 <- tc_by2_cells(d, "T-B1", tpl, "AGEGR1", "<50")
    # <50 by hand: Placebo F 1, Placebo M 7 and 11, Drug 10 F 2 and 6, Drug 10 M 0
    expect_equal(tc_n(c1, "Placebo", "F"), 1)
    expect_equal(tc_n(c1, "Placebo", "M"), 2)
    expect_equal(tc_n(c1, "Drug 10", "F"), 2)
    expect_equal(tc_n(c1, "Drug 10", "M"), 0)
    if (tot == "true") expect_equal(tc_n(c1), 5)
  }
})

test_that("SR1319: t_event by two variables: the cells, the percentages' N and the Total", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tc_study(withr::local_tempdir())
  suppressMessages(copy_series_templates(d, c("tflspec_v1/t_event")))
  for (tot in c("true", "false")) {
    tpl <- c("  name: tflspec_v1/t_event", "  population: SAF", "  from: ADLB", "  by: [TRT01A, SEX]",
             "  events:", "    - {id: HI, label: A high value, where: !r ANRIND == \"HIGH\"}", paste0("  total: ", tot))
    tc_by2_header(tc_text(d, "T-B2", tpl), tot)
    n <- tc_by2_cells(d, "T-B2", tpl, "HI")
    # HIGH: subject 3 (Placebo F), 9 (Placebo M), 2 (Drug 10 F); Drug 10 M none
    expect_equal(tc_n(n, "Placebo", "F"), 1)
    expect_equal(tc_n(n, "Placebo", "M"), 1)
    expect_equal(tc_n(n, "Drug 10", "F"), 1)
    expect_equal(tc_n(n, "Drug 10", "M"), 0)
    if (tot == "true") expect_equal(tc_n(n), 3)
  }
})

test_that("SR1319: t_hierarchy by two variables, with the events' column, and risk_diff stops naming both arguments", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tc_study(withr::local_tempdir())
  suppressMessages(copy_series_templates(d, c("tflspec_v1/t_hierarchy")))
  for (tot in c("true", "false")) {
    tpl <- c("  name: tflspec_v1/t_hierarchy", "  population: SAF", "  from: ADLB", "  by: [TRT01A, SEX]",
             "  hierarchy: [PARAMCD, ANRIND]", paste0("  total: ", tot))
    tc_by2_header(tc_text(d, "T-B4", tpl), tot)
    n <- tc_by2_cells(d, "T-B4", tpl, "ANRIND", "HIGH")
    expect_equal(tc_n(n, "Placebo", "F"), 1)
    expect_equal(tc_n(n, "Placebo", "M"), 1)
    expect_equal(tc_n(n, "Drug 10", "F"), 1)
    expect_equal(tc_n(n, "Drug 10", "M"), 0)
  }
  x <- tc_flat(tc_text(d, "T-B5", c("  name: tflspec_v1/t_hierarchy", "  population: SAF", "  from: ADLB",
                                    "  by: [TRT01A, SEX]", "  hierarchy: [PARAMCD, ANRIND]", "  total: false",
                                    "  event_count: true")))
  expect_match(x, "Female(N=3)Male(N=2)", fixed = TRUE)
  expect_match(x, "Events", fixed = TRUE)
  writeLines(c("id: T-B6", "kind: table", "label: x", "template:", "  name: tflspec_v1/t_hierarchy", "  population: SAF",
               "  from: ADLB", "  by: [TRT01A, SEX]", "  hierarchy: [PARAMCD, ANRIND]", "  risk_diff: true",
               "  risk_diff_arms: [Placebo, Drug 10]"), file.path(d, "spec", "outputs", "T-B6.yml"))
  expect_error(suppressMessages(tfl_run_output("T-B6", dir = d)), "risk_diff takes one by variable")
})

test_that("SR1319: one by variable keeps its header (a list of one too)", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tc_study(withr::local_tempdir())
  suppressMessages(copy_series_templates(d, c("tflspec_v1/t_summary")))
  one <- function(by, cat = "AGEGR1") tc_text(d, "T-B3", c("  name: tflspec_v1/t_summary", "  population: SAF", paste0("  by: ", by),
                                           paste0("  categorical: [", cat, "]"), "  total: true"))
  expect_identical(one("[TRT01A]"), one("TRT01A"))
  x <- tc_flat(one("[TRT01A]"))
  expect_match(x, "Drug10PlaceboTotalCharacteristic(N=5)(N=6)(N=11)", fixed = TRUE)
})

# the per-template extras of a report
tc_more <- list(
  t_summary = "  categorical: [AGEGR1]",
  t_event = c("  from: ADLB", "  events:", "    - {id: HI, label: A high value, where: !r ANRIND == \"HIGH\"}"),
  t_hierarchy = c("  from: ADLB", "  hierarchy: [PARAMCD, ANRIND]"),
  t_shift = character())

# (the by variable AGEGR1 is no analysis variable at the same time)
tc_more3 <- replace(tc_more, "t_summary", "  categorical: [RACE]")

test_that("SR1319, SR0918: three by variables, a line each from the outside in, the N on every line (no Total column)", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tc_study(withr::local_tempdir())
  suppressMessages(copy_series_templates(d, paste0("tflspec_v1/", names(tc_more))))
  for (t in names(tc_more)) {
    x <- tc_flat(tc_text(d, "T-B9", c(paste0("  name: tflspec_v1/", t), "  population: SAF",
                                      "  by: [TRT01A, SEX, AGEGR1]", tc_more3[[t]], "  total: false")))
    expect_false(grepl("N=NA", x, fixed = TRUE), info = t)
    expect_match(x, "Drug10(N=5)Placebo(N=6)", fixed = TRUE, info = t)
    # (t_shift's lower rows are the values only, as they were)
    if (t == "t_shift") next
    # sex lines: Drug 10 F 3, M 2; Placebo F 3, M 3
    expect_match(x, "Female(N=3)Male(N=2)Female(N=3)Male(N=3)", fixed = TRUE, info = t)
    # the last line: Drug 10 F <50 2, >=50 1; M <50 0, >=50 2; Placebo F 1 and 2, M 2 and 1
    expect_match(x, "50(N=2)=50(N=1)50(N=0)=50(N=2)50(N=1)=50(N=2)50(N=2)=50(N=1)", fixed = TRUE, info = t)
  }
})

test_that("SR1319: three by variables with a Total column: the values only on the inner lines, the Total's N once", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tc_study(withr::local_tempdir())
  suppressMessages(copy_series_templates(d, paste0("tflspec_v1/", names(tc_more))))
  for (t in names(tc_more)) {
    x <- tc_flat(tc_text(d, "T-B9", c(paste0("  name: tflspec_v1/", t), "  population: SAF",
                                      "  by: [TRT01A, SEX, AGEGR1]", tc_more3[[t]], "  total: true")))
    expect_false(grepl("N=NA", x, fixed = TRUE), info = t)
    expect_match(x, "Drug10(N=5)Placebo(N=6)Total(N=11)", fixed = TRUE, info = t)
  }
})

test_that("SR1319, SR0918: a level of the second variable one arm lacks (no male in Drug 10): its column N=0, counts 0", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tc_study(withr::local_tempdir())
  a <- haven::read_xpt(file.path(d, "adam", "adsl.xpt"))
  a$SEX[c(8, 10)] <- "F"
  haven::write_xpt(a, file.path(d, "adam", "adsl.xpt"))
  suppressMessages(copy_series_templates(d, paste0("tflspec_v1/", names(tc_more))))
  for (t in names(tc_more)) for (tot in c("false", "true")) {
    x <- tc_flat(tc_text(d, "T-B9", c(paste0("  name: tflspec_v1/", t), "  population: SAF",
                                      "  by: [TRT01A, SEX]", tc_more[[t]], paste0("  total: ", tot))))
    expect_false(grepl("N=NA", x, fixed = TRUE), info = t)
    # Drug 10: 5 subjects, all F; M none.  Placebo: F 3, M 3
    expect_match(x, "Drug10(N=5)Placebo(N=6)", fixed = TRUE, info = t)
    # (t_shift's lower row is the values only, as it was)
    if (t == "t_shift") expect_match(x, "FemaleMaleFemaleMale", fixed = TRUE, info = paste(t, tot))
    else expect_match(x, "Female(N=5)Male(N=0)Female(N=3)Male(N=3)", fixed = TRUE, info = paste(t, tot))
  }
})

test_that("SR1319: t_hierarchy by two variables prints the arms' N and the Total", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tc_study(withr::local_tempdir())
  suppressMessages(copy_series_templates(d, c("tflspec_v1/t_hierarchy")))
  for (tot in c("true", "false")) {
    x <- gsub("[^A-Za-z0-9()=.]", "", tc_text(d, "T-B4", c("  name: tflspec_v1/t_hierarchy", "  population: SAF",
      "  from: ADLB", "  by: [TRT01A, SEX]", "  hierarchy: [PARAMCD, ANRIND]", paste0("  total: ", tot))))
    expect_false(grepl("N=NA", x, fixed = TRUE))
    expect_match(x, "Drug10(N=5)", fixed = TRUE)
    expect_match(x, "Placebo(N=6)", fixed = TRUE)
    expect_equal(grepl("Total(N=11)", x, fixed = TRUE), tot == "true")
  }
})

test_that("SR1319: t_hierarchy two or three by columns with a Total, event_count and worst_var together: they work, or stop clearly", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tc_study(withr::local_tempdir())
  suppressMessages(copy_series_templates(d, "tflspec_v1/t_hierarchy"))
  base <- c("  name: tflspec_v1/t_hierarchy", "  population: SAF", "  from: ADLB", "  hierarchy: [PARAMCD, AVISIT]")
  run <- function(by, tot, opt = character()) tc_flat(tc_text(d, "T-G1", c(base, paste0("  by: ", by), paste0("  total: ", tot), opt)))
  # by hand (ADLB has one row a subject): HIGH is subjects 3 (Placebo F), 9 (Placebo M), 2 (Drug 10 F)
  for (by in c("[TRT01A, SEX]", "[TRT01A, SEX, AGEGR1]")) for (tot in c("true", "false")) {
    for (opt in list(character(), "  event_count: true", c("  worst_var: ANRIND", "  worst_levels: [NORMAL, LOW, HIGH]"))) {
      x <- run(by, tot, opt)
      info <- paste(by, tot, paste(opt, collapse = " "))
      expect_false(grepl("N=NA", x, fixed = TRUE), info = info)
      expect_match(x, "Drug10(N=5)Placebo(N=6)", fixed = TRUE, info = info)
      expect_equal(grepl("Total(N=11)", x, fixed = TRUE), tot == "true", info = info)
      if (any(grepl("event_count", opt))) expect_match(x, "Events", fixed = TRUE, info = info)
    }
  }
  # the three together, two by columns: the Total's group has two columns (n (%) and Events),
  # so the second line keeps the values only; without a Total it has each cell's N
  expect_match(run("[TRT01A, SEX]", "true", "  event_count: true"), "FemaleMaleFemaleMaleTotal", fixed = TRUE)
  expect_match(run("[TRT01A, SEX]", "false", "  event_count: true"), "Female(N=3)Male(N=2)Female(N=3)Male(N=3)", fixed = TRUE)
  expect_error(tc_text(d, "T-G2", c(base, "  by: [TRT01A, SEX]", "  event_count: true", "  worst_var: ANRIND", "  worst_levels: [NORMAL, LOW, HIGH]")),
               "event_count and worst_var")
})

test_that("SR1319: t_hierarchy by two columns with a Total and event_count: each arm-and-sex cell's n and events against the data, and the four cells add up to the Total", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tc_study(withr::local_tempdir())
  # the events: subject, system, term (a subject can have a term twice)
  ae <- data.frame(USUBJID = sprintf("DMY-%03d", c(1, 1, 1, 2, 3, 3, 4, 7, 8, 8, 9, 10, 10, 10, 11)),
    AEBODSYS = c("GI", "GI", "SKIN", "GI", "GI", "GI", "SKIN", "GI", "GI", "GI", "SKIN", "GI", "SKIN", "SKIN", "GI"),
    AEDECOD = c("Nausea", "Nausea", "Rash", "Nausea", "Vomiting", "Nausea", "Rash", "Nausea", "Vomiting", "Vomiting",
                "Rash", "Nausea", "Rash", "Rash", "Nausea"),
    TRTEMFL = "Y", STUDYID = "DMY-001", stringsAsFactors = FALSE)
  haven::write_xpt(ae, file.path(d, "adam", "adae.xpt"))
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "TC-1", overwrite = TRUE))
  suppressMessages(copy_series_templates(d, "tflspec_v1/t_hierarchy"))
  writeLines(c("id: T-G9", "kind: table", "label: x", "template:", "  name: tflspec_v1/t_hierarchy", "  population: SAF",
               "  from: ADAE", "  where: !r TRTEMFL == \"Y\"", "  hierarchy: [AEBODSYS, AEDECOD]", "  by: [TRT01A, SEX]",
               "  total: true", "  event_count: true"), file.path(d, "spec", "outputs", "T-G9.yml"))
  ard <- as.data.frame(suppressMessages(tfl_build_ard(tfl_read_study_spec(d), dir = d, output_id = "T-G9", save = FALSE)))
  ch <- function(col) vapply(col, function(z) if (length(z)) as.character(z)[1L] else NA_character_, "")
  ard <- ard[ard$stat_name %in% c("n", "events") & ard$analysis_id != "BIGN", , drop = FALSE]
  a <- data.frame(id = ard$analysis_id, g1 = ch(ard$group1_level), g2 = ch(ard$group2_level),
                  lev = ch(ard$variable_level), stat = ard$stat_name, x = as.numeric(unlist(ard$stat)), stringsAsFactors = FALSE)
  # the safety set by hand: odd subjects Placebo, even Drug 10; 1 to 6 F, 7 to 11 M
  n <- 1:11
  sub <- data.frame(USUBJID = sprintf("DMY-%03d", n), arm = ifelse(n %% 2 == 1, "Placebo", "Drug 10"), sex = ifelse(n <= 6, "F", "M"))
  ae <- merge(ae, sub, by = "USUBJID")
  for (what in list(list(id = "ANY", rows = rep(TRUE, nrow(ae)), lev = "TRUE"),
                    list(id = "L2", rows = ae$AEDECOD == "Nausea", lev = "Nausea"))) {
    got <- a[a$id == what$id & a$lev == what$lev, ]
    tot_n <- 0; tot_e <- 0
    for (arm in c("Drug 10", "Placebo")) for (sx in c("F", "M")) {
      r <- ae[what$rows & ae$arm == arm & ae$sex == sx, ]
      en <- length(unique(r$USUBJID)); ee <- nrow(r)
      expect_equal(got$x[got$g1 == arm & got$g2 %in% sx & got$stat == "n"], en, info = paste(what$id, arm, sx, "n"))
      expect_equal(got$x[got$g1 == arm & got$g2 %in% sx & got$stat == "events"], ee, info = paste(what$id, arm, sx, "events"))
      tot_n <- tot_n + en; tot_e <- tot_e + ee
    }
    # the Total's two columns (n (%), Events): the four cells' sum, as a subject is in one cell
    expect_equal(got$x[got$g1 == "n (%)" & got$stat == "n"], tot_n, info = paste(what$id, "Total n"))
    expect_equal(got$x[got$g1 == "Events" & got$stat == "events"], tot_e, info = paste(what$id, "Total events"))
  }
  # (any event: 9 subjects, 15 events; Nausea: 6 subjects, 7 events)
  expect_equal(c(sum(a$x[a$id == "ANY" & a$g1 == "n (%)" & a$stat == "n"]), sum(a$x[a$id == "ANY" & a$g1 == "Events"])), c(9, 15))
})

# The fold's own combination test (SR1305, SR1312 to SR1314, SR1309, SR1310, SR1318, SR1319, SR0918):
# a finished RTF of page_by, two by variables, a Total and event_count together; the numbers by plain R
# from the study's data (the safety set: subjects 1 to 11; odd Placebo, even Drug 10; F 1 to 6, M 7 to 11)
tc_plain <- function(d) {
  adsl <- as.data.frame(haven::read_xpt(file.path(d, "adam", "adsl.xpt")))
  adsl <- adsl[adsl$SAFFL == "Y" & !is.na(adsl$TRT01A), ]
  lb <- as.data.frame(haven::read_xpt(file.path(d, "adam", "adlb.xpt")))
  list(adsl = adsl, lb = merge(lb, adsl[c("USUBJID", "TRT01A", "SEX", "AGEGR1")], by = "USUBJID"))
}
tc_page_text <- function(x, v) {
  # (the page of SEX = v: from its title to the next page's title)
  # (the report's code list labels the sex: the page's title is the label)
  st <- regexpr(paste0("SEX", c(F = "Female", M = "Male")[[v]], "(PBO|Drug|Characteristic)"), x)
  nxt <- regexpr("SEX(Female|Male)(PBO|Drug|Characteristic)", substring(x, st + 4L))
  substring(x, st, if (nxt > 0) st + 3L + nxt else nchar(x))
}

test_that("The fold: page_by with two by variables and a Total, in a finished RTF of t_summary, t_event, t_hierarchy", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tc_study(withr::local_tempdir())
  suppressMessages(copy_series_templates(d, paste0("tflspec_v1/", c("t_summary", "t_event", "t_hierarchy"))))
  pl <- tc_plain(d)
  ev <- c("  from: ADLB", "  events:", "    - {id: HI, label: A high value, where: !r ANRIND == \"HIGH\"}",
          "    - {id: NO, label: A normal value, where: !r ANRIND == \"NORMAL\"}")
  more <- list(t_summary = "  categorical: [RACE]", t_event = ev,
               t_hierarchy = c("  from: ADLB", "  hierarchy: [PARAMCD, ANRIND]"))
  for (t in names(more)) for (tot in c("true", "false")) {
    x <- tc_flat(tc_text(d, "T-C1", c(paste0("  name: tflspec_v1/", t), "  population: SAF", more[[t]],
                                      "  by: [TRT01A, AGEGR1]", "  page_by: SEX", paste0("  total: ", tot))))
    # the pages and the columns follow the code lists' order, not the alphabet's or the data's:
    # M before F, Placebo (PBO) before Drug 10
    expect_lt(regexpr("SEXMale", x), regexpr("SEXFemale", x))
    for (v in c("F", "M")) {
      pg <- tc_page_text(x, v)
      nd <- sum(pl$adsl$SEX == v & pl$adsl$TRT01A == "Drug 10")
      np <- sum(pl$adsl$SEX == v & pl$adsl$TRT01A == "Placebo")
      head <- sprintf("PBO(N=%d)Drugten(N=%d)%s", np, nd, if (tot == "true") sprintf("Total(N=%d)", nd + np) else "")
      expect_match(pg, head, fixed = TRUE, info = paste(t, tot, v))
      expect_false(grepl("N=NA", pg, fixed = TRUE), info = paste(t, tot, v))
      if (tot == "false") {
        # each cell's N under its arm: the age groups' subjects of the page
        cells <- vapply(c("Placebo", "Drug 10"), function(a) paste0(vapply(c("<50", ">=50"), function(g) {
          sprintf("%s(N=%d)", sub("<", "", sub(">", "", g)), sum(pl$adsl$SEX == v & pl$adsl$TRT01A == a & pl$adsl$AGEGR1 == g))
        }, ""), collapse = ""), "")
        expect_match(pg, paste0(cells, collapse = ""), fixed = TRUE, info = paste(t, v, "cells' N"))
      }
    }
  }
})

test_that("The fold: t_event with event_count and page_by: each page's n (%) and events against the data", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tc_study(withr::local_tempdir())
  suppressMessages(copy_series_templates(d, "tflspec_v1/t_event"))
  pl <- tc_plain(d)
  x <- tc_flat(tc_text(d, "T-C2", c("  name: tflspec_v1/t_event", "  population: SAF", "  from: ADLB",
    "  events:", "    - {id: HI, label: A high value, where: !r ANRIND == \"HIGH\"}",
    "    - {id: NO, label: A normal value, where: !r ANRIND == \"NORMAL\"}",
    "  by: [TRT01A]", "  page_by: SEX", "  event_count: true", "  total: true")))
  for (v in c("F", "M")) {
    pg <- tc_page_text(x, v)
    big <- vapply(c("Drug 10", "Placebo"), function(a) sum(pl$adsl$SEX == v & pl$adsl$TRT01A == a), 1L)
    for (e in list(c("HI", "HIGH", "Ahighvalue"), c("NO", "NORMAL", "Anormalvalue"))) {
      r <- pl$lb[pl$lb$SEX == v & pl$lb$ANRIND %in% e[2], ]
      cell <- function(a) {
        rr <- r[r$TRT01A == a, ]
        n <- length(unique(rr$USUBJID))
        paste0(if (n == 0) "0" else n, if (n == 0) "" else sprintf("(%s)", if (n == big[[a]]) "100" else sprintf("%.1f", 100 * n / big[[a]])), nrow(rr))
      }
      ntot <- length(unique(r$USUBJID))
      tot <- paste0(ntot, sprintf("(%s)", if (ntot == sum(big)) "100" else sprintf("%.1f", 100 * ntot / sum(big))), nrow(r))
      expect_match(pg, paste0(e[3], cell("Placebo"), cell("Drug 10"), tot), fixed = TRUE, info = paste(v, e[1]))
    }
  }
})

test_that("The fold: t_hierarchy min_pct is judged inside each page (SR1383), t_shift has two by variables and a Total", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tc_study(withr::local_tempdir())
  suppressMessages(copy_series_templates(d, c("tflspec_v1/t_hierarchy", "tflspec_v1/t_shift")))
  pl <- tc_plain(d)
  x <- tc_flat(tc_text(d, "T-C3", c("  name: tflspec_v1/t_hierarchy", "  population: SAF", "  from: ADLB",
    "  hierarchy: [PARAMCD, ANRIND]", "  by: [TRT01A]", "  page_by: SEX", "  min_pct: 70", "  total: true")))
  for (v in c("F", "M")) {
    pg <- tc_page_text(x, v)
    # a term is shown when some arm of the page has at least 70 percent of the page's arm
    shown <- vapply(c("NORMAL", "HIGH", "LOW"), function(a) any(vapply(c("Drug 10", "Placebo"), function(arm) {
      big <- sum(pl$adsl$SEX == v & pl$adsl$TRT01A == arm)
      big > 0 && length(unique(pl$lb$USUBJID[pl$lb$SEX == v & pl$lb$TRT01A == arm & pl$lb$ANRIND %in% a])) / big >= 0.7
    }, NA)), NA)
    for (a in names(shown)) expect_equal(grepl(a, pg, fixed = TRUE), unname(shown[[a]]), info = paste(v, a))
  }
  # (page F shows no term, page M NORMAL only: the pages differ)
  expect_false(grepl("NORMAL", tc_page_text(x, "F"), fixed = TRUE))
  expect_true(grepl("NORMAL", tc_page_text(x, "M"), fixed = TRUE))
  # t_shift has no page_by: two by variables and a Total make a finished RTF
  y <- tc_flat(tc_text(d, "T-C4", c("  name: tflspec_v1/t_shift", "  population: SAF", "  by: [TRT01A, AGEGR1]", "  total: true")))
  expect_match(y, "Drug10(N=5)Placebo(N=6)Total(N=11)", fixed = TRUE)
})

# SR1378: a Missing row stands for a missing value of the table; a subject no
# group has is not in the table, so its missing value gives none.  Nothing
# else moves: the table is the one made without the row (N in the heading,
# the denominators, the Total column).
tc_miss_lines <- function(by = "TRT01A", total = FALSE, missing_row = TRUE)
  c("  name: tflspec_v1/t_summary", "  population: ENRL", paste0("  by: [", by, "]"),
    paste0("  total: ", tolower(total)), paste0("  missing_row: ", tolower(missing_row)),
    "  continuous: [AGE]", "  categorical: [AGEGR1, SEX]")

test_that("SR1378: the missing value of a subject with no group gives no Missing row, and no number moves (with and without Total)", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tc_study(withr::local_tempdir(), "tflspec_v1/t_summary")
  for (tot in c(FALSE, TRUE)) {
    with <- tc_text(d, "T-M1", tc_miss_lines(total = tot))
    without <- tc_text(d, "T-M2", tc_miss_lines(total = tot, missing_row = FALSE))
    expect_false(grepl("Missing", with, fixed = TRUE), info = paste("total", tot))
    expect_identical(with, without)
  }
})

test_that("SR1378: a subject with no group and another with a group and a missing value: the row stands and counts only the second", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tc_study(withr::local_tempdir(), "tflspec_v1/t_summary")
  f <- file.path(d, "adam", "adsl.xpt")
  adsl <- haven::read_xpt(f)
  adsl$AGEGR1[3L] <- NA_character_
  haven::write_xpt(adsl, f)
  arm <- adsl$TRT01A[3L]
  rows <- function(total) {
    x <- tc_text(d, "T-M3", tc_miss_lines(total = total))
    grep("^.*Missing", strsplit(x, "\n")[[1L]], value = TRUE)
  }
  r <- rows(FALSE)
  expect_length(r, 1L)
  # one subject (the one with a group), in its arm only; the subject with no group is not counted
  # (blanks before the 0: rtfreporter puts it under the counts from #1263 on)
  expect_match(r, "Missing[^0-9]*0.*1.\\(16[.]7\\)$")
  r <- rows(TRUE)
  expect_length(r, 1L)
  expect_match(r, "Missing[^0-9]*0.*1.+[(]16[.]7[)].*1.+[(]9[.]1[)]$")
})

test_that("SR1378: a report's own where on the subject row (added to the template's): a missing value only among the subjects it takes out gives no Missing row", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tc_study(withr::local_tempdir(), "tflspec_v1/t_summary")
  f <- file.path(d, "adam", "adsl.xpt")
  adsl <- haven::read_xpt(f)
  # (a man with a treatment group and no age group; the women have one)
  adsl$AGEGR1[adsl$SEX == "M"][1L] <- NA_character_
  haven::write_xpt(adsl, f)
  made <- function(id, where) {
    writeLines(c(paste("id:", id), "kind: table", "label: x", "template:", tc_miss_lines(),
                 if (where) c("data:", "  - id: adsl_sub", "    where: !r 'SEX == \"F\"'")),
               file.path(d, "spec", "outputs", paste0(id, ".yml")))
    x <- paste(readLines(suppressWarnings(suppressMessages(tfl_run_output(id, dir = d))), warn = FALSE), collapse = "\n")
    grepl("Missing", x, fixed = TRUE)
  }
  expect_true(made("T-M4", FALSE))
  expect_false(made("T-M5", TRUE))
})

test_that("SR1319: a subject with no value of a by variable: the group's N in each row is of the subjects that have the values of that row, and the % divide by the column's N", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tc_study(withr::local_tempdir(), "tflspec_v1/t_summary")
  a <- haven::read_xpt(file.path(d, "adam", "adsl.xpt"))
  a$AGEGR1[3] <- NA   # Placebo, F: no third value (the age group)
  a$SEX[4] <- NA      # Drug 10: no second value (the sex)
  haven::write_xpt(a, file.path(d, "adam", "adsl.xpt"))
  s <- a[a$SAFFL == "Y", ]
  nn <- function(...) { w <- list(...); sum(Reduce(`&`, lapply(names(w), function(k) !is.na(s[[k]]) & s[[k]] == w[[k]]))) }
  mk <- function(by, tot) tc_flat(tc_text(d, "T-Q1", c("  name: tflspec_v1/t_summary", "  population: SAF", paste0("  by: [", by, "]"),
                                                   paste0("  total: ", tot), "  categorical: [RACE]")))
  # two by variables: the arm's N counts the subject with no age group, the columns' N do not (they are the % denominators)
  x2 <- mk("TRT01A, AGEGR1", "false")
  expect_match(x2, "Drug10(N=5)Placebo(N=6)", fixed = TRUE)
  cells2 <- sprintf("50(N=%d)=50(N=%d)", c(nn(TRT01A = "Drug 10", AGEGR1 = "<50"), nn(TRT01A = "Placebo", AGEGR1 = "<50")),
                    c(nn(TRT01A = "Drug 10", AGEGR1 = ">=50"), nn(TRT01A = "Placebo", AGEGR1 = ">=50")))
  expect_match(x2, paste0(cells2, collapse = ""), fixed = TRUE)
  expect_equal(nn(TRT01A = "Placebo", AGEGR1 = "<50") + nn(TRT01A = "Placebo", AGEGR1 = ">=50"), 5)
  # three: the middle row counts the subjects that have the sex, whatever the age group (Placebo F: 3, not 2);
  # the subject with no sex is in no column of that row (Drug 10: F 2 and M 2 of 5)
  x3 <- mk("TRT01A, SEX, AGEGR1", "false")
  expect_match(x3, "Drug10(N=5)Placebo(N=6)", fixed = TRUE)
  mid <- sprintf("Female(N=%d)Male(N=%d)", c(nn(TRT01A = "Drug 10", SEX = "F"), nn(TRT01A = "Placebo", SEX = "F")),
                 c(nn(TRT01A = "Drug 10", SEX = "M"), nn(TRT01A = "Placebo", SEX = "M")))
  expect_match(x3, paste0(mid, collapse = ""), fixed = TRUE)
  expect_match(x3, "Female(N=3)Male(N=3)", fixed = TRUE)
  # the last row: the cells' N, the % denominators (Placebo F: one each)
  expect_match(x3, "50(N=1)=50(N=1)50(N=2)=50(N=1)", fixed = TRUE)
  expect_false(grepl("N=NA", x3, fixed = TRUE))
})

test_that("SR1319: the Total's N is of the subjects the Total column counts (a subject with no value of a by variable is in no column), the arms' N keep the group's", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tc_study(withr::local_tempdir(), "tflspec_v1/t_summary")
  suppressMessages(copy_series_templates(d, c("tflspec_v1/t_event")))
  a0 <- haven::read_xpt(file.path(d, "adam", "adsl.xpt"))
  put <- function(f) { a <- a0; f(a) -> a; haven::write_xpt(a, file.path(d, "adam", "adsl.xpt")) }
  S <- function() tc_flat
  run <- function(by, extra, tot = "true", name = "t_summary") tc_flat(tc_text(d, "T-Q2", c(paste0("  name: tflspec_v1/", name), "  population: SAF",
                                          paste0("  by: [", by, "]"), paste0("  total: ", tot), extra)))
  cat1 <- "  categorical: [RACE]"
  # nobody missing: as before (11 in the Total, the arms 5 and 6)
  put(identity)
  x <- run("TRT01A, AGEGR1", cat1)
  expect_match(x, "Drug10(N=5)Placebo(N=6)Total(N=11)", fixed = TRUE)
  # a missing third value (subject 3: Placebo, F, no age group): the Total is 10, and so is the % denominator (4 of 10)
  put(function(a) { a$AGEGR1[3] <- NA; a })
  x <- run("TRT01A, AGEGR1", cat1)
  expect_match(x, "Drug10(N=5)Placebo(N=6)Total(N=10)", fixed = TRUE)
  expect_match(x, "ASIAN1(50.0)1(33.3)1(33.3)1(50.0)4(40.0)", fixed = TRUE)
  # a missing second value (subject 4: Drug 10, no sex)
  put(function(a) { a$SEX[4] <- NA; a })
  x <- run("TRT01A, SEX", cat1)
  expect_match(x, "Drug10(N=5)Placebo(N=6)Total(N=10)", fixed = TRUE)
  # both, three by variables: 9
  put(function(a) { a$AGEGR1[3] <- NA; a$SEX[4] <- NA; a })
  x <- run("TRT01A, SEX, AGEGR1", cat1)
  expect_match(x, "Drug10(N=5)Placebo(N=6)Total(N=9)", fixed = TRUE)
  # page_by SEX, a missing age group on page F (subject 3): that page's Total is 5, page M's 5
  put(function(a) { a$AGEGR1[3] <- NA; a })
  x <- run("TRT01A, AGEGR1", cat1)
  x <- run("TRT01A, AGEGR1", c(cat1, "  page_by: SEX"))
  expect_match(tc_page_text(x, "F"), "PBO(N=3)Drugten(N=3)Total(N=5)", fixed = TRUE)
  expect_match(tc_page_text(x, "M"), "PBO(N=3)Drugten(N=2)Total(N=5)", fixed = TRUE)
  # t_event with event_count: the same Total
  x <- run("TRT01A, AGEGR1", c("  from: ADLB", "  events:", "    - {id: HI, label: A high value, where: !r ANRIND == \"HIGH\"}", "  event_count: true"), name = "t_event")
  expect_match(x, "Drug10(N=5)Placebo(N=6)Total(N=10)", fixed = TRUE)
})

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
tc_text <- function(d, id, lines, kind = "table") {
  writeLines(c(paste("id:", id), paste("kind:", kind), "label: x", "template:", lines),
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
  expect_match(r, "Missing0.*1.\\(16[.]7\\)$")
  r <- rows(TRUE)
  expect_length(r, 1L)
  expect_match(r, "Missing0.*1.+[(]16[.]7[)].*1.+[(]9[.]1[)]$")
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

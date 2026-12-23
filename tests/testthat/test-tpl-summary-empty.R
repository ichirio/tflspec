# tflspec_v1/t_summary: empty_text, the sentence in place of the rows when
# the table has no record: no subject has one (spec 3-9-14 SR1267, 3-1-13-2
# SR1278), not when the counts are all 0 (3-1-13-3 SR1279); 3-9-14-1 SR1268), and N always in
# the continuous statistics (3-9-4-1 SR0734); a rule above the sentence
# (3-9-14-2 SR1269).  The sentence alone has no column header, as in every
# report (3-1-13 SR1276); empty_text empty keeps the layout, its headers
# (3-1-13-1 SR1277).  Fictional data only.

sme_skip <- function() {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("rtfreporter")
}

# Six subjects, two arms; `death` the subjects who died (DTHFL "Y").
# `series` a folder to copy the series from (a study's older copy); NULL:
# the installed tflspec's
sme_study <- function(d, death = character(), series = NULL) {
  unlink(d, recursive = TRUE)
  dir.create(file.path(d, "adam"), recursive = TRUE)
  adsl <- data.frame(STUDYID = "FIC-1", USUBJID = paste0("S", 1:6),
                     TRT01A = rep(c("Arm A", "Arm B"), each = 3L), SAFFL = "Y",
                     AGE = c(30, 41, 52, 35, 47, 60), DTHFL = "", DTHCAUS = "",
                     stringsAsFactors = FALSE)
  adsl$DTHFL[adsl$USUBJID %in% death] <- "Y"
  adsl$DTHCAUS[adsl$USUBJID %in% death] <- "ADVERSE EVENT"
  haven::write_xpt(adsl, file.path(d, "adam", "adsl.xpt"))
  invisible(utils::capture.output(.test_study_init(d, adam = "adam", study_id = "FIC-1")))
  if (is.null(series)) copy_series_templates(d, series = "tflspec_v1")
  else copy_series_templates(d, series = "tflspec_v1", dir = series)
  d
}

# The report: `tpl` the lines under template: (after population and by),
# `data` its own data rows; its code SPEC written, its ARD and the RTF's
# text, a line a table row
sme_run <- function(d, id, tpl, data = character(), name = "t_summary",
                    codelists = c("  DTHFL:", "    - value: \"Y\"",
                                  "  DTHCAUS:", "    - value: ADVERSE EVENT",
                                  "    - value: DISEASE PROGRESSION")) {
  f <- file.path(d, "spec", "outputs", paste0(id, ".yml"))
  writeLines(c(paste0("id: ", id), "kind: table", "label: Summary",
               "codelists:", "  TRT01A:", "    - value: Arm A", "    - value: Arm B", codelists,
               "template:", paste0("  name: tflspec_v1/", name), "  population: SAF",
               "  by: [TRT01A]", tpl, if (length(data)) c("data:", data)), f)
  st <- tfl_read_study_spec(d)
  tfl_write_output(tfl_template_to_spec(tfl_read_output(f), st), f)
  st <- tfl_read_study_spec(d)
  ard <- suppressWarnings(suppressMessages(tfl_build_ard(st, dir = d, output_id = id, save = FALSE)))
  rtf <- readLines(tfl_run_output(id, dir = d), warn = FALSE)
  rows <- grep("cellx", rtf, value = TRUE)
  rows <- gsub(" +", " ", gsub("\\\\u160\\?|\\\\[a-z0-9]+|[{}]", " ", rows))
  list(ard = as.data.frame(ard), rows = trimws(rows), raw = grep("^\\\\trowd", rtf, value = TRUE))
}

sme_text <- "No observations meet the reporting criteria."
sme_has <- function(r) any(grepl(sme_text, r$rows, fixed = TRUE))
# a rule above the sentence: on its row, or on the leading blank row just
# above it
sme_ruled <- function(r) {
  i <- which(grepl(sme_text, r$raw, fixed = TRUE))[1L]
  top <- function(x) grepl("\\clbrdrt", x, fixed = TRUE)
  top(r$raw[i]) || (i > 1L && grepl("\\trgaph0", r$raw[i - 1L], fixed = TRUE) && top(r$raw[i - 1L]))
}
# an analysis's stat in the ARD, by arm
sme_stat <- function(r, id, stat, level = NULL) {
  a <- r$ard[r$ard$analysis_id == id & r$ard$stat_name == stat, ]
  if (!is.null(level)) a <- a[vapply(a$variable_level, function(v) identical(as.character(unlist(v)), level), NA), ]
  unlist(a$stat)
}

# a column header: its N
sme_hdr <- function(r) any(grepl("(N=", r$rows, fixed = TRUE))

test_that("SR1267/SR1279 case 1: no death, the code lists' rows: the subjects have records, so the table's 0 rows are shown, not the sentence; the ARD has its 0 rows", {
  sme_skip()
  d <- sme_study(file.path(tempdir(), "sme-1"))
  on.exit(unlink(d, recursive = TRUE))
  r <- sme_run(d, "S-1", c("  categorical: [DTHFL, DTHCAUS]", "  missing_row: false"))
  expect_false(sme_has(r))
  expect_true(sme_hdr(r))
  expect_true(any(grepl("^Y 0 0", r$rows)))
  expect_true(any(grepl("ADVERSE EVENT 0 0", r$rows, fixed = TRUE)))
  # (the ARD as with records: n = 0, N = the denominator, p = 0)
  expect_identical(sme_stat(r, "DTHFL", "n"), c(0L, 0L))
  expect_identical(as.numeric(sme_stat(r, "DTHFL", "N")), c(3, 3))
  expect_identical(as.numeric(sme_stat(r, "DTHFL", "p")), c(0, 0))
  expect_identical(as.numeric(sme_stat(r, "DTHCAUS", "n", "DISEASE PROGRESSION")), c(0, 0))
})

test_that("SR1269: a rule above the sentence, under the titles; the sentence one cell across", {
  sme_skip()
  skip_if_not("border_top" %in% names(formals(rtfreporter::plan_empty)),
              "rtfreporter without plan_empty(border_top = )")
  d <- sme_study(file.path(tempdir(), "sme-r"))
  on.exit(unlink(d, recursive = TRUE))
  r <- sme_run(d, "S-R", c("  categorical: [DTHFL]", "  missing_row: false", "  where: !r AGE > 200"))
  expect_true(sme_ruled(r))
  row <- r$raw[grepl(sme_text, r$raw, fixed = TRUE)]
  expect_identical(lengths(regmatches(row, gregexpr("\\cellx", row, fixed = TRUE))), 1L)
  # centred (SR1276)
  if ("align" %in% names(formals(rtfreporter::plan_empty))) {
    expect_true(grepl("\\qc", row, fixed = TRUE))
  }
  # empty_text empty: no sentence, no rule of its own
  r <- sme_run(d, "S-R2", c("  categorical: [DTHFL]", "  missing_row: false", "  where: !r AGE > 200", "  empty_text: \"\""))
  expect_false(sme_has(r))
  expect_true(sme_hdr(r))
})

test_that("SR1267 case 2/3: where leaves no subject (the header N from another row, not printed); continuous only too", {
  sme_skip()
  d <- sme_study(file.path(tempdir(), "sme-2"))
  on.exit(unlink(d, recursive = TRUE))
  # both kinds, the header N from adsl_all
  r <- sme_run(d, "S-2", c("  continuous: [AGE]", "  categorical: [DTHFL]", "  missing_row: false",
                           "  where: !r AGE > 200", "  col_header_n_data: adsl_all"),
               c("  - id: adsl_all", "    from: ADSL", "    population: SAF"))
  expect_true(sme_has(r))
  expect_false(sme_hdr(r))
  expect_false(any(grepl("AGE|Mean", r$rows)))
  expect_identical(as.numeric(sme_stat(r, "AGE", "N")), c(0, 0))
  # continuous only
  r <- sme_run(d, "S-3", c("  continuous: [AGE]", "  where: !r AGE > 200"))
  expect_true(sme_has(r))
  expect_false(sme_hdr(r))
})

test_that("SR1267 case 4: a Total column; no subject left: the sentence; subjects with no death: the table with its Total column", {
  sme_skip()
  d <- sme_study(file.path(tempdir(), "sme-4"))
  on.exit(unlink(d, recursive = TRUE))
  r <- sme_run(d, "S-4", c("  categorical: [DTHFL]", "  missing_row: false", "  total: true",
                           "  where: !r AGE > 200"))
  expect_true(sme_has(r))
  expect_false(any(grepl("Total", r$rows, fixed = TRUE)))
  expect_false(sme_hdr(r))
  r <- sme_run(d, "S-4b", c("  categorical: [DTHFL]", "  missing_row: false", "  total: true"))
  expect_false(sme_has(r))
  expect_true(any(grepl("Total", r$rows, fixed = TRUE)))
  expect_true(any(grepl("^Y 0 0 0", r$rows)))
})

test_that("SR1267 case 5: one death in one arm is the ordinary table, its 0 rows shown", {
  sme_skip()
  d <- sme_study(file.path(tempdir(), "sme-5"), death = "S1")
  on.exit(unlink(d, recursive = TRUE))
  r <- sme_run(d, "S-5", c("  categorical: [DTHFL, DTHCAUS]", "  missing_row: false"))
  expect_false(sme_has(r))
  expect_true(any(grepl("DISEASE PROGRESSION 0 0", r$rows, fixed = TRUE)))
  expect_true(any(grepl("^Y 1", r$rows)))
})

test_that("SR1279: a continuous and a categorical variable, nobody has the category: the table with both, not the sentence", {
  sme_skip()
  d <- sme_study(file.path(tempdir(), "sme-5b"))
  on.exit(unlink(d, recursive = TRUE))
  r <- sme_run(d, "S-5b", c("  continuous: [AGE]", "  categorical: [DTHFL]", "  missing_row: false"))
  expect_false(sme_has(r))
  expect_true(sme_hdr(r))
  expect_true(any(grepl("Mean", r$rows, fixed = TRUE)))
  expect_true(any(grepl("^Y 0 0", r$rows)))
})

test_that("SR1267 case 6: a variable with no code list and no value stops, saying a code list is needed", {
  sme_skip()
  d <- sme_study(file.path(tempdir(), "sme-6"))
  on.exit(unlink(d, recursive = TRUE))
  expect_error(sme_run(d, "S-6", c("  categorical: [DTHCAUS]", "  missing_row: false"),
                       codelists = character()),
               "DTHCAUS has no value in the data: give it a code list", fixed = TRUE)
})

test_that("SR1268/SR1277: empty_text empty shows the 0 rows under the headers; SR0734: N is computed when no cell prints it", {
  sme_skip()
  d <- sme_study(file.path(tempdir(), "sme-8"))
  on.exit(unlink(d, recursive = TRUE))
  r <- sme_run(d, "S-8", c("  categorical: [DTHFL]", "  missing_row: false", "  empty_text: \"\""))
  expect_false(sme_has(r))
  expect_true(any(grepl("^Y 0 0", r$rows)))
  expect_true(any(grepl("(N=3) (N=3)", r$rows, fixed = TRUE)))
  # cells with no {N}, no subject left: N in the ARD, the table empty
  r <- sme_run(d, "S-9", c("  continuous: [AGE]", "  cells: {Mean (SD): \"{mean} ({sd})\"}",
                           "  where: !r AGE > 200"))
  expect_true(sme_has(r))
  expect_identical(as.numeric(sme_stat(r, "AGE", "N")), c(0, 0))
  # one subject, cells {sd} only (sd NA): not empty
  r <- sme_run(d, "S-10", c("  continuous: [AGE]", "  cells: {SD: \"{sd}\"}",
                            "  where: !r USUBJID == \"S1\""))
  expect_false(sme_has(r))
  expect_true(any(grepl("^SD", r$rows)))
})

test_that("SR0734/SR1267: the resolved template -- N first, the default cells' statistics unchanged; the card", {
  res <- function(...) tfl_template_resolve(list(id = "X", kind = "table", template = c(list(
    name = "tflspec_v1/t_summary", population = "SAF", by = "TRT01A", continuous = "AGE"), list(...))))
  stats_of <- function(r) {
    a <- r$ard$analyses
    unlist(a[[match("AGE", vapply(a, function(x) x$id, ""))]]$statistics)
  }
  expect_identical(stats_of(res()), c("N", "mean", "sd", "median", "min", "max"))
  expect_identical(stats_of(res(cells = list(`Mean (SD)` = "{mean} ({sd})"))), c("N", "mean", "sd"))
  card <- function(r) Filter(function(i) identical(i$fn, "plan_empty"), r$content)
  e <- card(res())
  expect_length(e, 1L)
  expect_identical(e[[1L]]$args[c("text", "when", "position")],
                   list(text = sme_text, when = tfl_r("records_none(ard)"), position = "replace"))
  expect_length(card(res(empty_text = "")), 0L)
  expect_length(card(res(empty_text = tfl_unset())), 0L)
  # (the sentence is the series' empty_text, as in t_hierarchy and l_records)
  expect_identical(attr(res(), "origins")[["empty_text"]], "series")
})

test_that("SR1267 case 7: t_dm_baseline has the sentence; a study's older copy without empty_text is as before", {
  r <- tfl_template_resolve(list(id = "X", kind = "table", template = list(
    name = "tflspec_v1/t_dm_baseline", categorical = "SEX")))
  e <- Filter(function(i) identical(i$fn, "plan_empty"), r$content)
  expect_identical(e[[1L]]$args$text, sme_text)
  sme_skip()
  # (a study whose copy of the series was made before empty_text: the
  # installed series, its t_summary.yml the one before)
  old <- test_path("fixtures", "t_summary-before-empty-text.yml")
  expect_false(any(grepl("empty_text", readLines(old))))
  d <- sme_study(file.path(tempdir(), "sme-7"))
  on.exit(unlink(d, recursive = TRUE))
  file.copy(old, file.path(d, "spec", "series", "tflspec_v1", "templates", "t_summary.yml"),
            overwrite = TRUE)
  r <- sme_run(d, "S-7", c("  categorical: [DTHFL]", "  missing_row: false"))
  expect_false(sme_has(r))
  expect_true(any(grepl("^Y 0 0", r$rows)))
  r <- sme_run(d, "S-7B", c("  categorical: [DTHFL]", "  missing_row: false"), name = "t_dm_baseline")
  expect_false(sme_has(r))
})

# SR1378: the Missing row only where a value is missing (over the table);
# a code list or factor that has the level itself keeps it, with 0, and one
# row when values are missing too.  The ARD (the preview) and the RTF (the
# program's table) say the same.
sme_levels <- function(r, id = "DTHFL") {
  a <- r$ard[r$ard$analysis_id == id & r$ard$stat_name == "n", ]
  lv <- vapply(a$variable_level, function(v) as.character(unlist(v))[1L], "")
  stats::setNames(vapply(a$stat, function(s) as.numeric(unlist(s))[1L], 0), paste(lv, a$group1_level %||% ""))
}

test_that("SR1378: no Missing row when no value is missing; the code list's own Missing level stays, once, in the ARD and in the table", {
  sme_skip()
  all_dead <- paste0("S", 1:6)
  d <- sme_study(file.path(tempdir(), "sme-m1"), death = all_dead)
  on.exit(unlink(d, recursive = TRUE))
  # nothing missing, the code list has no Missing: no Missing row
  r <- sme_run(d, "M-1", c("  categorical: [DTHFL]", "  missing_row: true"),
               codelists = c("  DTHFL:", "    - value: \"Y\"", "    - value: \"N\""))
  expect_false(any(grepl("Missing", names(sme_levels(r)))))
  expect_false(any(grepl("^Missing", r$rows)))
  # nothing missing, the code list has Missing itself: the level stays, 0
  cl <- c("  DTHFL:", "    - value: \"Y\"", "    - value: Missing")
  r <- sme_run(d, "M-2", c("  categorical: [DTHFL]", "  missing_row: true"), codelists = cl)
  m <- sme_levels(r)
  expect_identical(unname(m[grepl("^Missing", names(m))]), c(0, 0))
  expect_true(any(grepl("^Missing 0 0", r$rows)))
  # the same under the label the user gives
  cl <- c("  DTHFL:", "    - value: \"Y\"", "    - value: Unknown")
  r <- sme_run(d, "M-3", c("  categorical: [DTHFL]", "  missing_row: true", "  missing_label: Unknown"),
               codelists = cl)
  expect_true(any(grepl("^Unknown 0 0", r$rows)))
  expect_false(any(grepl("^Missing", r$rows)))
  # values missing too (a blank is missing): one such row, with the counts
  d2 <- sme_study(file.path(tempdir(), "sme-m2"), death = c("S1", "S2"))
  on.exit(unlink(d2, recursive = TRUE), add = TRUE)
  cl <- c("  DTHFL:", "    - value: \"Y\"", "    - value: Missing")
  r <- sme_run(d2, "M-4", c("  categorical: [DTHFL]", "  missing_row: true"), codelists = cl)
  m <- sme_levels(r)
  expect_identical(sum(grepl("^Missing", names(m))), 2L)
  expect_identical(sum(grepl("^Missing", r$rows)), 1L)
  expect_identical(sort(unname(m[grepl("^Missing", names(m))])), c(1, 3))
  # nothing missing and no code list: no row, as with missing_row: false
  r <- sme_run(d, "M-5", c("  categorical: [DTHFL]", "  missing_row: true"), codelists = character())
  expect_false(any(grepl("^Missing", r$rows)))
})

# SR1378 again: a factor (no code list) that has the missing row's level
# itself keeps it, with 0; every other level no record has goes, as before.
# The label is the item's (missing_label), not a fixed "Missing".
sme_study_factor <- function(d, lv) {
  unlink(d, recursive = TRUE)
  dir.create(file.path(d, "adam"), recursive = TRUE)
  adsl <- data.frame(STUDYID = "FIC-1", USUBJID = paste0("S", 1:6),
                     TRT01A = rep(c("Arm A", "Arm B"), each = 3L), SAFFL = "Y",
                     AGE = c(30, 41, 52, 35, 47, 60), stringsAsFactors = FALSE)
  adsl$DTHFL <- factor(rep("Y", 6L), levels = lv)
  saveRDS(adsl, file.path(d, "adam", "adsl.rds"))
  invisible(utils::capture.output(.test_study_init(d, adam = "adam", study_id = "FIC-1")))
  copy_series_templates(d, series = "tflspec_v1")
  d
}

test_that("SR1378: a factor's own missing-row level stays with 0 (the item's label); other empty levels go; missing_row false is as before", {
  sme_skip()
  d <- sme_study_factor(file.path(tempdir(), "sme-f1"), c("Y", "N", "Missing"))
  on.exit(unlink(d, recursive = TRUE))
  none <- c("  DTHFL:", "    - value: \"Y\"")
  # (a factor with no code list: the report's list says nothing of it)
  r <- sme_run(d, "F-1", c("  categorical: [DTHFL]", "  missing_row: true"), codelists = character())
  expect_true(any(grepl("^Missing 0 0", r$rows)))
  expect_false(any(grepl("^N ", r$rows)))
  # the program says what it keeps
  prog <- paste(suppressMessages(tfl_ard_code(tfl_read_study_spec(d), output_id = "F-1", save = FALSE)), collapse = "\n")
  expect_match(prog, "drop_unused_levels(.x, \"Missing\")", fixed = TRUE)
  # missing_row off: today's behaviour, every level no record has goes, Missing too
  r <- sme_run(d, "F-2", c("  categorical: [DTHFL]", "  missing_row: false"), codelists = character())
  expect_false(any(grepl("^Missing", r$rows)))
  expect_false(any(grepl("^N ", r$rows)))
  prog <- paste(suppressMessages(tfl_ard_code(tfl_read_study_spec(d), output_id = "F-2", save = FALSE)), collapse = "\n")
  expect_match(prog, "droplevels", fixed = TRUE)
  expect_false(grepl("drop_unused_levels", prog, fixed = TRUE))
  # the item's own label
  d2 <- sme_study_factor(file.path(tempdir(), "sme-f2"), c("Y", "N", "Unknown"))
  on.exit(unlink(d2, recursive = TRUE), add = TRUE)
  r <- sme_run(d2, "F-3", c("  categorical: [DTHFL]", "  missing_row: true", "  missing_label: Unknown"),
               codelists = character())
  expect_true(any(grepl("^Unknown 0 0", r$rows)))
  expect_false(any(grepl("^N ", r$rows)))
})

test_that("drop_unused_levels(): the levels no value has go, except the ones kept", {
  e <- new.env()
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = e)
  f <- factor(c("a", "a"), levels = c("a", "b", "Missing"))
  expect_identical(levels(e$drop_unused_levels(f)), "a")
  expect_identical(levels(e$drop_unused_levels(f, "Missing")), c("a", "Missing"))
  expect_identical(levels(e$drop_unused_levels(f, "Absent")), "a")
  o <- factor(c("b", NA), levels = c("a", "b"), ordered = TRUE)
  expect_identical(e$drop_unused_levels(o), droplevels(o))
  expect_identical(e$drop_unused_levels("x", "Missing"), "x")
})

test_that("sample_dm_ard_rows() and sample_shift_ard() keep a factor's own missing level, with 0 (SR1378)", {
  sme_skip()
  e <- new.env(parent = globalenv())
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = e)
  for (f in c("sample_dm_ard_rows.R", "sample_shift_ard.R")) {
    sys.source(system.file("series", "tflspec_v1", "R", f, package = "tflspec"), envir = e)
  }
  d <- data.frame(ARM = c("A", "B", "A"), SEX = factor(c("M", "F", "M"), levels = c("M", "F", "Missing", "U")))
  defs <- data.frame(analysis_id = "SEX", variable = "SEX", type = "categorical", statistics = NA,
                     format = NA, label = NA, order = NA)
  lv <- function(a) unique(as.character(unlist(a$variable_level[a$variable == "SEX"])))
  expect_identical(lv(e$sample_dm_ard_rows(d, by = ARM, defs = defs, missing = TRUE)), c("M", "F", "Missing"))
  expect_identical(lv(e$sample_dm_ard_rows(d, by = ARM, defs = defs, missing = FALSE)), c("M", "F"))
  expect_identical(lv(e$sample_dm_ard_rows(d, by = ARM, defs = defs, missing = TRUE, missing_text = "U")), c("M", "F", "U"))
  s <- data.frame(ARM = c("A", "B"), PARAMCD = "ALT",
                  BNRIND = factor(c("NORMAL", "HIGH"), levels = c("NORMAL", "HIGH", "Missing", "LOW")),
                  ANRIND = factor(c("NORMAL", "NORMAL"), levels = c("NORMAL", "HIGH", "Missing", "LOW")))
  sd <- data.frame(analysis_id = "ALT", param = "ALT", where = NA, label = NA, order = NA)
  a <- e$sample_shift_ard(s, by = ARM, defs = sd, baseline_total = FALSE)
  lvs <- unique(as.character(unlist(a$variable_level[a$variable == "BNRIND"])))
  expect_true("Missing" %in% lvs)
  expect_false("LOW" %in% lvs)
  a <- e$sample_shift_ard(s, by = ARM, defs = sd, baseline_total = FALSE, missing = FALSE)
  expect_false("Missing" %in% unique(as.character(unlist(a$variable_level[a$variable == "BNRIND"]))))
})

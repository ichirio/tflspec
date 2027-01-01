# tflspec_v1/t_listing_summary: the series base template for a
# listing of one value a subject and a variable's values across, with their
# summary under the same columns, a page a group (and analyte).  Fictional
# data only: the package's sample ADSL and a small ADPP made here.

lsb_skip <- function() {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("rtfreporter")
}

# A fictional ADPP: 12 safety subjects of the sample ADSL, one analyte
# (DRUGX), three PK parameters; one CMAX value missing
lsb_adpp <- function() {
  sl <- tflspec::adsl
  sl <- sl[sl$SAFFL %in% "Y", ][seq_len(12L), ]
  base <- c(CMAX = 12.3, AUCLST = 981.2, TMAX = 1.5)
  k <- seq_len(nrow(sl))
  pp <- do.call(rbind, lapply(names(base), function(p) data.frame(
    STUDYID = sl$STUDYID, USUBJID = sl$USUBJID, PARCAT1 = "DRUGX", PARAMCD = p,
    AVAL = round(base[[p]] * (1 + ((k * 7L) %% 11L - 5L) / 20), 4L),
    stringsAsFactors = FALSE)))
  pp$AVAL[pp$PARAMCD == "CMAX"][2L] <- NA
  pp
}

# A study of the sample ADSL and the ADPP, the sample-01 copy of the series
# (its page and cards, fixtures/twin/series/)
lsb_study <- function(d) {
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in list(list("adsl", tflspec::adsl), list("adpp", lsb_adpp()))) {
    haven::write_xpt(tflspec:::.ai_chr(x[[2L]]), file.path(d, "adam", paste0(x[[1L]], ".xpt")))
  }
  .test_study_init(d, adam = "adam", study_id = "LSB-1")
  # (a report reads the study's copy of its template: helper-series-copy.R)
  copy_series_templates(d, series = "tflspec_v1", dir = test_path("fixtures", "twin", "series"))
  d
}

# A report of the template: `tpl` the lines under `template:` (after its name)
lsb_report <- function(id, tpl, more = character()) {
  c(paste0("id: ", id), "kind: table", "label: PK parameters by subject",
    "template:", "  name: tflspec_v1/t_listing_summary", "  population: SAF", tpl, more)
}

op_env_lsb <- function() {
  e <- new.env()
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = e)
  e
}

lsb_tpl <- c("  from: ADPP", "  by: [TRT01A]", "  param_var: PARCAT1", "  across: PARAMCD")

# The report written to the study, as its code SPEC; its ARD and RTF
lsb_run <- function(d, id, lines, rtf = TRUE) {
  f <- file.path(d, "spec", "outputs", paste0(id, ".yml"))
  writeLines(lines, f)
  st <- tfl_read_study_spec(d)
  tfl_write_output(tfl_template_to_spec(tfl_read_output(f), st), f)
  st <- tfl_read_study_spec(d)
  ard <- suppressMessages(tfl_build_ard(st, dir = d, output_id = id, save = FALSE))
  list(ard = as.data.frame(ard), rtf = if (rtf) tfl_run_output(id, dir = d))
}

# An ARD's list cell as text ("" for none)
lsb_chr <- function(v) {
  vapply(v, function(x) if (is.null(x) || !length(x) || is.na(x[[1L]])) "" else
    as.character(x[[1L]]), "")
}

test_that("SR1100 SR1102 SR1104 SR1106 SR1107 SR1108 SR1111 SR1130 t_listing_summary: resolves to a listing, its summary part and the ARD item", {
  res <- function(...) {
    tfl_template_resolve(list(id = "X", kind = "table", template = list(
      name = "tflspec_v1/t_listing_summary", population = "SAF", from = "ADPP",
      by = "TRT01A", across = "PARAMCD", ...)))
  }
  r <- res(param_var = "PARCAT1")
  an <- r$ard$analyses
  expect_length(an, 1L)
  expect_identical(an[[1L]]$method, "continuous")
  expect_identical(as.character(unlist(an[[1L]]$by)), c("TRT01A", "PARCAT1", "PARAMCD"))
  expect_identical(as.character(unlist(an[[1L]]$variables)), "AVAL")
  expect_identical(an[[1L]]$analysis_per, "PARCAT1")
  fns <- vapply(r$content, function(i) i$fn, "")
  # (the listing reads rec_sub's records: the first card, rework, is the data map)
  expect_true("dataset" %in% c(r$data$source, r$ard$data$source))
  expect_identical(fns[1:3], c("table_plan", "plan_levels", "plan_cells"))
  expect_true("plan_append" %in% fns)
  expect_true("summary" %in% vapply(r$content, function(i) i$id %||% "", ""))
  expect_true(all(c("plan_stub", "plan_blanks", "plan_col_header", "plan_paginate_rows",
                    "plan_columns") %in% fns))
  # no param_var: one analysis, SUMM; the pages by the groups alone
  r <- res()
  expect_identical(r$ard$analyses[[1L]]$id, "SUMM")
  expect_null(r$ard$analyses[[1L]]$analysis_per)
  expect_identical(as.character(unlist(r$ard$analyses[[1L]]$by)), c("TRT01A", "PARAMCD"))
  # where and subject_where (SR1103): the data rows' where
  r <- res(where = tfl_r('ANL01FL == "Y"'), subject_where = tfl_r("AGE >= 65"))
  wh <- function(id) {
    d <- Filter(function(x) identical(x$id, id), r$ard$analysis_data)[[1L]]
    as.character(unlist(d$where))
  }
  expect_match(wh("rec_sub"), 'ANL01FL == "Y"', fixed = TRUE)
  expect_match(wh("adsl_sub"), "AGE >= 65", fixed = TRUE)
  # value_cell, na and the header (SR1117, SR1125)
  r <- res(value_cell = "<{value}>", na = "-", col_header = list(
    list(line = "1", cols = "row_label", text = "Subject"), list(line = "1", cols = ".values", span = "each", text = "{col}")))
  cl <- Filter(function(i) identical(i$fn, "plan_cells"), r$content)[[1L]]
  expect_identical(cl$args$default, "<{value}>")
  expect_identical(cl$args$na, "-")
  hd <- Filter(function(i) identical(i$fn, "plan_col_header"), r$content)[[1L]]
  expect_match(paste(unlist(hd$args), collapse = " "), "Subject", fixed = TRUE)
  # required: population, from, by, across (SR1130)
  base <- list(name = "tflspec_v1/t_listing_summary", population = "SAF", from = "ADPP",
               by = "TRT01A", across = "PARAMCD")
  for (a in c("population", "from", "by", "across")) {
    expect_error(tfl_template_resolve(list(id = "X", kind = "table", template = base[names(base) != a])),
                 paste0("t_listing_summary needs ", a), fixed = TRUE, info = a)
  }
})

test_that("SR1119 SR1122 t_listing_summary: the ARD by analyte, a parameter's own formats, the RTF's two parts", {
  lsb_skip()
  d <- lsb_study(file.path(tempdir(), "lsb-main"))
  on.exit(unlink(d, recursive = TRUE))
  fm <- "  formats: {N: 0, mean: 2, sd: 3, median: 2, min: 2, max: 2, AUCLST: {mean: 4s, sd: 1}}"
  r <- lsb_run(d, "P-1", lsb_report("P-1", c(lsb_tpl, fm)))
  a <- r$ard
  # an analysis an analyte
  expect_identical(unique(as.character(a$analysis_id)), "DRUGX")
  par <- lsb_chr(a$group3_level)
  pick <- function(p, s) a[par == p & a$stat_name == s, ]
  # the parameter's own: AUCLST's mean in 4 significant digits, its sd 1 decimal
  m <- pick("AUCLST", "mean")
  expect_gt(nrow(m), 0L)
  expect_identical(unlist(m$stat_fmt), rtfreporter::fmt_signif(unlist(m$stat), 4L))
  s <- pick("AUCLST", "sd")
  expect_identical(unlist(s$stat_fmt), vapply(s$stat, cards::label_round(1L), ""))
  # the other parameters: the statistics' formats
  for (p in c("CMAX", "TMAX")) {
    m <- pick(p, "mean")
    expect_identical(unlist(m$stat_fmt), vapply(m$stat, cards::label_round(2L), ""), info = p)
    s <- pick(p, "sd")
    expect_identical(unlist(s$stat_fmt), vapply(s$stat, cards::label_round(3L), ""), info = p)
  }
  # the missing CMAX value is not counted
  n <- pick("CMAX", "N")
  expect_identical(sum(unlist(n$stat)), 11L)
  # the RTF: the listing (a row a subject) and the summary under it
  txt <- paste(readLines(r$rtf, warn = FALSE), collapse = "\n")
  ids <- as.character(lsb_adpp()$USUBJID[1:3])
  for (id in ids) expect_match(txt, id, fixed = TRUE)
  expect_match(txt, "Summary Statistics", fixed = TRUE)
  expect_match(txt, "Mean (SD)", fixed = TRUE)
  expect_match(txt, "Min, Max", fixed = TRUE)
  expect_match(txt, "DRUGX", fixed = TRUE)
  expect_match(txt, "AUCLST", fixed = TRUE)
})

test_that("SR1109 t_listing_summary: the ARD computes the statistics the cells name, then statistics", {
  res <- function(...) {
    tfl_template_resolve(list(id = "X", kind = "table", template = list(
      name = "tflspec_v1/t_listing_summary", population = "SAF", from = "ADPP",
      by = "TRT01A", across = "PARAMCD", ...)))
  }
  st <- function(r) as.character(unlist(r$ard$analyses[[1L]]$statistics))
  # no default: the default cells' six
  expect_identical(st(res()), c("N", "mean", "sd", "median", "min", "max"))
  # a report's own cells: only theirs; statistics adds, each once
  cl <- list(n = "{N}", Mean = "{mean}")
  expect_identical(st(res(cells = cl)), c("N", "mean"))
  expect_identical(st(res(cells = cl, statistics = list("sd", "N"))), c("N", "mean", "sd"))
})

test_that("t_listing_summary: a report's id: summary card replaces the summary part (SR1112)", {
  lsb_skip()
  d <- lsb_study(file.path(tempdir(), "lsb-part"))
  on.exit(unlink(d, recursive = TRUE))
  part <- c("content:", "  - plan_append:", "      name: summary", "      data: {source: ard}",
            "      content:", "        - normalize_ard: {}",
            "        - table_plan: {cols: PARAMCD, rows: {block: !r '~ \"Statistics\"'}}",
            "        - plan_cells: {continuous: {n: \"{N}\"}}",
            "    id: summary")
  r <- suppressMessages(lsb_run(d, "P-2", lsb_report("P-2", lsb_tpl, part)))
  txt <- paste(readLines(r$rtf, warn = FALSE), collapse = "\n")
  expect_match(txt, "Statistics", fixed = TRUE)
  expect_false(grepl("Summary Statistics", txt, fixed = TRUE))
  expect_false(grepl("Median", txt, fixed = TRUE))
})

# Where each text first is in `txt` (a row's or a heading's order)
lsb_at <- function(txt, x) vapply(x, function(v) regexpr(v, txt, fixed = TRUE)[[1L]], 1L, USE.NAMES = FALSE)

test_that("t_listing_summary: a code list's columns in its order, a parameter's own formats with it (SR1113, SR1115, SR1120, SR1124)", {
  lsb_skip()
  d <- lsb_study(file.path(tempdir(), "lsb-cl"))
  on.exit(unlink(d, recursive = TRUE))
  cl <- c("codelists:", "  PARAMCD: [{value: TMAX}, {value: CMAX}, {value: AUCLST}]")
  tpl <- c(lsb_tpl, "  formats: {N: 0, mean: 2, sd: 3, median: 2, min: 2, max: 2, AUCLST: {mean: 4s}}",
           "  subject_vars: [AGE]", "  subject: '{USUBJID}/{AGE}'", "  page_heading: 'Analyte: {PARCAT1} / {TRT01A}'")
  r <- lsb_run(d, "P-3", lsb_report("P-3", tpl, cl))
  txt <- paste(readLines(r$rtf, warn = FALSE), collapse = "\n")
  at <- lsb_at(txt, c("TMAX", "CMAX", "AUCLST"))
  expect_true(all(at > 0L))
  expect_false(is.unsorted(at))
  par <- lsb_chr(r$ard$group3_level)
  # the parameter's own formats, its level a factor's
  m <- r$ard[par == "AUCLST" & r$ard$stat_name == "mean", ]
  expect_identical(unlist(m$stat_fmt), rtfreporter::fmt_signif(unlist(m$stat), 4L))
  # the row's heading with an ADSL variable (SR1113), the page's name (SR1124)
  one <- lsb_adpp()$USUBJID[1L]
  age <- tflspec::adsl$AGE[match(one, tflspec::adsl$USUBJID)]
  expect_match(txt, paste0(one, "/", age), fixed = TRUE)
  expect_match(txt, "Analyte: DRUGX / ", fixed = TRUE)
})

test_that("t_listing_summary: one page column, its name by the column's, printed once (SR1124)", {
  lsb_skip()
  d <- lsb_study(file.path(tempdir(), "lsb-one"))
  on.exit(unlink(d, recursive = TRUE))
  tpl <- c("  from: ADPP", "  by: [TRT01A]", "  across: PARAMCD", "  page_heading: 'Arm: {TRT01A}'")
  r <- lsb_run(d, "P-5", lsb_report("P-5", tpl))
  txt <- paste(readLines(r$rtf, warn = FALSE), collapse = "\n")
  arm <- unique(tflspec::adsl$TRT01A[match(lsb_adpp()$USUBJID, tflspec::adsl$USUBJID)])
  n <- vapply(paste("Arm:", arm), function(x) lengths(regmatches(txt, gregexpr(x, txt, fixed = TRUE))), 1L)
  expect_true(all(n == 1L))
})

test_that("t_listing_summary: no code list, the columns and the rows in the data's order, then the cells' (SR1114, SR1116, SR1118)", {
  lsb_skip()
  d <- lsb_study(file.path(tempdir(), "lsb-order"))
  on.exit(unlink(d, recursive = TRUE))
  r <- lsb_run(d, "P-4", lsb_report("P-4", lsb_tpl))
  txt <- paste(readLines(r$rtf, warn = FALSE), collapse = "\n")
  expect_false(is.unsorted(lsb_at(txt, c("CMAX", "AUCLST", "TMAX"))))
  sl <- tflspec::adsl
  sl <- sl[match(unique(lsb_adpp()$USUBJID), sl$USUBJID), ]
  g <- sl$USUBJID[sl$TRT01A == sl$TRT01A[1L]]
  expect_false(is.unsorted(lsb_at(txt, as.character(g))))
  expect_false(is.unsorted(lsb_at(txt, c(as.character(g[length(g)]), "Summary Statistics", "Mean (SD)",
                                         "Median", "Min, Max"))))
})

test_that("t_listing_summary: analysis_ids, decimal_align, split_at and max_rows (SR1105, SR1126, SR1127, SR1128)", {
  res <- function(...) {
    tfl_template_resolve(list(id = "X", kind = "table", template = list(
      name = "tflspec_v1/t_listing_summary", population = "SAF", from = "ADPP",
      by = "TRT01A", across = "PARAMCD", param_var = "PARCAT1", ...)))
  }
  item <- function(r, fn) {
    hit <- Filter(function(i) identical(i$fn, fn), r$content)
    if (length(hit)) hit[[1L]]$args
  }
  r <- res()
  expect_identical(item(r, "plan_columns")$decimal, ".values")
  expect_null(item(r, "plan_paginate_cols"))
  r <- res(analysis_ids = list(DRUGX = "PK_X"), decimal_align = FALSE, split_at = "TMAX", max_rows = 12)
  expect_match(r$ard$analyses[[1L]]$analysis_per, "DRUGX=PK_X", fixed = TRUE)
  expect_null(item(r, "plan_columns"))
  expect_identical(item(r, "plan_paginate_cols")$at, "TMAX")
  expect_equal(item(r, "plan_paginate_rows")$max_rows, 12)
})

test_that("t_listing_summary: a code list's value no record has is a column, empty; a narrowed list is not (SR1115)", {
  lsb_skip()
  d <- lsb_study(file.path(tempdir(), "lsb-cl"))
  on.exit(unlink(d, recursive = TRUE))
  cl <- c("codelists:", "  PARAMCD: [{value: TMAX}, {value: CMAX}, {value: AUCLST}, {value: CLAST}]")
  cols <- function(txt) vapply(c("TMAX", "CMAX", "AUCLST", "CLAST"), function(v) grepl(v, txt, fixed = TRUE), NA)
  rtf <- function(id, tpl = lsb_tpl, more = character()) {
    paste(readLines(lsb_run(d, id, lsb_report(id, tpl, more))$rtf, warn = FALSE), collapse = "\n")
  }
  # CLAST has no record: its column is there, last, in the list's place
  txt <- rtf("LS-1", more = cl)
  expect_true(all(cols(txt)))
  at <- vapply(c("TMAX", "CMAX", "AUCLST", "CLAST"), function(v) regexpr(v, txt, fixed = TRUE)[[1L]], 1L)
  expect_false(is.unsorted(at))
  # a list narrowed by the report's `where` does not bring back the values it left out
  where <- "  where: !r PARAMCD %in% c(\"TMAX\", \"CMAX\")"
  expect_identical(unname(cols(rtf("LS-2", c(lsb_tpl, where), cl))), c(TRUE, TRUE, FALSE, FALSE))
  # no code list: the values the data has, as before
  expect_identical(unname(cols(rtf("LS-3"))), c(TRUE, TRUE, TRUE, FALSE))
  # the program and the preview have the same plan
  st <- tfl_read_study_spec(d)
  code <- paste(tfl_content_code(tfl_resolve_output(tfl_read_outputs(d)[["LS-2"]], st)), collapse = "\n")
  expect_match(code, "plan_levels(PARAMCD = listed_levels(data[[\"PARAMCD\"]]))", fixed = TRUE)
  expect_match(paste(tfl_data_code("LS-2", st)$data, collapse = "\n"),
               "set_levels(PARAMCD = intersect(cl_paramcd, c(\"TMAX\", \"CMAX\")))", fixed = TRUE)
})

test_that("SR1529 t_listing_summary: a second record with a value in a cell stops, equal or not, without a subject's ID; the check says it before", {
  lsb_skip()
  d <- lsb_study(withr::local_tempdir())
  base <- lsb_adpp()
  put <- function(x) haven::write_xpt(tflspec:::.ai_chr(x), file.path(d, "adam", "adpp.xpt"))
  again <- function(p, i, by = 0) {
    x <- base[which(base$PARAMCD == p)[i], ]
    x$AVAL <- x$AVAL + by
    x
  }
  stops <- function(tpl = lsb_tpl) tryCatch({
    lsb_run(d, "L-1", lsb_report("L-1", tpl), rtf = FALSE)
    "made"
  }, error = conditionMessage)
  says <- function() {
    ck <- suppressMessages(suppressWarnings(tfl_check_spec(d)))
    unique(ck$message[grepl("counts records, not subjects", ck$message)])
  }
  one <- lsb_run(d, "L-1", lsb_report("L-1", lsb_tpl), rtf = FALSE)$ard
  expect_length(says(), 0L)
  # the same value twice (a repeat reading, a value carried forward), then another value
  for (by in c(0, 1)) {
    put(rbind(base, again("CMAX", 5L, by)))
    m <- stops()
    expect_match(m, paste0("1 subject has more than one record with a value in one column of PARAMCD (CMAX: 1 subject).  The listing ",
                           "shows an equal value once and its summary would count each record: give a condition in `where`"), fixed = TRUE)
    expect_no_match(m, substr(base$USUBJID[1L], 1L, 10L), fixed = TRUE)
    expect_match(says(), "PARAMCD=CMAX has 7 records of 6 subjects", fixed = TRUE)
  }
  put(rbind(base, again("CMAX", c(1L, 5L)), again("TMAX", 5L), again("AUCLST", 3L)))
  expect_match(stops(), "3 subjects have more than one record .* \\(CMAX: 2 subjects, ")
  # a condition that picks one record; records without a value do no harm
  x <- transform(rbind(base, again("CMAX", 5L)), ANL01FL = c(rep("Y", nrow(base)), ""))
  put(x)
  expect_identical(stops(c(lsb_tpl, "  where: !r ANL01FL == \"Y\"")), "made")
  expect_length(says(), 0L)
  put(rbind(base, again("CMAX", c(2L, 2L))))
  r <- lsb_run(d, "L-1", lsb_report("L-1", lsb_tpl), rtf = FALSE)$ard
  num <- function(a) unlist(a$stat[a$stat_name %in% c("N", "mean", "sd")])
  expect_equal(num(r), num(one))
})

test_that("SR1529 one_value_each(): a cell is a row's, a page's and a column's; another period, a missing value or another row is no second record", {
  f <- op_env_lsb()$one_value_each
  x <- data.frame(USUBJID = c("S1", "S1", "S2"), TRTA = c("A", "B", "A"), VISIT = "1", P = "CMAX", AVAL = c(1, 1, 2))
  expect_identical(f(x, "AVAL", "P", by = "TRTA"), x)
  expect_error(f(x, "AVAL", "P"), "1 subject has more than one record with a value in one column of P (CMAX: 1 subject)", fixed = TRUE)
  x$TRTA <- "A"
  x$VISIT <- c("1", "2", "1")
  # (a row for each visit: the row's text has it)
  expect_identical(f(x, "AVAL", "P", by = "TRTA", row = c("USUBJID", "VISIT")), x)
  x$VISIT <- "1"
  x$AVAL[2] <- NA
  expect_identical(f(x, "AVAL", "P", by = "TRTA"), x)
  many <- expand.grid(USUBJID = c("S1", "S2"), P = paste0("P", 1:5), N = 1:2)
  expect_error(f(transform(many, AVAL = 1), "AVAL", "P"), "2 subjects have .*P1: 2 subjects, P2: 2 subjects, P3: 2 subjects, and 2 more columns")
})

test_that("SR1529 the check of several records a subject reads past the steps that change no record", {
  f <- tflspec:::.nsub_then
  expect_identical(f("drop_no_group(c(\"TRTA\"))"), list("TRTA"))
  expect_identical(f("drop_no_group(c(\"TRTA\", \"SEX\")) |> one_value_each(\"AVAL\", \"P\", by = c(\"TRTA\"))"), list(c("TRTA", "SEX")))
  expect_identical(f("dplyr::mutate(X = 1)"), list())
  expect_identical(f(character()), list())
  for (t in c("dplyr::filter(X == 1)", "dplyr::filter(X == 1) |> drop_no_group(c(\"TRTA\"))", "drop_no_group(c(\"TRTA\")) |> dplyr::distinct(USUBJID)",
              "drop_no_group(my_groups)", "drop_no_group(")) expect_null(f(t), info = t)
})

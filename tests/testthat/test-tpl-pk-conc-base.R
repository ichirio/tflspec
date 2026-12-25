# tflspec_v1/t_pk_conc: the series base template for PK
# concentrations, one row a subject and the time points across, their
# summary statistics below, a page an analyte and group.  Fictional data
# only: the package's sample ADSL and the fictional ADPC of helper-pk.R.

pkb_skip <- function() {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("rtfreporter")
}

# The sample ADSL with a PK flag (the series' population_pk, PK: PKFL)
pkb_adsl <- function() {
  sl <- tflspec::adsl
  sl$PKFL <- sl$SAFFL
  sl
}

# A study of the sample ADSL and the fictional ADPC (PKFL: the set PK)
pkb_study <- function(d) {
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in list(list("adsl", pkb_adsl()), list("adpc", pk_adpc(tflspec::adsl)))) {
    haven::write_xpt(tflspec:::.ai_chr(x[[2L]]), file.path(d, "adam", paste0(x[[1L]], ".xpt")))
  }
  .test_study_init(d, adam = "adam", study_id = "PKB-1")
  # (a report reads the study's copy of its template: helper-series-copy.R)
  invisible(copy_series_templates(d, "tflspec_v1/t_pk_conc"))
  d
}

# The report's code list of the time points (their order)
pkb_codelist <- c("codelists:",
                  paste0("  ATPT: [", paste0("{value: ", pk_times, "}", collapse = ", "), "]"))

# A report of the template: `tpl` the lines under `template:` (after its
# name), `more` the report's other lines
pkb_report <- function(id, tpl, more = character()) {
  c(paste0("id: ", id), "kind: table", "label: PK concentrations",
    "template:", "  name: tflspec_v1/t_pk_conc", "  by: [TRT01A]", tpl,
    pkb_codelist, more)
}

# The report written to the study, as its code SPEC; its ARD and RTF text
pkb_run <- function(d, id, lines) {
  f <- file.path(d, "spec", "outputs", paste0(id, ".yml"))
  writeLines(lines, f)
  st <- tfl_read_study_spec(d)
  tfl_write_output(tfl_template_to_spec(tfl_read_output(f), st), f)
  st <- tfl_read_study_spec(d)
  ard <- suppressMessages(tfl_build_ard(st, dir = d, output_id = id, save = FALSE))
  rtf <- suppressMessages(tfl_run_output(id, dir = d))
  list(ard = as.data.frame(ard), txt = paste(readLines(rtf, warn = FALSE), collapse = "\n"))
}

# A value with n significant digits, as the RTF prints it
pkb_sig <- function(x, n) formatC(signif(x, n), digits = n, format = "fg", flag = "#")

test_that("SR1131 SR1135 SR1137 SR1151 SR1152 t_pk_conc: the listing with BLQ, the summary's significant digits, a page a group", {
  pkb_skip()
  d <- pkb_study(file.path(tempdir(), "pkb-main"))
  on.exit(unlink(d, recursive = TRUE))
  r <- pkb_run(d, "PK-1", pkb_report("PK-1", c("  blq: !r BLQFL == \"Y\"",
                                               "  decimal_align: false")))
  # an analysis an analyte; no BIGN
  expect_identical(unique(as.character(r$ard$analysis_id)), "DRUGX")
  # N a group and time point: the subjects with a value (the PK set)
  pc <- pk_adpc(tflspec::adsl)
  pc <- pc[!is.na(pc$AVAL), ]
  a <- r$ard[r$ard$stat_name == "N", ]
  got <- stats::setNames(as.integer(unlist(a$stat)),
                         paste(unlist(a$group1_level), unlist(a$group3_level)))
  want <- table(paste(pc$TRT01A, pc$ATPT))
  expect_identical(got[names(want)], stats::setNames(as.integer(want), names(want)))
  # the listing: a BLQ record prints BLQ; a value 3 significant digits
  expect_true(grepl("BLQ", r$txt, fixed = TRUE))
  one <- pc[pc$ATPT == "1 hr", ][1L, ]
  expect_true(grepl(pkb_sig(one$AVAL, 3L), r$txt, fixed = TRUE))
  # the summary: formats_pk's significant digits (mean 4s, sd 5s, min 3s)
  arm <- pc$TRT01A[1L]
  x <- pc$AVAL[pc$TRT01A == arm & pc$ATPT == "2 hr"]
  for (v in c(pkb_sig(mean(x), 4L), pkb_sig(stats::sd(x), 5L), pkb_sig(min(x), 3L))) {
    expect_true(grepl(v, r$txt, fixed = TRUE), info = v)
  }
  expect_true(grepl("Summary Statistics", r$txt, fixed = TRUE))
  expect_true(grepl("CV(%)", r$txt, fixed = TRUE))
  # a page an analyte and group, named by their values a line each
  for (g in unique(pc$TRT01A)) expect_true(grepl(g, r$txt, fixed = TRUE), info = g)
  expect_true(grepl("Time Relative to Dose", r$txt, fixed = TRUE))
})

test_that("SR1142 t_pk_conc: a report's summary card replaces the template's summary part", {
  pkb_skip()
  d <- pkb_study(file.path(tempdir(), "pkb-part"))
  on.exit(unlink(d, recursive = TRUE))
  part <- c("content:", "  - plan_append:", "      name: summary", "      data: {source: ard}",
            "      content:", "        - normalize_ard: {}",
            "        - table_plan: {cols: ATPT, rows: {block: !r '~ \"Statistics\"'}}",
            "        - plan_cells: {continuous: {n: \"{N}\"}}",
            "    id: summary")
  r <- suppressMessages(pkb_run(d, "PK-2", pkb_report("PK-2", character(), part)))
  expect_true(grepl("Statistics", r$txt, fixed = TRUE))
  expect_false(grepl("Summary Statistics", r$txt, fixed = TRUE))
  expect_false(grepl("Median", r$txt, fixed = TRUE))
})

test_that("SR1133 SR1136 SR1141 SR1146 SR1153 SR1154 SR1155 SR1156 SR1157 SR1159 SR1134 t_pk_conc: the arguments' steps when resolved", {
  res <- function(...) {
    tfl_template_resolve(list(id = "X", kind = "table", template = list(
      name = "tflspec_v1/t_pk_conc", by = "TRT01A", ...)))
  }
  item <- function(r, fn) {
    hit <- Filter(function(i) identical(i$fn, fn), r$content)
    if (length(hit)) hit[[1L]]$args
  }
  r <- res()
  # the series' PK set; no blq: no pk_value, the listing reads AVAL
  expect_identical(r$ard$analysis_data[[1L]]$population, "PK")
  expect_length(r$ard$analysis_data, 2L)
  expect_null(r$ard$analysis_data[[2L]]$derive)
  expect_identical(item(r, "table_plan")$value, "AVAL")
  expect_identical(item(r, "plan_cells")$default, "{value:.3s}")
  # a page's name: the analyte's and the group's values, a line each
  pg <- item(r, "plan_paginate_rows")
  expect_identical(unlist(pg$page_by), c("PARAMCD", "TRT01A"))
  expect_identical(pg$heading, "{PARAMCD}\n{TRT01A}")
  expect_false(is.null(item(r, "plan_columns")))
  expect_null(item(r, "plan_paginate_cols"))
  expect_false(is.null(item(r, "plan_col_header")$header))
  # the summary's digits: formats_pk by the content path
  sm <- item(r, "plan_append")$content
  dg <- Filter(function(i) identical(i$fn, "plan_digits"), sm)[[1L]]$args$continuous
  expect_identical(dg$mean, "4s")
  expect_null(r$ard$analyses[[1L]]$formats)
  r <- res(blq = tfl_r("BLQFL == \"Y\""), page_heading = "Analyte: {PARAMCD}",
           decimal_align = FALSE, split_at = "4 hr",
           analysis_ids = list(DRUGX = "CONC_X"))
  # (the listing's own records: pc_sub is the report's to derive on)
  expect_identical(r$ard$analysis_data[[3L]]$id, "pc_list")
  expect_match(as.character(r$ard$analysis_data[[3L]]$derive), "pk_value = ", fixed = TRUE)
  expect_identical(item(r, "table_plan")$value, "pk_value")
  expect_length(item(r, "plan_cells")$default, 2L)
  expect_identical(item(r, "plan_paginate_rows")$heading, "Analyte: {PARAMCD}")
  expect_false(is.null(item(r, "plan_col_header")$header))
  expect_null(item(r, "plan_columns"))
  expect_identical(item(r, "plan_paginate_cols")$at, "4 hr")
  expect_match(r$ard$analyses[[1L]]$analysis_per, "DRUGX=CONC_X", fixed = TRUE)
  # the renamed arguments (SR1161): across, value_cell, na, col_header;
  # where and subject_where on the data rows (SR1134)
  r <- res(across = "VISIT", value_cell = "{value:.2s}", na = "-",
           col_header = list(list(line = "1", cols = "row_label", text = ""),
                             list(line = "1", cols = ".values", text = "Visit"),
                             list(line = "2", cols = "row_label", text = "Subject"),
                             list(line = "2", cols = ".values", span = "each", text = "{col}")),
           where = tfl_r('ANL01FL == "Y"'),
           subject_where = tfl_r("AGE >= 65"))
  expect_identical(as.character(unlist(r$ard$analyses[[1L]]$by)), c("TRT01A", "PARAMCD", "VISIT"))
  expect_identical(item(r, "table_plan")$cols, "VISIT")
  expect_identical(item(r, "plan_cells")$default, "{value:.2s}")
  expect_identical(item(r, "plan_cells")$na, "-")
  hd <- paste(unlist(item(r, "plan_col_header")$header), collapse = " ")
  expect_match(hd, "Subject", fixed = TRUE)
  expect_match(hd, "Visit", fixed = TRUE)
  expect_match(as.character(r$ard$analysis_data[[2L]]$where), 'ANL01FL == "Y"', fixed = TRUE)
  expect_match(as.character(r$ard$analysis_data[[1L]]$where), "AGE >= 65", fixed = TRUE)
})

test_that("SR1150 SR1160 SR1162 t_pk_conc: by is required; from not !unset; blq_label needs blq", {
  expect_error(tfl_template_resolve(list(id = "X", kind = "table",
                                         template = list(name = "tflspec_v1/t_pk_conc"))),
               "tflspec_v1/t_pk_conc needs by", fixed = TRUE)
  expect_error(tfl_template_resolve(list(id = "X", kind = "table", template = list(
    name = "tflspec_v1/t_pk_conc", by = "TRT01A", from = tfl_unset()))), "from")
  expect_error(tfl_template_resolve(list(id = "X", kind = "table", template = list(
    name = "tflspec_v1/t_pk_conc", by = "TRT01A", blq_label = "<LLOQ"))),
    "blq_label needs blq")
})

test_that("SR1139 t_pk_conc: the ARD computes the statistics the cells name, then statistics", {
  res <- function(...) {
    tfl_template_resolve(list(id = "X", kind = "table", template = list(
      name = "tflspec_v1/t_pk_conc", by = "TRT01A", ...)))
  }
  st <- function(r) as.character(unlist(r$ard$analyses[[1L]]$statistics))
  # no default: the default cells' eight
  expect_identical(st(res()), c("N", "mean", "sd", "se", "cv", "median", "min", "max"))
  # a report's own cells: only theirs; statistics adds, each once
  cl <- list(N = "{N}", "Mean (SD)" = "{mean} ({sd})")
  expect_identical(st(res(cells = cl)), c("N", "mean", "sd"))
  expect_identical(st(res(cells = cl, statistics = list("median", "mean"))),
                   c("N", "mean", "sd", "median"))
})

test_that("t_pk_conc: the summary's BLQ rule on the report's pc_sub, the listing prints BLQ (SR1147, SR1148, SR1149)", {
  pkb_skip()
  d <- pkb_study(file.path(tempdir(), "pkb-blq"))
  on.exit(unlink(d, recursive = TRUE))
  blq <- "  blq: !r BLQFL == \"Y\""
  pc <- pk_adpc(tflspec::adsl)
  at <- pc$ATPT == "24 hr" & pc$TRT01A == pc$TRT01A[1L]
  zero <- ifelse(pc$BLQFL[at] %in% "Y", 0, pc$AVAL[at])
  for (rule in c("derive: {AVAL: !r 'dplyr::if_else(BLQFL %in% \"Y\", 0, AVAL)'}",
                 "then: !r 'dplyr::mutate(AVAL = dplyr::if_else(BLQFL %in% \"Y\", 0, AVAL))'")) {
    r <- pkb_run(d, "PK-3", pkb_report("PK-3", blq, c("data:", "  - id: pc_sub", paste0("    ", rule))))
    a <- r$ard
    m <- a[a$stat_name == "mean" & unlist(lapply(a$group1_level, as.character)) == pc$TRT01A[1L] &
             unlist(lapply(a$group3_level, as.character)) == "24 hr", ]
    expect_equal(unlist(m$stat), mean(zero), info = rule)
    expect_match(r$txt, "BLQ", fixed = TRUE, info = rule)
  }
  # blq is the listing's alone: the summary's numbers are the same without it
  st <- function(tpl) {
    a <- pkb_run(d, "PK-3", pkb_report("PK-3", tpl))$ard
    a[c("stat_name", "stat", "stat_fmt")]
  }
  expect_identical(st(blq), st(character()))
})

test_that("t_pk_conc: the code list's time order, else the data's; the row's heading (SR1143 to SR1145)", {
  pkb_skip()
  d <- pkb_study(file.path(tempdir(), "pkb-order"))
  on.exit(unlink(d, recursive = TRUE))
  at <- function(txt) vapply(c("1 hr", "2 hr", "24 hr"), function(v) regexpr(v, txt, fixed = TRUE)[[1L]], 1L)
  own <- c("  subject_vars: [AGE]", "  subject: '{USUBJID}/{AGE}'")
  lines <- pkb_report("PK-4", own)
  back <- sub("^  ATPT: .*$", paste0("  ATPT: [", paste0("{value: ", rev(pk_times), "}", collapse = ", "), "]"), lines)
  r <- pkb_run(d, "PK-4", back)
  expect_false(is.unsorted(rev(at(r$txt))))
  pc <- pk_adpc(tflspec::adsl)
  age <- tflspec::adsl$AGE[match(pc$USUBJID[1L], tflspec::adsl$USUBJID)]
  expect_match(r$txt, paste0(pc$USUBJID[1L], "/", age), fixed = TRUE)
  # (no code list: the data's order, the time's)
  r <- pkb_run(d, "PK-4", lines[!lines %in% pkb_codelist])
  expect_false(is.unsorted(at(r$txt)))
})

test_that("SR1140 t_pk_conc: a code list's time point no record has is a column, empty; a narrowed list is not (SR1144)", {
  pkb_skip()
  d <- pkb_study(file.path(tempdir(), "pkb-cl"))
  on.exit(unlink(d, recursive = TRUE))
  more <- function(lines) sub("^(  ATPT: \\[.*)\\]$", "\\1, {value: 48 hr}]", lines)
  at <- function(txt) vapply(c("24 hr", "48 hr"), function(v) regexpr(v, txt, fixed = TRUE)[[1L]], 1L)
  # 48 hr has no record: its column is there, after 24 hr
  r <- pkb_run(d, "PK-5", more(pkb_report("PK-5", character())))
  expect_true(all(at(r$txt) > 0L))
  expect_false(is.unsorted(at(r$txt)))
  # (the ARD has no row of it)
  expect_false("48 hr" %in% unlist(lapply(r$ard$group3_level, as.character)))
  # a list narrowed by the report's `where` does not bring back 24 hr
  r <- pkb_run(d, "PK-6", more(pkb_report("PK-6", "  where: !r ATPT != \"24 hr\"")))
  expect_identical(unname(at(r$txt) > 0L), c(FALSE, TRUE))
  # no code list: the time points the data has
  r <- pkb_run(d, "PK-7", pkb_report("PK-7", character())[!pkb_report("PK-7", character()) %in% pkb_codelist])
  expect_identical(unname(at(r$txt) > 0L), c(TRUE, FALSE))
})

test_that("listed_levels(): the levels set_levels() put, none for a column with no code list (SR1115, SR1144)", {
  e <- new.env()
  eval(parse(text = tfl_helpers_code()), e)
  d <- e$set_levels(data.frame(P = c("B", "B"), Q = c("x", "y")), P = c("A", "B", "C"))
  expect_identical(e$listed_levels(d$P), c("A", "B", "C"))
  expect_null(e$listed_levels(d$Q))
  # (a filter keeps the mark: the levels are the list's)
  expect_identical(e$listed_levels(dplyr::filter(d, Q == "x")$P), c("A", "B", "C"))
})

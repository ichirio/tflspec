# param_change: parameters' value and change from baseline at each visit

pc_args <- list(population = "SAF", by = "TRT01A", data = "ADLB", params = c("ALT", "AST"),
                visits = c("BASELINE", "CYCLE 2 DAY 1", "CYCLE 9 DAY 1", "CYCLE 10 DAY 1"),
                param_order = NULL,
                # (the parameters' text: the table's, outside the ARD, canon 1.42)
                param_labels = list(ALT = "Alanine Aminotransferase (U/L)",
                                    AST = "Aspartate Aminotransferase (U/L)"))

# the ARD as the study's program makes it (its analysis data's steps)
pc_ard <- function(x) {
  eval(parse(text = tfl_helpers_code()))  # reorder_by()
  adsl_sub <- adsl[adsl$SAFFL == "Y", ]
  d <- x$ard$analysis_data
  e <- function(s) eval(parse(text = s))
  adlb_sub <- adlb[adlb$USUBJID %in% adsl_sub$USUBJID, ]
  adlb_sub <- adlb_sub[eval(parse(text = d[[2L]]$where), adlb_sub), ]
  if (length(d[[2L]]$derive)) adlb_sub <- e(sprintf("dplyr::mutate(adlb_sub, %s)",
                                                    gsub(" | ", ", ", d[[2L]]$derive, fixed = TRUE)))
  chg <- adlb_sub[!is.na(adlb_sub$CHG), ]
  if (length(d[[3L]]$derive)) chg$AVISIT <- droplevels(chg$AVISIT)
  st <- ~ cards::continuous_summary_fns(c("N", "mean", "sd", "median", "min", "max"))
  # (as the template's ARD: by PARAMCD; its text, PARAM, is the table's)
  cards::bind_ard(
    cards::ard_tabulate(adsl_sub, variables = TRT01A),
    cards::ard_summary(adlb_sub, by = c(TRT01A, PARAMCD, AVISIT), variables = AVAL, statistic = st),
    drop_empty_groups(cards::ard_summary(chg, by = c(TRT01A, PARAMCD, AVISIT), variables = CHG,
                                         statistic = st)))
}

pc_tab <- function(p) {
  t <- as.data.frame(suppressMessages(rtfreporter::plan_apply(p, "table")))
  t[] <- lapply(t, function(v) if (is.factor(v)) as.character(v) else v)
  t
}
pc_skip <- function() {
  skip_if_not_installed("cards")
  skip_if_not_installed("dplyr")
}

pc_n1_args <- list(population = "SAF", by = "TRT01A", data = "ADLB", params = "ALT", param_order = NULL,
                   visits = c("CYCLE 17 DAY 1", "CYCLE 18 DAY 1", "CYCLE 20 DAY 1"))

test_that("param_change: a cell with n < 3 prints its mean with the parameter's digits (#968)", {
  skip_if_not_installed("rtfreporter")
  # the Mean (SD) cell as a report writes it: a guard for n < 3, then the full cell
  cells <- tfl_item("plan_cells", list(continuous = list(
    `Mean (SD)` = list(tfl_r("N < 3 ~ \"{mean} (-)\""), "{mean} ({sd})"))))
  # the template's digits (1 and 2) and ALT's own by its PARAMCD (2 and 3)
  digits <- tfl_item("plan_digits", list(
    continuous = list(mean = 1L, sd = 2L),
    PARAMCD = list(ALT = list(mean = 2L, sd = 3L))))
  o <- spec_output("table", "T", data = list(source = "ard"),
                  content = list(tfl_item("table_plan", list(cols = "ARM", rows = list(param = "PARAMCD"))),
                                 cells, digits))
  # fictional ARD: arm A has n = 2 for both parameters, arm B has n = 10
  g <- expand.grid(ARM = c("A", "B"), PARAMCD = c("ALT", "BILI"), stringsAsFactors = FALSE)
  ard <- do.call(rbind, lapply(seq_len(nrow(g)), function(i) {
    small <- g$ARM[i] == "A"
    data.frame(g[i, ], variable = "AVAL", stat_name = c("N", "mean", "sd"),
               stat = if (small) c(2, 8, 1.5) else c(10, 1.23456, 2.34567),
               .kind = "continuous", .label = "AVAL", stringsAsFactors = FALSE, row.names = NULL)
  }))
  tb <- as.data.frame(rtfreporter::plan_apply(suppressMessages(spec_content_run(o, ard)), "table"))
  ms <- tb[tb$label == "Mean (SD)", ]
  # n < 3: the mean to the parameter's digits (ALT two, BILI the template's one), not the default
  expect_identical(ms$A[ms$param == "ALT"], "8.00 (-)")
  expect_identical(ms$A[ms$param == "BILI"], "8.0 (-)")
  # n >= 3: the same parameter's digits, as before
  expect_identical(ms$B[ms$param == "ALT"], "1.23 (2.346)")
  expect_identical(ms$B[ms$param == "BILI"], "1.2 (2.35)")
  # no digits by PARAMCD: the row's own chain still takes the plan's digits
  digits1 <- tfl_item("plan_digits", list(continuous = list(mean = 1L, sd = 2L)))
  o1 <- spec_output("table", "T", data = list(source = "ard"),
                   content = list(tfl_item("table_plan", list(cols = "ARM", rows = list(param = "PARAMCD"))),
                                  cells, digits1))
  tb1 <- as.data.frame(rtfreporter::plan_apply(suppressMessages(spec_content_run(o1, ard)), "table"))
  ms1 <- tb1[tb1$label == "Mean (SD)", ]
  expect_identical(ms1$A[ms1$param == "ALT"], "8.0 (-)")
  expect_identical(ms1$B[ms1$param == "ALT"], "1.2 (2.35)")
})

test_that("in a study: the ARD program runs and the table is made from it", {
  skip_on_cran()
  pc_skip()
  skip_if_not_installed("haven")
  d <- tempfile()
  on.exit(unlink(d, recursive = TRUE))
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adlb")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)),
                     file.path(d, "adam", paste0(x, ".xpt")))
  }
  .test_study_init(d, adam = "adam", study_id = "PC-1")
  copy_init_series(d)
  f <- file.path(d, "spec", "outputs", "T-9-3.yml")
  tfl_write_output(tfl_set_report_set(tfl_output("T-9-3", "table", label = "Liver tests",
                              template = c(list(name = "param_change"), c(pc_args[-1L], list(population = "SAF")))), "SAF"),
                   f)
  st <- tfl_read_study_spec(d)
  ard <- suppressMessages(tfl_build_ard(st, output_id = "T-9-3", dir = d, save = FALSE))
  t <- pc_tab(suppressMessages(tfl_content_run(tfl_resolve_output(tfl_read_output(f), st), ard)))
  expect_true(nrow(t) > 0L)
  expect_identical(unique(t$group2), pc_args$visits)
  # a code list on the visits puts the baseline level back on the change's
  # records: its change cells stay empty ("-") all the same (no "0" for n)
  o <- tfl_read_output(f)
  o$codelists <- list(AVISIT = lapply(pc_args$visits, function(v) list(value = v, label = tools::toTitleCase(tolower(v)))))
  tfl_write_output(o, f)
  st <- tfl_read_study_spec(d)
  code <- paste(tfl_ard_code(st, output_id = "T-9-3", save = FALSE), collapse = "\n")
  expect_match(code, "drop_empty_groups()", fixed = TRUE)
  ard <- suppressMessages(tfl_build_ard(st, output_id = "T-9-3", dir = d, save = FALSE))
  t <- pc_tab(suppressMessages(tfl_content_run(tfl_resolve_output(tfl_read_output(f), st), ard)))
  chg <- grep("Change", names(t), value = TRUE)
  expect_true(length(chg) > 0L)
  expect_true(all(unlist(t[t$group2 == "Baseline", chg]) == "-"))
})

test_that("vs_change's table (removed) from param_change: a baseline block, its labels and cells", {
  skip_on_cran()
  pc_skip()
  skip_if_not_installed("haven")
  d <- tempfile()
  on.exit(unlink(d, recursive = TRUE))
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "advs")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)),
                     file.path(d, "adam", paste0(x, ".xpt")))
  }
  .test_study_init(d, adam = "adam", study_id = "VS-1")
  copy_series_templates(d, series = "tflspec_v1")
  pc <- list(population = "SAF", data = "ADVS", params = "SYSBP", visits = "CYCLE 9 DAY 1",
             by = "TRT01A", layout = "rows", param_order = NULL, baseline = TRUE,
             # (the parameter's text: the report's, outside the ARD, canon 1.42)
             param_labels = list(SYSBP = "Systolic Blood Pressure (mmHg)"),
             baseline_label = "Baseline (mmHg)", value_label = "Week 24 (mmHg)",
             change_label = "Change from baseline (mmHg)",
             cells = list(n = "{N:.0f}", `Mean (SD)` = "{mean:.1f} ({sd:.2f})", SE = "{se:.2f}",
                          `95% CI of the mean` = "{mean_lcl:.1f}, {mean_ucl:.1f}",
                          Median = "{median:.1f}", `Min, Max` = "{min:.0f}, {max:.0f}"))
  o <- tfl_set_report_set(tfl_output("T-P", "table",
                  template = c(list(name = "param_change"), pc)), "SAF")
  f <- file.path(d, "spec", "outputs", "T-P.yml")
  tfl_write_output(o, f)
  st <- tfl_read_study_spec(d)
  ard <- suppressMessages(tfl_build_ard(st, dir = d, save = FALSE))
  p <- pc_tab(suppressMessages(tfl_content_run(tfl_resolve_output(tfl_read_output(f), st), ard)))
  p[] <- lapply(p, as.character)
  # vs_change's table on the package data, as its template made it before
  # it was removed (0.0.24.9193)
  v <- data.frame(
    group = rep(c("Baseline (mmHg)", "Week 24 (mmHg)", "Change from baseline (mmHg)"), each = 6L),
    label = rep(c("n", "Mean (SD)", "SE", "95% CI of the mean", "Median", "Min, Max"), 3L),
    Control = c("23", "126.6 (14.60)", "3.05", "120.3, 132.9", "126.0", "99, 150",
                "23", "124.4 (16.56)", "3.45", "117.3, 131.6", "121.0", "95, 157",
                "23", "-2.1 (8.40)", "1.75", "-5.8, 1.5", "-1.0", "-25, 13"),
    `Drug X` = c("39", "130.8 (14.72)", "2.36", "126.0, 135.5", "131.0", "104, 174",
                 "39", "135.7 (15.76)", "2.52", "130.6, 140.8", "138.0", "106, 168",
                 "39", "4.9 (9.71)", "1.56", "1.8, 8.1", "6.0", "-17, 30"),
    check.names = FALSE, stringsAsFactors = FALSE)
  # (the arms in their N order now: Drug X, then Control)
  v <- v[c("group", "label", "Drug X", "Control")]
  # the same rows and cells; param_change's blocks of the parameter and the
  # visit (one each here) are what vs_change left to the title
  expect_identical(unique(p$group1), "Systolic Blood Pressure (mmHg)")
  expect_identical(unique(p$group2), "CYCLE 9 DAY 1")
  p <- data.frame(group = p$group3, p[setdiff(names(p), c("group1", "group2", "group3"))],
                  check.names = FALSE, stringsAsFactors = FALSE)
  expect_identical(p, v)
})

# the stub's heading (#641): param_change's `heading`, and a report's own plan_stub
pch_study <- function() tfl_read_study_spec(system.file("extdata", "spec-yaml", package = "tflspec"))
# a report on the study's copy of the series, resolved, run on the ARD the
# program makes; `extends = "none"`: a study whose copy has no cards (the
# package's series with its style_table's look taken away)
pch_run <- function(content = list(), args = list(), extends = "defaults", template = TRUE) {
  a <- utils::modifyList(pc_args, args)
  o <- tfl_set_report_set(tfl_output("T-PCH", "table", content = content,
                  template = if (template) c(list(name = "param_change"), a)), "SAF")
  ro <- tfl_resolve_output(o, if (identical(extends, "none")) series_study(cards = FALSE) else pch_study())
  ard <- pc_ard(tfl_template_expand("param_change", a))
  p <- suppressMessages(tfl_content_run(ro, ard))
  f <- tempfile(fileext = ".rtf")
  suppressWarnings(suppressMessages(rtfreporter::generate_rtfreport(
    rtfreporter::rtf_tables(rtfreporter::rtf_document(), rtfreporter::plan_apply(p)), f)))
  list(ro = ro, tab = pc_tab(p), rtf = paste(readLines(f), collapse = "\n"),
       code = paste(tfl_content_code(ro), collapse = "\n"))
}

test_that("a report's plan_stub keeps the stub's name from the layers below (widths row_label builds)", {
  pc_skip()
  w <- list(tfl_item("plan_columns", list(widths = list(row_label = 2, .values = 1))))
  st <- function(r) Filter(function(it) it$fn == "plan_stub", r$ro$content)
  # the issue's draft: the report's plan_stub with a heading, and widths by the stub's name
  r <- pch_run(c(list(tfl_item("plan_stub", list(heading = "Visit / Statistic"))), w))
  expect_length(st(r), 1L)
  expect_identical(st(r)[[1L]]$args$name, "row_label")
  expect_identical(st(r)[[1L]]$args$heading, "Visit / Statistic")
  # (it builds: the widths name the stub column `row_label`; the plan was applied)
  expect_true(nrow(r$tab) > 0L)
  # a name the report writes wins: widths name `other`, and `row_label` is no column
  wo <- list(tfl_item("plan_columns", list(widths = list(other = 2, .values = 1))))
  r3 <- pch_run(c(list(tfl_item("plan_stub", list(name = "other", heading = "H"))), wo))
  expect_identical(st(r3)[[1L]]$args$name, "other")
  # widths by a name that is no column: rtfreporter skips it with a warning
  # (rtfreporter#1122), and the stub column `other` is then left without a
  # width -- it stops, naming it
  expect_error(pch_run(c(list(tfl_item("plan_stub", list(name = "other", heading = "H"))), w)),
               "not for: 'other'", fixed = TRUE)
})

test_that("the template's heading is printed, the report's plan_stub heading is not (the template's header wins)", {
  pc_skip()
  w <- list(tfl_item("plan_columns", list(widths = list(row_label = 2, .values = 1))))
  r <- pch_run(c(list(tfl_item("plan_stub", list(heading = "Own heading"))), w),
               args = list(heading = "Visit / Statistic"))
  expect_match(r$rtf, "Visit / Statistic", fixed = TRUE)
  expect_false(grepl("Own heading", r$rtf, fixed = TRUE))
})

test_that("a table with its own plan_stub and no name takes the layers' name; extends: none does not", {
  pc_skip()
  st <- function(r) Filter(function(it) it$fn == "plan_stub", r$content)
  base <- list(tfl_item("table_plan", list(cols = "TRT01A", rows = list(group = "variable"))))
  ro <- tfl_resolve_output(spec_output("table", "T-N",
                                      content = list(tfl_item("plan_stub", list(indent = 2L)))),
                           pch_study())
  # merged by argument: the layers' item (name, before), the report's indent on top
  expect_identical(st(ro)[[1L]]$args, list(name = "row_label", before = TRUE, indent = 2L))
  # built: the study's header names `row_label` (it failed on the stub's old name), and the
  # program says the name
  saf <- adsl[adsl$SAFFL == "Y", ]
  ard <- rtfreporter::normalize_ard(cards::bind_ard(
    cards::ard_tabulate(saf, variables = TRT01A),
    cards::ard_tabulate(saf, by = TRT01A, variables = c(AGEGR1, SEX))))
  ro <- tfl_resolve_output(spec_output("table", "T-N",
                                      content = c(base, list(tfl_item("plan_stub", list(indent = 2L))))),
                           pch_study())
  p <- suppressMessages(tfl_content_run(ro, ard))
  f <- withr::local_tempfile(fileext = ".rtf")
  suppressWarnings(suppressMessages(rtfreporter::generate_rtfreport(
    rtfreporter::rtf_tables(rtfreporter::rtf_document(), rtfreporter::plan_apply(p)), f)))
  expect_match(paste(readLines(f), collapse = "\n"), "Characteristic\\cell", fixed = TRUE)
  expect_match(paste(tfl_content_code(ro), collapse = "\n"),
               "plan_stub(name = \"row_label\", before = TRUE, indent = 2)", fixed = TRUE)
  # no plan_stub below (a study whose copy writes no cards): as written
  rn <- tfl_resolve_output(spec_output("table", "T-N",
                                      content = list(tfl_item("plan_stub", list(indent = 2L)))),
                           series_study(cards = FALSE))
  expect_identical(st(rn)[[1L]]$args, list(indent = 2L))
  # the package's series as it is: its style_table's stub, the report's
  # indent on top
  rs <- tfl_resolve_output(spec_output("table", "T-N",
                                      content = list(tfl_item("plan_stub", list(indent = 2L)))),
                           series_study())
  expect_identical(st(rs)[[1L]]$args, list(name = "row_label", heading = "", before = TRUE, indent = 2L))
  # a report with no plan_stub: the layers' item, as before
  r0 <- tfl_resolve_output(spec_output("table", "T-N",
                                      content = list(tfl_item("plan_paginate_rows", list(max_rows = 9L)))),
                           pch_study())
  expect_identical(st(r0)[[1L]]$args, list(name = "row_label", before = TRUE))
})

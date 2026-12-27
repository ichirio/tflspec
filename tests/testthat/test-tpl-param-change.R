# param_change: parameters' value and change from baseline at each visit

pc_skip <- function() {
  skip_if_not_installed("cards")
  skip_if_not_installed("dplyr")
}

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

# the stub's heading (#641): param_change's `heading`, and a report's own plan_stub
pch_study <- function() tfl_read_study_spec(system.file("extdata", "spec-yaml", package = "tflspec"))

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

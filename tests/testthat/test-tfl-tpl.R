tt_tab <- function(p) {
  t <- as.data.frame(suppressMessages(rtfreporter::plan_apply(p, "table")))
  t[] <- lapply(t, function(v) if (is.factor(v)) as.character(v) else v)
  t
}
tt_skip <- function() {
  skip_if_not_installed("cards")
  skip_if_not_installed("rtfreporter")
}

tt_study <- function(root) {
  d <- file.path(root, "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adae")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)),
                     file.path(d, "adam", paste0(x, ".xpt")))
  }
  .test_study_init(d, adam = "adam", study_id = "TT-1")
  copy_init_series(d)
  d
}
tt_report <- function(d, id, name, args) {
  f <- file.path(d, "spec", "outputs", paste0(id, ".yml"))
  tfl_write_output(tfl_set_report_set(tfl_output(id, "table",
                              template = c(list(name = name), args)), "SAF"), f)
  f
}
tt_run <- function(d, id, f) {
  st <- tfl_read_study_spec(d)
  ard <- suppressMessages(tfl_build_ard(st, output_id = id, dir = d, save = FALSE))
  ro <- tfl_resolve_output(tfl_read_output(f), st)
  list(ro = ro, ard = ard, plan = suppressMessages(tfl_content_run(ro, ard)))
}

test_that("in a study: the SAE table is hierarchical with its arguments; min_pct", {
  skip_on_cran()
  tt_skip()
  skip_if_not_installed("haven")
  d <- tt_study(withr::local_tempdir())
  f1 <- tt_report(d, "T-SAE", "hierarchical", ae_ser_args(population = "SAF"))
  f2 <- tt_report(d, "T-SAE2", "hierarchical", list(
    population = "SAF", hierarchy = c("AEBODSYS", "AEDECOD"), where = "TRTEMFL == \"Y\" & AESER == \"Y\"", any_row = TRUE,
    any_row_label = "Any SAE"))
  a <- tt_tab(tt_run(d, "T-SAE", f1)$plan)
  b <- tt_tab(tt_run(d, "T-SAE2", f2)$plan)
  expect_identical(a, b)
  expect_identical(a$group1[1L], "Any SAE")
  # its program calls the template by its name
  code <- tfl_content_code(tt_run(d, "T-SAE", f1)$ro, pipe = "|>")
  expect_true(any(grepl("\"hierarchical\",", code, fixed = TRUE)))
  # min_pct: fewer rows than all (the sample's terms: 5% or more in some column)
  f3 <- tt_report(d, "T-SOC", "hierarchical", ae_soc_args(population = "SAF"))
  f4 <- tt_report(d, "T-SOC10", "hierarchical", ae_soc_args(population = "SAF", min_pct = 10))
  all <- tt_tab(tt_run(d, "T-SOC", f3)$plan)
  ten <- tt_tab(tt_run(d, "T-SOC10", f4)$plan)
  expect_lt(nrow(ten), nrow(all))
  expect_gt(nrow(ten), 0L)
})

test_that("the layout's own page and column header: the study standard's replace them", {
  d <- tempfile()
  on.exit(unlink(d, recursive = TRUE))
  dir.create(d)
  file.copy(list.files(system.file("extdata", "spec-yaml", package = "tflspec"),
                       full.names = TRUE), d, recursive = TRUE)
  s <- tfl_read_study_spec(d)
  fn_args <- function(ro, fn) Filter(function(i) identical(i$fn, fn), ro$content)
  res <- function(name, args) {
    tfl_resolve_output(tfl_set_report_set(tfl_output("T-9", "table",
                                  template = c(list(name = name), args)), "SAF"), s)
  }
  # no plan_paginate_rows in the standard: the layout's
  pg <- fn_args(res("summary", list(by = "TRT01A", continuous = "AGE")), "plan_paginate_rows")
  expect_identical(pg[[length(pg)]]$args, list(max_rows = 30L, split = "group_safe"))
  # the standard's (a card of the study's copy of style_table, canon 12-01
  # :515): it updates the layout's, argument by argument (the split stays)
  set_series_cards(d, "  - plan_paginate_rows: {max_rows: 15}")
  s <- tfl_read_study_spec(d)
  ro <- res("summary", list(by = "TRT01A", continuous = "AGE"))
  pg <- fn_args(ro, "plan_paginate_rows")
  expect_identical(pg[[length(pg)]]$args, list(max_rows = 15L, split = "group_safe"))
  hp <- fn_args(res("hierarchical", ae_soc_args()), "plan_paginate_rows")
  expect_identical(hp[[length(hp)]]$args, list(max_rows = 15L, split = "group_force"))
  # hierarchical's column header is its shape (the counts' "n (%)" line, the
  # levels' heading): a standard's general header (Characteristic, (N=n))
  # does not replace it
  set_series_cards(d, c("  - plan_col_header:", "      header:",
                        "        - {line: '1', cols: .values, span: each, text: '{col}'}"))
  s <- tfl_read_study_spec(d)
  hh <- fn_args(res("hierarchical", ae_soc_args()), "plan_col_header")
  expect_length(hh, 1L)
  expect_identical(hh[[1L]]$args$header[[2L]]$text, "{col}\n(N={n})\nn (%)")
})

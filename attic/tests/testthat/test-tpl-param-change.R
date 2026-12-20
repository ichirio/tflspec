# Moved out of tests/testthat/test-tpl-param-change.R (attic).

test_that("expanded: the records kept, the visits in their order, the change's own data", {
  x <- tfl_template_expand("param_change", pc_args)
  d <- x$ard$analysis_data
  expect_identical(vapply(d, `[[`, "", "id"), c("adsl_sub", "adlb_sub", "adlb_chg"))
  expect_match(d[[2L]]$where, "PARAMCD %in% c(\"ALT\", \"AST\")", fixed = TRUE)
  expect_match(d[[2L]]$where, "AVISIT %in% c(\"BASELINE\"", fixed = TRUE)
  expect_identical(as.character(d[[2L]]$derive), "AVISIT = reorder_by(AVISIT, AVISITN)")
  expect_identical(as.character(d[[3L]]$where), "!is.na(CHG)")
  expect_identical(as.character(d[[3L]]$derive), "AVISIT = droplevels(AVISIT)")
  an <- x$ard$analyses
  expect_identical(vapply(an, `[[`, "", "id"), c("BIGN", "VALUE", "CHANGE"))
  # (the parameter by its code, PARAMCD, user 11-11: no PARAM x PARAMCD
  # crossing, so the value keeps an arm's 0 at a visit; its text, PARAM, is
  # the table's, outside the ARD, canon 1.42)
  expect_identical(an[[2L]]$by, c("TRT01A", "PARAMCD", "AVISIT"))
  expect_null(an[[2L]]$post)
  pl <- function(y) Filter(function(i) i$fn == "plan_labels" && !is.null(i$args$PARAMCD), y$content)
  # no text given: no item, the codes print
  pc0 <- pc_args[setdiff(names(pc_args), "param_labels")]
  expect_length(pl(tfl_template_expand("param_change", pc0)), 0L)
  # the report's text, or the study's code list's
  w <- tfl_template_expand("param_change", c(pc0, list(param_labels = list(ALT = "ALT (U/L)"))))
  lb <- Filter(function(i) i$fn == "plan_labels" && !is.null(i$args$PARAMCD), w$content)[[1L]]$args$PARAMCD
  expect_identical(lb, list(ALT = "ALT (U/L)"))
  w <- tfl_template_expand("param_change", pc0, codelists = list(PARAMCD = list(
    list(value = "ALT", label = "Alanine Aminotransferase (U/L)"))))
  lb <- Filter(function(i) i$fn == "plan_labels" && !is.null(i$args$PARAMCD), w$content)[[1L]]$args$PARAMCD
  expect_identical(lb, list(ALT = "Alanine Aminotransferase (U/L)"))
  # no where of its own unless given: ANL01FL is not every study's
  y <- tfl_template_expand("param_change", list(population = "SAF", by = "TRT01A", data = "ADVS"))
  expect_null(y$ard$analysis_data[[2L]]$where)
  expect_match(y$ard$analysis_data[[2L]]$derive, "PARAMCD = reorder_by(PARAMCD, PARAMN)",
               fixed = TRUE)
  z <- tfl_template_expand("param_change", list(population = "SAF", by = "TRT01A", data = "ADVS",
                                                where = "ANL01FL == \"Y\"", visit_order = NULL))
  expect_identical(as.character(z$ard$analysis_data[[2L]]$where), "ANL01FL == \"Y\"")
  expect_null(z$ard$analysis_data[[3L]]$derive)
  fns <- function(x) vapply(x$content, `[[`, "", "fn")
  expect_true("plan_col_header" %in% fns(x))
  r <- tfl_template_expand("param_change", c(pc_args, layout = "rows"))
  expect_true(all(c("plan_sort", "plan_col_header") %in% fns(r)))
})

test_that("as columns: each arm's value and change; the baseline's change empty", {
  pc_skip()
  x <- tfl_template_expand("param_change", pc_args)
  t <- pc_tab(do.call(tpl_param_change, c(list(pc_ard(x)), pc_args)))
  expect_identical(setdiff(names(t), c("group1", "group2", "label")),
                   c("Drug X____Value", "Drug X____Change from baseline",
                     "Control____Value", "Control____Change from baseline"))
  base <- t$group2 %in% "BASELINE"
  expect_true(all(is.na(t[["Drug X____Change from baseline"]][base])))
  expect_false(anyNA(t[["Drug X____Value"]][base]))
  # the visits by AVISITN: cycle 10 after cycle 9
  expect_identical(unique(t$group2), pc_args$visits)
})

test_that("as rows: the value's rows, then the change's; none at baseline", {
  pc_skip()
  a <- c(pc_args, layout = "rows")
  x <- tfl_template_expand("param_change", a)
  t <- pc_tab(do.call(tpl_param_change, c(list(pc_ard(x)), a)))
  blk <- unique(paste(t$group1, t$group2, t$group3, sep = " / "))
  alt <- "Alanine Aminotransferase (U/L)"
  expect_identical(blk[1:5], paste(alt, c("BASELINE / Value", "CYCLE 2 DAY 1 / Value",
                                          "CYCLE 2 DAY 1 / Change from baseline",
                                          "CYCLE 9 DAY 1 / Value",
                                          "CYCLE 9 DAY 1 / Change from baseline"), sep = " / "))
  expect_identical(names(t), c("group1", "group2", "group3", "label", "Drug X", "Control"))
})

test_that("the digits: plan_digits(), the same as fixed cells; a parameter's own in `formats` (Q6)", {
  pc_skip()
  x <- tfl_template_expand("param_change", pc_args)
  # (the user's Q6: the plan_digits() route, no ARD formats)
  expect_null(x$ard$analyses[[2L]]$formats)
  expect_identical(x$ard$analyses[[2L]]$statistics, c("N", "mean", "sd", "median", "min", "max"))
  expect_identical(Filter(function(i) i$fn == "plan_digits", x$content)[[1L]]$args,
                   list(continuous = list(mean = 1L, sd = 2L, median = 1L, min = 1L, max = 1L)))
  ard <- pc_ard(x)
  p <- do.call(tpl_param_change, c(list(ard), pc_args))
  t <- pc_tab(p)
  # the template's digits: what its cells used to fix
  fixed <- list(n = "{N:.0f}", `Mean (SD)` = "{mean:.1f} ({sd:.2f})",
                Median = "{median:.1f}", `Min, Max` = "{min:.1f}, {max:.1f}")
  expect_identical(t, pc_tab(do.call(tpl_param_change, c(list(ard), pc_args, list(cells = fixed)))))
  # a parameter's digits, only that one's, by its PARAMCD (on the ARD's by)
  alt <- unique(as.character(adlb$PARAM[adlb$PARAMCD == "ALT"]))
  db <- list(ALT = list(mean = 2, sd = 3, min = 0, max = 0))
  x2 <- tfl_template_expand("param_change", c(pc_args, list(formats = db)))
  expect_identical(Filter(function(i) i$fn == "plan_digits", x2$content)[[1L]]$args$PARAMCD,
                   list(ALT = list(mean = 2L, sd = 3L, min = 0L, max = 0L)))
  expect_error(tfl_template_expand("param_change", c(pc_args, list(formats = list(GLUC = list(mean = 2))))),
               "`formats` names GLUC, not in `params`")
  # (the statistics' own stay the template's: merged key by key)
  expect_identical(Filter(function(i) i$fn == "plan_digits", x2$content)[[1L]]$args$continuous,
                   list(mean = 1L, sd = 2L, median = 1L, min = 1L, max = 1L))
  d <- pc_tab(do.call(tpl_param_change, c(list(ard), pc_args, list(formats = db))))
  if (identical(d, t)) skip("rtfreporter without digits by a row key's value (#794)")
  m <- t$label == "Mean (SD)"
  r <- t$label == "Min, Max"
  a <- t$group1 == alt
  expect_match(d[["Drug X____Value"]][m & a], "^[0-9]+\\.[0-9]{2} \\([0-9]+\\.[0-9]{3}\\)$")
  expect_match(d[["Drug X____Value"]][r & a], "^[0-9]+, [0-9]+$")
  # the other parameter keeps the template's
  expect_identical(d[!a, ], t[!a, ])
  # a statistic given by name, merged; unset: no plan_digits()
  x3 <- tfl_template_expand("param_change", c(pc_args, list(formats = list(mean = 2))))
  expect_identical(Filter(function(i) i$fn == "plan_digits", x3$content)[[1L]]$args$continuous,
                   list(mean = 2L, sd = 2L, median = 1L, min = 1L, max = 1L))
  x4 <- tfl_template_expand("param_change", c(pc_args, list(formats = tfl_unset())))
  expect_false("plan_digits" %in% vapply(x4$content, `[[`, "", "fn"))
  expect_error(tfl_template_expand("param_change", c(pc_args, list(formats = list(list(mean = 2))))),
               "parameter 'formats'")
  expect_error(tfl_template_expand("param_change", c(pc_args, list(formats = list(mean = 1.5)))),
               "whole numbers of decimals")
})

test_that("a report's plan_digits() by parameter: keyed by PARAMCD and its codes, as `formats`", {
  # (the AI kit's instructions said PARAM and its label: the build stopped,
  # plan_digits() names PARAM, which matched nothing)
  pc_skip()
  x <- tfl_template_expand("param_change", pc_args)
  ard <- rtfreporter::normalize_ard(pc_ard(x))
  db <- list(ALT = list(mean = 2, sd = 3, min = 0, max = 0))
  run <- function(...) {
    pc_tab(suppressMessages(spec_content_run(
      spec_output("table", "T-1", content = c(x$content, list(tfl_item("plan_digits", list(...))))),
      ard)))
  }
  t <- pc_tab(do.call(tpl_param_change, c(list(pc_ard(x)), pc_args, list(formats = db))))
  if (identical(t, pc_tab(do.call(tpl_param_change, c(list(pc_ard(x)), pc_args))))) {
    skip("rtfreporter without digits by a row key's value (#794)")
  }
  expect_identical(run(PARAMCD = db), t)
  alt <- "Alanine Aminotransferase (U/L)"
  expect_error(run(PARAM = stats::setNames(db, alt)), "names .PARAM., which matched nothing")
  # tfl_check_spec()'s look at the report: the same key, an error before the build
  ro <- list(kind = "table", ard = x$ard,
             content = c(x$content, list(tfl_item("plan_digits", list(PARAM = stats::setNames(db, alt))))))
  p <- .check_digit_key_rows(ro, "T-1")
  expect_identical(p$level, "error")
  expect_match(p$message, "(TRT01A, PARAMCD, AVISIT)", fixed = TRUE)
  ro$content[[length(ro$content)]]$args <- list(PARAMCD = db)
  expect_null(.check_digit_key_rows(ro, "T-1"))
})
# the Mean (SD) row of the Control columns, a visit a cell: n = 2, n = 1, n = 0
pc_n1_cells <- function(ard, ...) {
  t <- pc_tab(do.call(tpl_param_change, c(list(ard), pc_n1_args, list(...))))
  m <- t$label == "Mean (SD)"
  list(t = t, m = m, value = t[["Control____Value"]][m],
       change = t[["Control____Change from baseline"]][m])
}

test_that("Mean (SD) keeps the mean when a group has one subject: n = 1 prints the mean and `-`, n >= 2 and n = 0 as before (#673)", {
  pc_skip()
  ard <- pc_ard(tfl_template_expand("param_change", pc_n1_args))
  r <- pc_n1_cells(ard)
  ctl <- adlb[adlb$PARAMCD == "ALT" & adlb$TRT01A == "Control" & !is.na(adlb$CHG), ]
  one <- ctl[ctl$AVISIT == "CYCLE 18 DAY 1", ]
  two <- ctl[ctl$AVISIT == "CYCLE 17 DAY 1", ]
  expect_identical(c(nrow(two), nrow(one)), c(2L, 1L))
  # n = 1: the mean, to the template's digits (one decimal), not a blank cell
  expect_identical(r$value[2L], sprintf("%.1f (-)", one$AVAL))
  expect_identical(r$change[2L], sprintf("%.1f (-)", one$CHG))
  # n = 2: the mean and the SD as before
  expect_identical(r$change[1L], sprintf("%.1f (%.2f)", mean(two$CHG), stats::sd(two$CHG)))
  # n = 0: no mean either, the cell stays blank
  expect_true(is.na(r$value[3L]) && is.na(r$change[3L]))
  # every other cell is what the cell without a fallback gave
  old <- list(n = "{N:.0f}", `Mean (SD)` = "{mean} ({sd})", Median = "{median}",
              `Min, Max` = "{min}, {max}")
  o <- pc_n1_cells(ard, cells = old)
  expect_true(is.na(o$value[2L]) && is.na(o$change[2L]))  # (blank at n = 1)
  expect_identical(r$t[!(r$m & r$t$group2 == "CYCLE 18 DAY 1"), ],
                   o$t[!(o$m & o$t$group2 == "CYCLE 18 DAY 1"), ])
  expect_identical(r$t[r$m & r$t$group2 == "CYCLE 18 DAY 1", 1:5],
                   o$t[o$m & o$t$group2 == "CYCLE 18 DAY 1", 1:5])
})

test_that("sd_missing: what prints in place of the SD ('NA', '' for the mean alone); a report's cells are its own", {
  pc_skip()
  ard <- pc_ard(tfl_template_expand("param_change", pc_n1_args))
  one <- adlb[adlb$PARAMCD == "ALT" & adlb$TRT01A == "Control" & adlb$AVISIT == "CYCLE 18 DAY 1" &
                !is.na(adlb$CHG), ]
  expect_identical(pc_n1_cells(ard, sd_missing = "NA")$value[2L], sprintf("%.1f (NA)", one$AVAL))
  r <- pc_n1_cells(ard, sd_missing = "")
  expect_identical(r$value[2L], sprintf("%.1f", one$AVAL))
  expect_identical(r$change[2L], sprintf("%.1f", one$CHG))
  # (n = 2 and n = 0 do not change)
  d <- pc_n1_cells(ard)
  expect_identical(r$value[c(1L, 3L)], d$value[c(1L, 3L)])
  expect_identical(r$t[r$t$group2 != "CYCLE 18 DAY 1", ], d$t[d$t$group2 != "CYCLE 18 DAY 1", ])
  # the mark is a text without braces
  expect_error(tfl_template_expand("param_change", c(pc_n1_args, list(sd_missing = "{sd}"))), "sd_missing")
  expect_error(tfl_template_expand("param_change", c(pc_n1_args, list(sd_missing = c("a", "b")))), "sd_missing")
  # a report that sets `cells` itself is not touched
  own <- list(n = "{N:.0f}", `Mean (SD)` = "{mean:.1f} ({sd:.2f})", Median = "{median}",
              `Min, Max` = "{min}, {max}")
  expect_identical(pc_n1_cells(ard, cells = own, sd_missing = "NA")$value[2L], NA_character_)
})

test_that("the fallback cell takes the template's digits and a parameter's own, as the first does", {
  pc_skip()
  a1 <- pc_n1_args
  a1$visits <- a1$visits[1:2]
  ard <- pc_ard(tfl_template_expand("param_change", a1))
  p <- do.call(tpl_param_change, c(list(ard), a1))
  t <- pc_tab(p)
  v1 <- t$label == "Mean (SD)" & t$group2 == "CYCLE 17 DAY 1"
  v2 <- t$label == "Mean (SD)" & t$group2 == "CYCLE 18 DAY 1"
  # the template's: one decimal for the mean, two for the SD
  expect_match(t[["Control____Value"]][v1], "^[0-9]+\\.[0-9] \\([0-9]+\\.[0-9]{2}\\)$")
  expect_match(t[["Control____Value"]][v2], "^[0-9]+\\.[0-9] \\(-\\)$")
  # a parameter's own (its map in `formats`), on both forms
  db <- list(ALT = list(mean = 2, sd = 3))
  d <- pc_tab(do.call(tpl_param_change, c(list(ard), a1, list(formats = db))))
  if (identical(d, t)) skip("rtfreporter without digits by a row key's value (#794)")
  expect_match(d[["Control____Value"]][v1], "^[0-9]+\\.[0-9]{2} \\([0-9]+\\.[0-9]{3}\\)$")
  expect_match(d[["Control____Value"]][v2], "^[0-9]+\\.[0-9]{2} \\(-\\)$")
  d0 <- pc_tab(do.call(tpl_param_change, c(list(ard), a1, list(formats = db, sd_missing = ""))))
  expect_match(d0[["Control____Value"]][v2], "^[0-9]+\\.[0-9]{2}$")
  # the same two forms as cells a report sets
  both <- list(n = "{N:.0f}", `Mean (SD)` = c("{mean:.1f} ({sd:.2f})", "{mean:.1f} (-)"),
               Median = "{median}", `Min, Max` = "{min}, {max}")
  expect_identical(t, pc_tab(do.call(tpl_param_change, c(list(ard), a1, list(cells = both)))))
})

test_that("the arm and its N over its two columns", {
  pc_skip()
  x <- tfl_template_expand("param_change", pc_args)
  p <- do.call(tpl_param_change, c(list(pc_ard(x)), pc_args))
  f <- tempfile(fileext = ".rtf")
  on.exit(unlink(f))
  suppressWarnings(suppressMessages(rtfreporter::generate_rtfreport(
    rtfreporter::rtf_tables(rtfreporter::rtf_document(), rtfreporter::plan_apply(p)), f)))
  r <- paste(readLines(f), collapse = "\n")
  n <- sum(adsl$SAFFL == "Y" & adsl$TRT01A == "Drug X")
  expect_match(r, sprintf("Drug X\\line (N=%d)", n), fixed = TRUE)
  expect_false(grepl("N=NA", r, fixed = TRUE))
})

test_that("A (the call) = B (the items as the report's content)", {
  pc_skip()
  for (lay in c("cols", "rows")) {
    a <- c(pc_args, layout = lay)
    x <- tfl_template_expand("param_change", a)
    ard <- pc_ard(x)
    ta <- pc_tab(do.call(tpl_param_change, c(list(ard), a)))
    b <- suppressMessages(spec_content_run(spec_output("table", "T-1", content = x$content),
                                              rtfreporter::normalize_ard(ard)))
    expect_identical(pc_tab(b), ta, info = lay)
  }
})

test_that("cells as items ({label, template}); a page a parameter, named in the titles", {
  x <- tfl_template_expand("param_change", c(pc_args, list(cells = list(
    list(label = "n", template = "{N:.0f}"), list(label = "Mean", template = "{mean:.1f}")))))
  cl <- Filter(function(i) i$fn == "plan_cells", x$content)[[1L]]$args$continuous
  expect_identical(cl, list(n = "{N:.0f}", Mean = "{mean:.1f}"))
  expect_error(tfl_template_expand("param_change", c(pc_args, list(cells = list(
    list(name = "n", cell = "{N}"))))), "label: , template:")
  pg <- Filter(function(i) i$fn == "plan_paginate_rows", x$content)[[1L]]$args
  expect_identical(pg$page_by, "group1")
  expect_identical(pg$heading, "Parameter: {value}")
  y <- tfl_template_expand("param_change", c(pc_args, list(page_by = FALSE)))
  pg <- Filter(function(i) i$fn == "plan_paginate_rows", y$content)[[1L]]$args
  expect_null(pg$page_by)
  expect_false("plan_hide" %in% vapply(y$content, `[[`, "", "fn"))
})

test_that("a page a parameter: the parameter's name in the titles, once a page", {
  pc_skip()
  # (the parameters' text from the study's PARAMCD code list)
  cl <- list(PARAMCD = list(list(value = "ALT", label = "Alanine Aminotransferase (U/L)"),
                            list(value = "AST", label = "Aspartate Aminotransferase (U/L)")))
  pc0 <- pc_args[setdiff(names(pc_args), "param_labels")]
  x <- tfl_template_expand("param_change", pc0, codelists = cl)
  p <- do.call(tpl_param_change, c(list(pc_ard(x)), pc0, list(codelists = cl)))
  f <- tempfile(fileext = ".rtf")
  on.exit(unlink(f))
  suppressWarnings(suppressMessages(rtfreporter::generate_rtfreport(
    rtfreporter::rtf_tables(rtfreporter::rtf_document(), rtfreporter::plan_apply(p)), f)))
  r <- readLines(f)
  expect_length(grep("Parameter: Alanine Aminotransferase (U/L)", r, fixed = TRUE), 1L)
  expect_length(grep("Parameter: Aspartate Aminotransferase (U/L)", r, fixed = TRUE), 1L)
  expect_length(grep("Alanine Aminotransferase (U/L)", r, fixed = TRUE), 1L)
})
pch_hdr <- function(args, ...) {
  x <- tfl_template_expand("param_change", utils::modifyList(pc_args, args))
  h <- Filter(function(i) i$fn == "plan_col_header", x$content)[[1L]]$args$header
  h
}

test_that("heading: the stub's cell in the header, on the second row with cols, the only row with rows", {
  pc_skip()
  # no heading: the header as it was
  for (lay in c("cols", "rows")) {
    h <- pch_hdr(list(layout = lay))
    expect_false("row_label" %in% unlist(lapply(h, `[[`, "cols")))
    expect_length(h, if (lay == "cols") 2L else 1L)
  }
  hc <- pch_hdr(list(heading = "Visit / Statistic"))
  expect_identical(hc[[2L]], list(line = "2", cols = "row_label", text = "Visit / Statistic"))
  expect_length(hc, 3L)
  hr <- pch_hdr(list(layout = "rows", heading = "Visit / Statistic"))
  expect_identical(hr[[1L]], list(line = "1", cols = "row_label", text = "Visit / Statistic"))
  expect_length(hr, 2L)
  # built: in the printed header, in the stub's cell of the table and the RTF
  for (lay in c("cols", "rows")) {
    r <- pch_run(args = list(layout = lay, heading = "Visit / Statistic"))
    expect_match(r$rtf, "Visit / Statistic", fixed = TRUE)
    expect_match(r$code, "Visit / Statistic", fixed = TRUE)
    # (the same table, the stub column's header the only difference)
    r0 <- pch_run(args = list(layout = lay))
    expect_false(grepl("Visit / Statistic", r0$rtf, fixed = TRUE))
    expect_identical(r$tab, r0$tab)
  }
  p <- do.call(tpl_param_change, c(list(pc_ard(tfl_template_expand("param_change", pc_args))),
                                   pc_args, list(heading = "Visit / Statistic")))
  expect_s3_class(p, "table_plan")
})

test_that("heading with no study plan_stub (extends: none, tpl_param_change()) builds: the template names the stub", {
  pc_skip()
  for (lay in c("cols", "rows")) {
    # no heading: no plan_stub of the template's (the expansion as it was)
    x0 <- tfl_template_expand("param_change", utils::modifyList(pc_args, list(layout = lay)))
    expect_false("plan_stub" %in% vapply(x0$content, `[[`, "", "fn"))
    r <- pch_run(args = list(layout = lay, heading = "Visit / Statistic"), extends = "none")
    expect_match(r$rtf, "Visit / Statistic", fixed = TRUE)
    a <- c(pc_args, layout = lay, heading = "Visit / Statistic")
    p <- do.call(tpl_param_change, c(list(pc_ard(tfl_template_expand("param_change", a))), a))
    expect_identical(pc_tab(p), r$tab)
  }
  # a study's own plan_stub wins, the template supplies only the name (the
  # study's: its copy's style_table card, canon 12-01 :515)
  s <- series_study()
  set_series_cards(s$dir, "  - plan_stub: {name: stub_x, indent: 3}")
  s <- tfl_read_study_spec(s$dir)
  o <- tfl_set_report_set(tfl_output("T-PCH", "table",
                  template = c(list(name = "param_change"), utils::modifyList(pc_args, list(heading = "H")))), "SAF")
  ro <- tfl_resolve_output(o, s)
  st <- Filter(function(it) it$fn == "plan_stub", ro$content)
  expect_length(st, 1L)
  expect_identical(st[[1L]]$args$indent, 3L)
  expect_identical(st[[1L]]$args$name, "stub_x")
})

test_that("a where with | keeps its brackets: only the selected parameter's records", {
  x <- tfl_template_expand("param_change", list(population = "SAF", by = "TRT01A", data = "ADLB", params = "ALT",
                                                where = "ONTRTFL == \"Y\" | ABLFL == \"Y\""))
  w <- as.character(x$ard$analysis_data[[2L]]$where)
  expect_identical(w, "(ONTRTFL == \"Y\" | ABLFL == \"Y\") & PARAMCD %in% c(\"ALT\")")
  kept <- adlb[eval(parse(text = w), adlb), ]
  expect_gt(nrow(kept), 0L)
  expect_identical(unique(kept$PARAMCD), "ALT")
  # no | : as before, no brackets
  y <- tfl_template_expand("param_change", list(population = "SAF", by = "TRT01A", data = "ADLB", params = "ALT",
                                                where = "ONTRTFL == \"Y\""))
  expect_identical(as.character(y$ard$analysis_data[[2L]]$where),
                   "ONTRTFL == \"Y\" & PARAMCD %in% c(\"ALT\")")
})

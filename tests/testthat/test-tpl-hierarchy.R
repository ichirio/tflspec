# tflspec_v1/t_hierarchy: the series base template for the records of
# any dataset counted in a hierarchy.  The package's sample data
# (fictional) only.

hier_skip <- function() {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("rtfreporter")
}

# A study of the sample data: ADSL and ADAE, the sample-01 copy of the
# series (its page and cards, fixtures/twin/series/)
hier_study <- function(d) {
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adae")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)),
                     file.path(d, "adam", paste0(x, ".xpt")))
  }
  .test_study_init(d, adam = "adam", study_id = "HIER-1")
  copy_series_templates(d, series = "tflspec_v1", dir = test_path("fixtures", "twin", "series"))
  d
}

# A report of the template: `tpl` the lines under `template:` (after its
# name), `data` the lines of the report's own data rows
hier_report <- function(id, tpl, data = character(), codelists = character()) {
  c(paste0("id: ", id), "kind: table", "label: Records by hierarchy",
    "codelists:", "  TRT01A:", "    - value: Drug X", "    - value: Control", codelists,
    "template:", "  name: tflspec_v1/t_hierarchy", "  population: SAF", tpl,
    if (length(data)) c("data:", data))
}

# The report written to the study, as its code SPEC; its ARD and RTF
hier_run <- function(d, id, lines, rtf = TRUE) {
  f <- file.path(d, "spec", "outputs", paste0(id, ".yml"))
  writeLines(lines, f)
  invisible(copy_series_templates(d, series = "tflspec_v1"))
  st <- tfl_read_study_spec(d)
  tfl_write_output(tfl_template_to_spec(tfl_read_output(f), st), f)
  st <- tfl_read_study_spec(d)
  ard <- suppressMessages(tfl_build_ard(st, dir = d, output_id = id, save = FALSE))
  list(ard = ard, rtf = if (rtf) tfl_run_output(id, dir = d))
}

# An ARD's rows as text, the analysis ids renamed (AE_ANY -> ANY ...)
hier_ard <- function(a) {
  a <- as.data.frame(a)
  a$analysis_id <- sub("^AE_", "", a$analysis_id)
  cols <- c("analysis_id", grep("^group[0-9]+(_level)?$", names(a), value = TRUE),
            "variable", "variable_level", "stat_name", "stat", "stat_fmt")
  cols <- intersect(cols, names(a))
  cell <- function(v) if (is.list(v)) vapply(v, function(x)
    if (is.null(x) || !length(x)) "" else paste(format(unlist(x), digits = 15), collapse = "|"), "")
    else ifelse(is.na(v), "", as.character(v))
  do.call(paste, c(lapply(a[cols], cell), sep = " / "))
}

hier_tpl <- c("  from: ADAE",
              "  by: [TRT01A]",
              "  hierarchy: [AEBODSYS, AEDECOD]")
hier_teae <- c("  - id: rec_sub", "    where: !r TRTEMFL == \"Y\"")

test_that("t_hierarchy on ADAE gives the AE code SPEC's ARD (ae_soc_pt's) and an RTF", {
  hier_skip()
  d <- hier_study(file.path(tempdir(), "hier-ae"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  h <- hier_run(d, "H-1", hier_report("H-1", hier_tpl, hier_teae))
  # (the code SPEC twin of the retired ae_soc_pt template, test-template-twin.R)
  x <- readLines(test_path("fixtures", "twin", "T-14-3-1C.yml"))
  x <- sub("^id: T-14-3-1C$", "id: A-1", x)
  a <- hier_run(d, "A-1", x, rtf = FALSE)
  expect_identical(unique(as.character(h$ard$analysis_id)), c("BIGN", "ANY", "L1", "L2"))
  expect_identical(hier_ard(h$ard), hier_ard(a$ard))
  expect_true(file.exists(h$rtf))
  expect_true(any(grepl("Subjects with at least one event", readLines(h$rtf, warn = FALSE))))
})

test_that("t_hierarchy: analysis_ids rename the depths", {
  hier_skip()
  d <- hier_study(file.path(tempdir(), "hier-ids"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  h <- hier_run(d, "H-2", hier_report("H-2", c(hier_tpl, "  analysis_ids: {ANY: AEANY, L2: AEPT}"),
                                      hier_teae), rtf = FALSE)
  expect_identical(unique(as.character(h$ard$analysis_id)), c("BIGN", "AEANY", "L1", "AEPT"))
})

test_that("SR0761 SR0764 t_hierarchy: from and hierarchy default to ADAE's SOC and PT (D4); by stays required", {
  rep <- function(tpl) list(id = "X", kind = "table",
                            template = c(list(name = "tflspec_v1/t_hierarchy"), tpl))
  r <- tfl_template_resolve(rep(list(by = "TRT01A")))
  expect_identical(r$ard$analysis_data[[2L]]$from, "ADAE")
  a <- tfl_arg_defs(template = "tflspec_v1/t_hierarchy")
  expect_false(any(a$required[a$name %in% c("from", "hierarchy")]))
  expect_identical(unlist(a$default[[which(a$name == "hierarchy")]]), c("AEBODSYS", "AEDECOD"))
  expect_error(tfl_template_resolve(rep(list(from = "ADAE"))), "tflspec_v1/t_hierarchy needs by", fixed = TRUE)
  # the filters: none by default, the rows' where when given (canon 12-07)
  expect_null(r$ard$analysis_data[[2L]]$where)
  r <- tfl_template_resolve(rep(list(by = "TRT01A", where = tfl_r("AESER == \"Y\""),
                                     subject_where = tfl_r("AGE >= 65"))))
  expect_identical(as.character(r$ard$analysis_data[[2L]]$where), "AESER == \"Y\"")
  expect_identical(as.character(r$ard$analysis_data[[1L]]$where), "AGE >= 65")
})

test_that("SR0754 t_hierarchy: sort_column orders the rows by one arm's count", {
  hier_skip()
  d <- hier_study(file.path(tempdir(), "hier-sort"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  # the keys: the arm's count, the SOC by its own
  r <- tfl_template_resolve(
    list(id = "X", kind = "table", template = list(
      name = "tflspec_v1/t_hierarchy", from = "ADAE", by = "TRT01A",
      hierarchy = c("AEBODSYS", "AEDECOD"), sort_column = "Control")))
  keys <- Filter(function(i) identical(i$fn, "plan_sort"), r$content)
  expect_identical(as.character(unlist(keys[[1L]]$args$keys)),
                   c(".overall", "-n@group1[Control]", "group1", ".depth", "-n[Control]", "label"))
  h <- hier_run(d, "H-3", hier_report("H-3", c(hier_tpl, "  sort_column: Control"),
                                      hier_teae))
  ae <- tflspec::adae[tflspec::adae$TRTEMFL %in% "Y" & tflspec::adae$TRT01A %in% "Control", ]
  n <- tapply(ae$USUBJID, as.character(ae$AEBODSYS), function(u) length(unique(u)))
  want <- names(n)[order(-n, names(n))]
  txt <- paste(readLines(h$rtf, warn = FALSE), collapse = "\n")
  pos <- vapply(want, function(s) regexpr(s, txt, fixed = TRUE)[[1L]], 0)
  expect_true(all(pos > 0))
  expect_identical(order(pos), seq_along(want))
})

test_that("t_hierarchy: empty_text prints when no record is left; none when unset", {
  hier_skip()
  d <- hier_study(file.path(tempdir(), "hier-empty"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  none <- c("  - id: rec_sub", "    where: !r TRTEMFL == \"Z\"")
  h <- hier_run(d, "H-4", hier_report("H-4", hier_tpl, none))
  x <- readLines(h$rtf, warn = FALSE)
  expect_true(any(grepl("No observations meet the reporting criteria.", x, fixed = TRUE)))
  # the sentence alone (spec 3-1-13 SR1276, 3-10-8 SR0756): no column
  # header, no overall row beside it
  expect_false(any(grepl("Subjects with at least one event", x, fixed = TRUE)))
  expect_false(any(grepl("(N=", x, fixed = TRUE)))
  # a report's own sentence
  h <- hier_run(d, "H-5", hier_report("H-5", c(hier_tpl, "  empty_text: No events."), none))
  expect_true(any(grepl("No events.", readLines(h$rtf, warn = FALSE), fixed = TRUE)))
  # unset: no plan_empty card
  r <- tfl_template_resolve(
    list(id = "X", kind = "table", template = list(
      name = "tflspec_v1/t_hierarchy", from = "ADAE", by = "TRT01A",
      hierarchy = "AEDECOD", empty_text = tfl_unset())))
  expect_false("plan_empty" %in% vapply(r$content, function(i) i$fn, ""))
  # the default: the series' sentence, alone (position replace)
  z <- tfl_template_resolve(
    list(id = "X", kind = "table", template = list(
      name = "tflspec_v1/t_hierarchy", from = "ADAE", by = "TRT01A", hierarchy = "AEDECOD")))
  e <- Filter(function(i) identical(i$fn, "plan_empty"), z$content)
  expect_identical(e[[1L]]$args[c("text", "position")],
                   list(text = "No observations meet the reporting criteria.", position = "replace"))
  y <- tfl_template_resolve(
    list(id = "X", kind = "table", template = list(
      name = "tflspec_v1/t_hierarchy", from = "ADAE", by = "TRT01A",
      hierarchy = "AEDECOD", empty_text = "")))
  expect_false("plan_empty" %in% vapply(y$content, function(i) i$fn, ""))
})

test_that("t_hierarchy: min_pct filters the rows; total needs the Total column", {
  hier_skip()
  d <- hier_study(file.path(tempdir(), "hier-pct"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  all <- hier_run(d, "H-6", hier_report("H-6", hier_tpl, hier_teae), rtf = FALSE)
  few <- hier_run(d, "H-7", hier_report("H-7", c(hier_tpl, "  min_pct: 20"), hier_teae), rtf = FALSE)
  rows <- function(a) length(unique(as.character(unlist(as.data.frame(a)$variable_level))))
  # SR0755: only rows at or above min_pct stay
  expect_lt(rows(few$ard), rows(all$ard))
  p <- as.data.frame(few$ard)
  p <- p[p$analysis_id == "L2" & p$stat_name == "p", ]
  top <- tapply(vapply(p$stat, function(s) as.numeric(unlist(s))[1L], 0),
                vapply(p$variable_level, function(s) as.character(unlist(s))[1L], ""), max)
  expect_true(all(top >= 0.2))
  tot <- hier_run(d, "H-9", hier_report("H-9", c(hier_tpl, "  total: true", "  min_pct: 20",
                                                   "  min_pct_in: total"), hier_teae))
  expect_true(any(grepl("Total", readLines(tot$rtf, warn = FALSE), fixed = TRUE)))
  expect_error(hier_run(d, "H-8", hier_report("H-8", c(hier_tpl, "  min_pct: 20",
                                                         "  min_pct_in: total"), hier_teae),
                        rtf = FALSE), "Total")
})

# (the sample data's risk difference and worst level: test-tpl-hierarchy.R's
# study and report helpers)
hier_helpers <- function() tflspec:::.helpers_env()

# the first value of each cell of a list column, as text
hier_chr <- function(x) vapply(x, function(v) if (length(v)) as.character(unlist(v))[1L] else NA_character_, "")

test_that("SR1001 ratesci's MOVER-Wilson risk difference is DescTools' Newcombe score interval", {
  skip_if_not_installed("ratesci")
  skip_if_not_installed("DescTools")
  x1 <- c(12, 0, 30); n1 <- c(50, 40, 60); x2 <- c(5, 3, 41); n2 <- c(45, 40, 70)
  e <- ratesci::moverci(x1, n1, x2, n2, contrast = "RD", type = "wilson", level = 0.95)$estimates
  for (i in seq_along(x1)) {
    ref <- getExportedValue("DescTools", "BinomDiffCI")(x1[i], n1[i], x2[i], n2[i], method = "score")
    expect_equal(unname(c(e[i, "est"], e[i, "lower"], e[i, "upper"])), unname(ref[1, ]), tolerance = 1e-6)
  }
})

test_that("SR0999 SR1000 SR1002 t_hierarchy: risk_diff adds the RD analyses, a difference and its interval a row", {
  hier_skip()
  skip_if_not_installed("ratesci")
  d <- hier_study(file.path(tempdir(), "hier-rd"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  h <- hier_run(d, "H-10", hier_report("H-10", c(hier_tpl, "  ref_group: Control",
                                                 "  compare: [Drug X]"), hier_teae))
  a <- as.data.frame(h$ard)
  expect_identical(unique(as.character(a$analysis_id)),
                   c("BIGN", "ANY", "L1", "L2", "RD_ANY", "RD_L1", "RD_L2"))
  rd <- a[a$analysis_id == "RD_ANY", ]
  expect_true(all(rd$context == "diff_hierarchical"))
  expect_setequal(as.character(rd$stat_name), c("estimate", "conf.low", "conf.high"))
  # (the any row's: the arms' counts of subjects and their N)
  s <- a[a$analysis_id == "ANY" & a$variable == "..ard_hierarchical_overall..", ]
  val <- function(arm, nm) as.numeric(unlist(s$stat[hier_chr(s$group1_level) %in% arm & s$stat_name == nm]))
  x <- c(val("Drug X", "n"), val("Control", "n")); n <- c(val("Drug X", "N"), val("Control", "N"))
  est <- as.numeric(unlist(rd$stat[rd$stat_name == "estimate"]))
  expect_equal(est, x[1] / n[1] - x[2] / n[2])
  ci <- ratesci::moverci(x[1], n[1], x[2], n[2], contrast = "RD", type = "wilson")$estimates
  expect_equal(as.numeric(unlist(rd$stat[rd$stat_name == "conf.low"])), unname(ci[1, "lower"]))
  expect_equal(as.numeric(unlist(rd$stat[rd$stat_name == "conf.high"])), unname(ci[1, "upper"]))
  expect_true(any(grepl("Risk difference", readLines(h$rtf, warn = FALSE), fixed = TRUE)))
  # (compare not written: the other group of two, as written; with three or more groups, a stop naming them)
  arms <- unique(stats::na.omit(as.character(tflspec::adsl$TRT01A)))
  if (length(arms) == 2L) {
    h2 <- hier_run(d, "H-10b", hier_report("H-10b", c(hier_tpl, "  ref_group: Control"), hier_teae), rtf = FALSE)
    expect_identical(as.data.frame(h2$ard)$stat, as.data.frame(h$ard)$stat)
  } else {
    e <- tryCatch(hier_run(d, "H-10b", hier_report("H-10b", c(hier_tpl, "  ref_group: Control"), hier_teae),
                           rtf = FALSE), error = conditionMessage)
    expect_match(e, "write the group compared with the control group (Control) in `compare`", fixed = TRUE)
    for (g in setdiff(arms, "Control")) expect_match(e, g, fixed = TRUE)
  }
})

# A study of three groups: every third subject of the sample's Drug X in a third group, Drug Y
# (ADSL's and ADAE's TRT01A, TRTA the same)
hier_study3 <- function(d) {
  hier_study(d)
  for (x in c("adsl", "adae")) {
    a <- tflspec:::.ai_chr(getExportedValue("tflspec", x))
    drugy <- a$USUBJID %in% unique(tflspec::adsl$USUBJID[tflspec::adsl$TRT01A == "Drug X"])[c(TRUE, FALSE, FALSE)]
    a$TRT01A[drugy] <- "Drug Y"
    haven::write_xpt(a, file.path(d, "adam", paste0(x, ".xpt")))
  }
  d
}

test_that("SR1464 t_hierarchy: a difference column for each group compared, each the one comparison's numbers", {
  hier_skip()
  skip_if_not_installed("ratesci")
  d <- hier_study3(file.path(tempdir(), "hier-rd3"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  cl <- c("  TRT01A:", "    - value: Control", "    - value: Drug X", "    - value: Drug Y")
  rep3 <- function(id, tpl) { r <- hier_report(id, tpl, hier_teae); i <- grep("^codelists:", r); c(r[seq_len(i)], cl, r[-seq_len(i + 3L)]) }
  two <- hier_run(d, "H-12", rep3("H-12", c(hier_tpl, "  ref_group: Control", "  compare: [Drug X, Drug Y]")))
  x <- as.data.frame(two$ard)
  rd <- x[x$analysis_id == "RD_ANY", ]
  expect_setequal(unique(rd$COMPARISON), c("Drug X vs Control", "Drug Y vs Control"))
  # (each pair: the numbers of the group's and the control group's counts, as ratesci gives them)
  s <- x[x$analysis_id == "ANY" & x$variable == "..ard_hierarchical_overall..", ]
  val <- function(arm, nm) as.numeric(unlist(s$stat[hier_chr(s$group1_level) %in% arm & s$stat_name == nm]))
  for (g in c("Drug X", "Drug Y")) {
    est <- as.numeric(unlist(rd$stat[rd$COMPARISON == paste(g, "vs Control") & rd$stat_name == "estimate"]))
    expect_equal(est, val(g, "n") / val(g, "N") - val("Control", "n") / val("Control", "N"))
    ci <- ratesci::moverci(val(g, "n"), val(g, "N"), val("Control", "n"), val("Control", "N"),
                           contrast = "RD", type = "wilson")$estimates
    expect_equal(as.numeric(unlist(rd$stat[rd$COMPARISON == paste(g, "vs Control") & rd$stat_name == "conf.low"])),
                 unname(ci[1, "lower"]))
  }
  # (the heading: each pair's names over the same two lines; one column's width each)
  txt <- paste(readLines(two$rtf, warn = FALSE), collapse = "\n")
  expect_match(txt, "Drug X vs Control", fixed = TRUE)
  expect_match(txt, "Drug Y vs Control", fixed = TRUE)
  # (one comparison, in a study of three groups: no pair's column, the table as with two groups)
  one <- hier_run(d, "H-13", rep3("H-13", c(hier_tpl, "  ref_group: Control", "  compare: [Drug Y]")))
  expect_false("COMPARISON" %in% names(as.data.frame(one$ard)))
  # (the one comparison's heading names its pair, as the group columns' names)
  expect_match(paste(readLines(one$rtf, warn = FALSE), collapse = ""), "Drug Y vs Control", fixed = TRUE)
  y <- as.data.frame(one$ard); y <- y[y$analysis_id == "RD_ANY", ]
  expect_identical(y$stat, rd$stat[rd$COMPARISON == "Drug Y vs Control"])
  # (with a Total column, a page_by and min_pct the pairs are the same numbers)
  tot <- hier_run(d, "H-14", rep3("H-14", c(hier_tpl, "  ref_group: Control", "  compare: [Drug X, Drug Y]",
                                             "  total: true", "  min_pct: 5")), rtf = FALSE)
  tx <- as.data.frame(tot$ard)
  expect_setequal(unique(tx$COMPARISON[tx$analysis_id == "RD_ANY"]), c("Drug X vs Control", "Drug Y vs Control"))
  expect_identical(tx$stat[tx$analysis_id == "RD_ANY" & tx$COMPARISON == "Drug Y vs Control"],
                   rd$stat[rd$COMPARISON == "Drug Y vs Control"])
  # (compare not written: the groups of the report's code list but the control group, as written)
  all3 <- hier_run(d, "H-15", rep3("H-15", c(hier_tpl, "  ref_group: Control")), rtf = FALSE)
  ax <- as.data.frame(all3$ard)
  expect_identical(ax$stat[ax$analysis_id == "RD_ANY"], rd$stat)
  expect_setequal(unique(ax$COMPARISON[ax$analysis_id == "RD_ANY"]), c("Drug X vs Control", "Drug Y vs Control"))
  # (no code list of the by variable and compare not written: the program says one_other, so that
  # three groups in the data stop and name themselves)
  post_of <- function(id) {
    r <- tfl_template_resolve(list(id = id, kind = "table", template = list(
      name = "tflspec_v1/t_hierarchy", from = "ADAE", by = "TRT01A", hierarchy = c("AEBODSYS", "AEDECOD"),
      ref_group = "Control")))
    paste(unlist(r), collapse = " ")
  }
  expect_match(post_of("H-16"), "one_other = TRUE", fixed = TRUE)
})

test_that("SR1483 t_hierarchy: the difference column's heading names the pair, a code list's labels, also a whole col_header of the report", {
  rs <- function(..., cl = list(TRT01A = list(list(value = "C", label = "Placebo"), list(value = "X", label = "Drug X")))) {
    tfl_template_resolve(list(id = "X", kind = "table", codelists = cl, template = list(
      name = "tflspec_v1/t_hierarchy", from = "ADAE", by = "TRT01A", hierarchy = c("AEBODSYS", "AEDECOD"), ...)))
  }
  hd <- function(r) r$content[[which(vapply(r$content, function(it) identical(it$id, "header"), NA))]]$args$header
  h <- hd(rs(ref_group = "C"))
  # (compare not written, two groups: the labels of the code list, the codes the column)
  expect_identical(h[[length(h)]]$text, "Drug X vs Placebo\nRisk difference (%)\n(95% CI)")
  expect_identical(h[[length(h)]]$cols, "risk_diff")
  # (several: each column named by its pair's codes)
  h2 <- hd(rs(ref_group = "C", compare = c("X", "Y"), cl = list(TRT01A = list("C", "X", "Y"))))
  expect_identical(vapply(tail(h2, 2L), function(c) c$cols, ""), c("X vs C", "Y vs C"))
  # (a whole col_header of the report names the pairs by the same words)
  cells <- list(list(line = "1", cols = "row_label"), list(line = "1", cols = ".values", span = "each", text = "{col}"),
                list(line = "1", cols = "X vs C", text = "RD"), list(line = "1", cols = "Y vs C", text = "RD"))
  expect_no_error(rs(ref_group = "C", compare = c("X", "Y"), col_header = cells, cl = list(TRT01A = list("C", "X", "Y"))))
})

test_that("SR1464 t_hierarchy: compare not written, with a Total column: the groups are the by variable's, at one, two and three levels", {
  hier_skip()
  skip_if_not_installed("ratesci")
  rd_of <- function(run) { x <- as.data.frame(run$ard); x <- x[grepl("^RD_", x$analysis_id), ]; x[c("analysis_id", "stat_name", "stat")] }
  cl3 <- c("  TRT01A:", "    - value: Control", "    - value: Drug X", "    - value: Drug Y")
  rep_cl <- function(id, tpl, cl) { r <- hier_report(id, tpl, hier_teae); i <- grep("^codelists:", r); c(r[seq_len(i)], cl, r[-seq_len(i + 3L)]) }
  levels3 <- list(c("AEBODSYS"), c("AEBODSYS", "AEDECOD"), c("AEBODSYS", "AEDECOD", "AETOXGR"))
  tpl_for <- function(h, ...) c("  from: ADAE", "  by: [TRT01A]", paste0("  hierarchy: [", paste(h, collapse = ", "), "]"),
                                "  ref_group: Control", "  total: true", ...)
  # (two groups, no code list: the other one, as written)
  d2 <- hier_study(file.path(tempdir(), "hier-tot2"))
  on.exit(unlink(d2, recursive = TRUE), add = TRUE)
  for (k in seq_along(levels3)) {
    a <- hier_run(d2, paste0("H-4", k), hier_report(paste0("H-4", k), tpl_for(levels3[[k]]), hier_teae), rtf = FALSE)
    b <- hier_run(d2, paste0("H-5", k), hier_report(paste0("H-5", k), tpl_for(levels3[[k]], "  compare: [Drug X]"), hier_teae), rtf = FALSE)
    expect_gt(nrow(rd_of(a)), 0L)
    expect_identical(rd_of(a), rd_of(b))
  }
  # (three groups with a code list of all three: a column each, as written)
  d3 <- hier_study3(file.path(tempdir(), "hier-tot3"))
  on.exit(unlink(d3, recursive = TRUE), add = TRUE)
  for (k in seq_along(levels3)) {
    a <- hier_run(d3, paste0("H-6", k), rep_cl(paste0("H-6", k), tpl_for(levels3[[k]]), cl3), rtf = FALSE)
    b <- hier_run(d3, paste0("H-7", k), rep_cl(paste0("H-7", k), tpl_for(levels3[[k]], "  compare: [Drug X, Drug Y]"), cl3), rtf = FALSE)
    expect_gt(nrow(rd_of(a)), 0L)
    expect_identical(rd_of(a), rd_of(b))
  }
})

test_that("SR1483 t_hierarchy: no way to two difference columns with the same heading (compare not written)", {
  hier_skip()
  skip_if_not_installed("ratesci")
  d <- hier_study3(file.path(tempdir(), "hier-rd4"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  cl3 <- c("  TRT01A:", "    - value: Control", "    - value: Drug X", "    - value: Drug Y")
  cl2 <- c("  TRT01A:", "    - value: Control", "    - value: Drug X")
  rep_cl <- function(id, tpl, cl) { r <- hier_report(id, tpl, hier_teae); i <- grep("^codelists:", r); c(r[seq_len(i)], cl, r[-seq_len(i + 3L)]) }
  stops <- function(id, tpl, cl) tryCatch({ hier_run(d, id, rep_cl(id, tpl, cl), rtf = FALSE); "no stop" }, error = conditionMessage)
  base <- c(hier_tpl, "  ref_group: Control")
  # (no code list: the groups are found when the program runs; three groups stop and are named)
  e <- stops("H-20", base, character())
  expect_match(e, "write the groups compared with the control group (Control) in `compare`", fixed = TRUE)
  expect_match(e, "Drug X", fixed = TRUE)
  expect_match(e, "Drug Y", fixed = TRUE)
  # (a code list that lacks a group of the data: the same)
  e <- stops("H-21", base, cl2)
  expect_match(e, "code list", fixed = TRUE)
  expect_match(e, "Drug Y", fixed = TRUE)
  # (a code list of all three: a column and a heading each)
  expect_identical(stops("H-22", base, cl3), "no stop")
  # (a report's own col_header naming one pair only, two compared: stops, naming the other)
  one_pair <- c("  col_header:", "    - {line: '1', cols: row_label}", "    - {line: '1', cols: .values, span: each, text: '{col}'}",
                "    - {line: '1', cols: Drug X vs Control, text: RD}")
  e <- stops("H-23", c(base, "  compare: [Drug X, Drug Y]", one_pair), cl3)
  expect_match(e, "Drug Y vs Control", fixed = TRUE)
  # (the same group twice in compare)
  expect_match(stops("H-24", c(base, "  compare: [Drug X, Drug X]"), cl3), "two rows|twice")
})

test_that("SR1483 t_hierarchy: a group (or the control group) with no subject on a page: its difference cells are a dash", {
  hier_skip()
  skip_if_not_installed("ratesci")
  # (a study whose group `only` has female subjects only: the males' page has none of it)
  paged <- function(only, id) {
    d <- hier_study(file.path(tempdir(), paste0("hier-", id)))
    ds <- tflspec:::.ai_chr(tflspec::adsl)
    for (x in c("adsl", "adae")) {
      a <- tflspec:::.ai_chr(getExportedValue("tflspec", x))
      if (only == "Control") {
        # (the control group's males go to Drug X: none are left in it)
        a$TRT01A[a$TRT01A == "Control" & a$SEX == "M"] <- "Drug X"
      } else {
        ids <- unique(ds$USUBJID[ds$TRT01A == "Drug X" & ds$SEX == "F"])[c(TRUE, FALSE, FALSE)]
        a$TRT01A[a$USUBJID %in% ids] <- "Drug Y"
      }
      haven::write_xpt(a, file.path(d, "adam", paste0(x, ".xpt")))
    }
    cl <- c("  TRT01A:", "    - value: Control", "    - value: Drug X", "    - value: Drug Y")
    r <- hier_report(id, c(hier_tpl, "  ref_group: Control", "  compare: [Drug X, Drug Y]", "  page_by: SEX"), hier_teae)
    i <- grep("^codelists:", r)
    run <- hier_run(d, id, c(r[seq_len(i)], cl, r[-seq_len(i + 3L)]))
    on.exit(unlink(d, recursive = TRUE), add = TRUE)
    x <- as.data.frame(run$ard); x <- x[x$stat_name == "estimate" & grepl("^diff", x$context), ]
    est <- vapply(x$stat, function(v) as.numeric(unlist(v))[1L], 0)
    rtf <- paste(readLines(run$rtf, warn = FALSE), collapse = "\n")
    list(na = sum(is.na(est)), dash = lengths(regmatches(rtf, gregexpr("\\\\ri0 (\\\\u160\\?)*-(\\\\u160\\?)*\\\\cell", rtf))))
  }
  g <- paged("Drug Y", "H-30")
  expect_gt(g$na, 0L)
  expect_identical(g$dash, g$na)
  # (the control group with none: all its comparisons are dashes)
  c0 <- paged("Control", "H-31")
  expect_gt(c0$na, 0L)
  expect_identical(c0$dash, c0$na)
})

test_that("SR1003 t_hierarchy: the risk difference's heading names the level of its limits (conf_level)", {
  head_of <- function(...) {
    r <- tfl_template_resolve(list(id = "X", kind = "table", template = list(
      name = "tflspec_v1/t_hierarchy", from = "ADAE", by = "TRT01A", hierarchy = c("AEBODSYS", "AEDECOD"),
      ref_group = "Control", compare = "Drug X", ...)))
    h <- r$content[[which(vapply(r$content, function(it) identical(it$id, "header"), NA))]]$args$header
    h[[which(vapply(h, function(x) identical(x$cols, "risk_diff"), NA))]]$text
  }
  expect_identical(head_of(), "Drug X vs Control\nRisk difference (%)\n(95% CI)")
  expect_identical(head_of(conf_level = 0.95), "Drug X vs Control\nRisk difference (%)\n(95% CI)")
  expect_identical(head_of(conf_level = 0.9), "Drug X vs Control\nRisk difference (%)\n(90% CI)")
})

# a code list of AESEV, in `ord`'s order
hier_sev_cl <- function(ord) c("  AESEV:", paste0("    - value: ", ord))

# the subjects of an arm by their worst level of AESEV in `ord`'s order
hier_worst_n <- function(arm, ord) {
  ae <- tflspec::adae[tflspec::adae$TRTEMFL %in% "Y" & tflspec::adae$TRT01A %in% arm, ]
  w <- tapply(match(ae$AESEV, ord), ae$USUBJID, max)
  as.numeric(table(factor(ord[w], levels = ord)))
}

# the any row's n of an arm in each level, the ARD's order
hier_any_n <- function(a, arm) {
  s <- a[a$analysis_id == "ANY" & a$stat_name == "n" & a$group1 == "TRT01A", ]
  s <- s[hier_chr(s$group1_level) %in% arm, ]
  stats::setNames(as.numeric(unlist(s$stat)), hier_chr(s$group2_level))
}

test_that("SR1004 t_hierarchy: worst_var splits each arm by the worst level, the code list's order", {
  hier_skip()
  d <- hier_study(file.path(tempdir(), "hier-worst"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  # (the code list's order is not the alphabetical one: MODERATE, MILD, SEVERE)
  ord <- c("MODERATE", "MILD", "SEVERE")
  expect_no_warning(h <- hier_run(d, "H-11", hier_report(
    "H-11", c(hier_tpl, "  worst_var: AESEV", "  total: true"), hier_teae, hier_sev_cl(ord))))
  a <- as.data.frame(h$ard)
  s <- a[a$analysis_id == "ANY" & a$stat_name == "n" & a$group1 == "TRT01A", ]
  expect_setequal(unique(hier_chr(s$group2_level)), ord)
  # (a subject once, under the worst level in that order)
  for (arm in c("Drug X", "Control")) {
    n <- hier_any_n(a, arm)
    expect_identical(n[ord], stats::setNames(hier_worst_n(arm, ord), ord))
  }
  expect_false(identical(hier_worst_n("Drug X", ord), hier_worst_n("Drug X", sort(ord))))
  # (the Total column, split too)
  txt <- paste(readLines(h$rtf, warn = FALSE), collapse = "\n")
  expect_true(grepl("Total", txt, fixed = TRUE))
  # (the levels' columns in the code list's order)
  pos <- vapply(ord, function(l) regexpr(l, txt, fixed = TRUE)[[1L]], 0)
  expect_true(all(pos > 0) && !is.unsorted(pos))
})

test_that("SR1004 t_hierarchy: worst_levels give the order; none known stops", {
  hier_skip()
  d <- hier_study(file.path(tempdir(), "hier-worst-lv"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  ord <- c("SEVERE", "MODERATE", "MILD")
  h <- hier_run(d, "H-16", hier_report("H-16", c(hier_tpl, "  worst_var: AESEV",
                                                 "  worst_levels: [SEVERE, MODERATE, MILD]"), hier_teae),
                rtf = FALSE)
  n <- hier_any_n(as.data.frame(h$ard), "Drug X")
  expect_identical(n[ord], stats::setNames(hier_worst_n("Drug X", ord), ord))
  expect_identical(names(n), ord)
  # (neither worst_levels nor a code list: the order is not guessed)
  expect_error(hier_run(d, "H-17", hier_report("H-17", c(hier_tpl, "  worst_var: AESEV"), hier_teae),
                        rtf = FALSE), "worst_levels")
})

test_that("SR1004 t_hierarchy: the program calls ard_hierarchical_worst() only with worst_var", {
  hier_skip()
  d <- hier_study(file.path(tempdir(), "hier-worst-code"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  code <- function(id, ...) {
    hier_run(d, id, hier_report(id, c(hier_tpl, ...), hier_teae), rtf = FALSE)
    paste(suppressMessages(tfl_ard_code(tfl_read_study_spec(d), output_id = id, save = FALSE)),
          collapse = "\n")
  }
  plain <- code("H-18")
  expect_match(plain, "ard_hierarchical_or_none(", fixed = TRUE)
  expect_no_match(plain, "ard_hierarchical_worst <- function", fixed = TRUE)
  worst <- code("H-19", "  worst_var: AESEV", "  worst_levels: [MILD, MODERATE, SEVERE]")
  expect_match(worst, "ard_hierarchical_worst <- function", fixed = TRUE)
  expect_match(worst, "ard_hierarchical_worst(", fixed = TRUE)
})

test_that("SR1004 the ARD program carries the helpers a study's source files call, read from the study folder", {
  hier_skip()
  d <- hier_study(file.path(tempdir(), "hier-source"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  hier_run(d, "H-20", hier_report("H-20", hier_tpl, hier_teae), rtf = FALSE)
  dir.create(file.path(d, "R"))
  writeLines("own_t <- function(d) tte_time(d)\nsource(\"R/util.R\")", file.path(d, "R", "own.R"))
  writeLines("own_u <- function(d) order_arms(d)", file.path(d, "R", "util.R"))
  sy <- readLines(file.path(d, "study.yml"))
  code <- function() {
    writeLines(sy, file.path(d, "study.yml"))
    paste(suppressMessages(withr::with_dir(tempdir(), tfl_ard_code(
      tfl_read_study_spec(d), output_id = "H-20", save = FALSE))), collapse = "\n")
  }
  expect_no_match(code(), "tte_time <- function", fixed = TRUE)
  i <- grep("^keys:", sy)
  skip_if(length(i) != 1L, "study.yml has no keys: block")
  sy <- append(sy, "  source: R/own.R", after = i)
  # (from another working folder; the nested source()'s helper too)
  both <- code()
  expect_match(both, "tte_time <- function", fixed = TRUE)
  expect_match(both, "order_arms <- function", fixed = TRUE)
})

test_that("SR1004 .source_files_code(): nested source() followed; one it cannot read gives NULL", {
  f <- tflspec:::.source_files_code
  d <- withr::local_tempdir()
  writeLines(c("a <- 1", "source(\"b.R\")"), file.path(d, "a.R"))
  writeLines("b <- fmt_num(2)", file.path(d, "b.R"))
  expect_true(any(grepl("fmt_num", f("a.R", d))))
  writeLines("source(paste0(\"b\", \".R\"))", file.path(d, "c.R"))
  expect_null(f("c.R", d))
  writeLines("source(\"missing.R\")", file.path(d, "e.R"))
  expect_null(f("e.R", d))
  expect_null(f("nope.R", d))
  writeLines("source(\"e.R\")", file.path(d, "loop1.R"))
  writeLines("source(\"loop1.R\")", file.path(d, "e.R"))
  expect_length(f("loop1.R", d), 2L)
})

test_that("SR1005 ard_hierarchical_worst: a Missing column only with a record of no level; zero fill", {
  skip_if_not_installed("cards")
  skip_if_not_installed("dplyr")
  f <- hier_helpers()$ard_hierarchical_worst
  adsl <- data.frame(USUBJID = paste0("S", 1:4), ARM = factor(c("A", "A", "B", "B")))
  ae <- data.frame(USUBJID = c("S1", "S2", "S3"), ARM = factor(c("A", "A", "B"), levels = c("A", "B")),
                   SOC = "X", SEV = factor(c("MILD", "SEVERE", "MILD"), levels = c("MILD", "SEVERE")))
  lv <- function(a) {
    a <- as.data.frame(a)
    unique(levels(a$group2_level[a$stat_name == "n"][[1L]]))
  }
  nn <- f(ae, variables = SOC, worst = SEV, denominator = adsl, id = USUBJID, by = ARM,
          over_variables = TRUE)
  expect_identical(lv(nn), c("MILD", "SEVERE"))
  # (arm B has no SEVERE subject: 0, not missing)
  a <- as.data.frame(nn)
  z <- a[a$variable == "SOC" & a$stat_name == "n" & hier_chr(a$group1_level) %in% "B" &
           hier_chr(a$group2_level) %in% "SEVERE", ]
  expect_identical(as.numeric(unlist(z$stat)), 0)
  ae$SEV[2L] <- NA
  ms <- f(ae, variables = SOC, worst = SEV, denominator = adsl, id = USUBJID, by = ARM)
  expect_identical(lv(ms), c("MILD", "SEVERE", "Missing"))
  expect_true("Missing" %in% hier_chr(as.data.frame(ms)$group2_level))
})

test_that("SR1006 t_hierarchy: min_pct sums a split term's levels", {
  hier_skip()
  d <- hier_study(file.path(tempdir(), "hier-worst-pct"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  cl <- hier_sev_cl(c("MILD", "MODERATE", "SEVERE"))
  all <- hier_run(d, "H-12", hier_report("H-12", c(hier_tpl, "  worst_var: AESEV"), hier_teae, cl),
                  rtf = FALSE)
  few <- hier_run(d, "H-13", hier_report("H-13", c(hier_tpl, "  worst_var: AESEV", "  min_pct: 20"),
                                         hier_teae, cl), rtf = FALSE)
  term <- function(a) unique(as.character(unlist(as.data.frame(a)$variable_level[as.data.frame(a)$analysis_id == "L2"])))
  expect_lt(length(term(few$ard)), length(term(all$ard)))
  expect_gt(length(term(few$ard)), 0L)
})

test_that("SR1003 SR1007 SR1009 t_hierarchy: the risk difference and the worst level need their pieces, and not each other", {
  rep <- function(...) list(id = "X", kind = "table", template = list(
    name = "tflspec_v1/t_hierarchy", from = "ADAE", by = "TRT01A", ...))
  # (ref_group alone is the risk difference: the other group is found in the data, when it is run)
  expect_no_error(tfl_template_resolve(rep(ref_group = "Control")))
  expect_error(tfl_template_resolve(rep(ref_group = "Control", compare = "Drug X",
                                        worst_var = "AESEV")), "worst_var")
  # (the groups: checked when the template is resolved, naming the argument)
  expect_error(tfl_template_resolve(rep(compare = "Drug X")), "compare needs ref_group")
  expect_no_error(tfl_template_resolve(rep(ref_group = "Control", compare = c("Drug X", "Other"))))
  expect_no_error(tfl_template_resolve(rep(ref_group = "Control", compare = "Drug X")))
  # (off: no RD analysis, no `worst` in the count's call)
  r <- tfl_template_resolve(rep())
  ids <- vapply(r$ard$analyses, function(x) as.character(x$id %||% ""), "")
  expect_false(any(grepl("RD", ids)))
  expect_false(any(grepl("worst", unlist(lapply(r$ard$analyses, function(x) as.character(x$args))))))
})

test_that("SR1010 t_hierarchy: risk_diff and worst_var with no record left", {
  hier_skip()
  skip_if_not_installed("ratesci")
  d <- hier_study(file.path(tempdir(), "hier-rdsev-none"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  none <- c("  - id: rec_sub", "    where: !r TRTEMFL == \"Z\"")
  cl <- hier_sev_cl(c("MILD", "MODERATE", "SEVERE"))
  shown <- function(h) any(grepl("No observations meet the reporting criteria.", readLines(h$rtf, warn = FALSE), fixed = TRUE))
  rd <- c("  ref_group: Control", "  compare: [Drug X]")
  n <- 0L
  run <- function(..., rtf = TRUE) {
    n <<- n + 1L
    id <- paste0("H-2", n)
    # (a code list of AESEV only for the worst level: one not used is a warning)
    worst <- any(grepl("worst_var", c(...), fixed = TRUE))
    hier_run(d, id, hier_report(id, c(hier_tpl, ...), none, if (worst) cl), rtf = rtf)
  }
  expect_true(shown(run(rd)))
  expect_true(shown(run("  worst_var: AESEV")))
  expect_true(shown(run("  worst_var: AESEV", "  total: true")))
  expect_true(shown(run(rd, "  total: true")))
  # (no any row either: the ARD is made, with no difference's row and no
  # hierarchical row; the Total column has no by.  With no any row it
  # carries the subjects with a record instead, n 0 in every group (SR1275,
  # SR1278), which says the table of no record: the sentence still shows)
  for (x in list(c(rd, "  any_row: false"), c(rd, "  any_row: false", "  total: true"),
                 c("  worst_var: AESEV", "  any_row: false"),
                 c("  worst_var: AESEV", "  any_row: false", "  total: true"))) {
    h <- run(x)
    a <- as.data.frame(h$ard)
    ids <- as.character(a$analysis_id)
    expect_false(any(grepl("^(RD_|ANY$|L[0-9])", ids)))
    expect_true("BIGN" %in% ids)
    expect_true("ANY_RECORD" %in% ids)
    expect_true(all(unlist(a$stat[ids == "ANY_RECORD" & a$stat_name == "n"]) == 0))
    expect_true(shown(h))
  }
  # (and the table of no row at all shows empty_text, spec 3-10-23: its column
  # key, the arms, is told to normalize_ard())
  expect_true(shown(run("  any_row: false")))
  expect_true(shown(run("  worst_var: AESEV", "  any_row: false")))
  # (records, but min_pct drops every row)
  h <- hier_run(d, "H-30", hier_report("H-30", c(hier_tpl, rd, "  any_row: false", "  min_pct: 101"),
                                       hier_teae), rtf = FALSE)
  expect_false(any(grepl("^RD", as.character(as.data.frame(h$ard)$analysis_id))))
  # (records, but min_pct drops every row: the empty_text, without any row)
  h <- hier_run(d, "H-32", hier_report("H-32", c(hier_tpl, "  any_row: false", "  min_pct: 101"),
                                       hier_teae))
  expect_true(shown(h))
})

test_that("SR1164 t_hierarchy: worst_var with no order known stops, with records or none", {
  hier_skip()
  d <- hier_study(file.path(tempdir(), "hier-worst-order"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  none <- c("  - id: rec_sub", "    where: !r TRTEMFL == \"Z\"")
  for (i in 1:2) {
    id <- paste0("H-4", i)
    expect_error(hier_run(d, id, hier_report(id, c(hier_tpl, "  worst_var: AESEV"),
                                             if (i == 1L) hier_teae else none), rtf = FALSE),
                 "worst_levels")
  }
})

test_that("SR1164 t_hierarchy: the worst_levels description says the empty one is an error", {
  y <- yaml::read_yaml(system.file("series", "tflspec_v1", "templates", "t_hierarchy.yml",
                                   package = "tflspec"))
  txt <- paste(y$params$worst_levels$description, collapse = " ")
  expect_match(txt, "error")
  expect_no_match(txt, "sorted")
})

test_that("SR1010 t_hierarchy: any_row false with total true", {
  hier_skip()
  d <- hier_study(file.path(tempdir(), "hier-noany-total"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  h <- hier_run(d, "H-31", hier_report("H-31", c(hier_tpl, "  any_row: false", "  total: true"), hier_teae))
  a <- as.data.frame(h$ard)
  expect_false("ANY" %in% as.character(a$analysis_id))
  expect_true("L2" %in% as.character(a$analysis_id))
  expect_true(any(grepl("Total", readLines(h$rtf, warn = FALSE), fixed = TRUE)))
})

# the count rows of an analysis in a risk difference's key: a row's levels
# above its own, its own; an arm's n
hier_rd_ref <- function(a, cnt, arms, level) {
  cn <- a[a$analysis_id == cnt & a$stat_name %in% c("n", "N"), ]
  up <- if ("group2_level" %in% names(cn)) hier_chr(cn$group2_level) else rep(NA_character_, nrow(cn))
  key <- paste(ifelse(is.na(up), "", up), hier_chr(cn$variable_level), sep = "\r")
  arm <- hier_chr(cn$group1_level)
  val <- as.numeric(unlist(cn$stat))
  big <- vapply(arms, function(x) unique(val[arm == x & cn$stat_name == "N"])[1L], 0)
  keys <- unique(key)
  n <- vapply(arms, function(x) vapply(keys, function(k) {
    v <- val[key == k & arm == x & cn$stat_name == "n"]
    if (length(v)) v[1L] else 0
  }, 0), numeric(length(keys)))
  list(keys = keys, x1 = unname(n[, 1L]), x2 = unname(n[, 2L]), n1 = big[[1L]], n2 = big[[2L]])
}

test_that("SR1000 SR1001 t_hierarchy: RD_L1 and RD_L2 values, a row with an arm at 0, a conf_level", {
  hier_skip()
  skip_if_not_installed("ratesci")
  d <- hier_study(file.path(tempdir(), "hier-rd-values"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  arms <- c("Drug X", "Control")
  h <- hier_run(d, "H-32", hier_report("H-32", c(hier_tpl, "  ref_group: Control",
                                                 "  compare: [Drug X]",
                                                 "  conf_level: 0.9"),
                                       c("  - id: rec_sub", "    where: !r TRTEMFL == \"Y\" & AESEV == \"SEVERE\"")),
                rtf = FALSE)
  a <- as.data.frame(h$ard)
  zero <- 0L
  for (lv in c("L1", "L2")) {
    ref <- hier_rd_ref(a, lv, arms, lv)
    rd <- a[a$analysis_id == paste0("RD_", lv), ]
    est <- rd[rd$stat_name == "estimate", ]
    up <- if ("group1_level" %in% names(est)) hier_chr(est$group1_level) else rep(NA_character_, nrow(est))
    key <- paste(ifelse(is.na(up), "", up), hier_chr(est$variable_level), sep = "\r")
    expect_setequal(key, ref$keys)
    i <- match(key, ref$keys)
    ci <- ratesci::moverci(ref$x1[i], rep(ref$n1, length(i)), ref$x2[i], rep(ref$n2, length(i)),
                           contrast = "RD", type = "wilson", level = 0.9)$estimates
    expect_equal(as.numeric(unlist(est$stat)), ref$x1[i] / ref$n1 - ref$x2[i] / ref$n2)
    expect_equal(as.numeric(unlist(rd$stat[rd$stat_name == "conf.low"])), unname(ci[, "lower"]))
    expect_equal(as.numeric(unlist(rd$stat[rd$stat_name == "conf.high"])), unname(ci[, "upper"]))
    zero <- zero + sum(ref$x1 == 0 | ref$x2 == 0)
  }
  # (a row where one arm has no subject: its difference is the other arm's proportion)
  expect_gt(zero, 0L)
})

test_that("SR1002 t_hierarchy: risk_diff_cell and the risk difference's cell of col_header set the cell and the heading", {
  hier_skip()
  skip_if_not_installed("ratesci")
  d <- hier_study(file.path(tempdir(), "hier-rd-cell"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  h <- hier_run(d, "H-33", hier_report("H-33", c(
    hier_tpl, "  ref_group: Control", "  compare: [Drug X]",
    "  risk_diff_cell: \"{estimate:.2f%} [{conf.low:.2f%}; {conf.high:.2f%}]\"",
    "  col_header:", "    - {line: '1', cols: row_label}",
    "    - {line: '1', cols: .values, span: each, text: \"{col}\\n(N={n})\\nn (%)\"}",
    "    - {line: '1', cols: risk_diff, text: RD vs Control}"), hier_teae))
  txt <- paste(readLines(h$rtf, warn = FALSE), collapse = "\n")
  # (the aligned cells' padding folded to one space)
  txt <- gsub(" +", " ", gsub("\\u160?", " ", txt, fixed = TRUE))
  expect_true(grepl("RD vs Control", txt, fixed = TRUE))
  expect_false(grepl("Risk difference (%)", txt, fixed = TRUE))
  a <- as.data.frame(h$ard)
  rd <- a[a$analysis_id == "RD_ANY", ]
  v <- function(nm) 100 * as.numeric(unlist(rd$stat[rd$stat_name == nm]))
  cell <- sprintf("%.2f [%.2f; %.2f]", v("estimate"), v("conf.low"), v("conf.high"))
  expect_true(grepl(cell, txt, fixed = TRUE))
})

test_that("SR1006 keep_min_pct: with two by variables a term's percentage is its column's, not the groups' sum", {
  skip_if_not_installed("cards")
  f <- hier_helpers()$keep_min_pct
  # 100 subjects in each arm and sex; Rare is 3% in Drug X / F and 3% in Control / F
  adsl <- data.frame(USUBJID = sprintf("S%03d", 1:400),
                     TRT = rep(c("Drug X", "Control"), each = 200),
                     SEX = rep(rep(c("F", "M"), each = 100), 2))
  who <- function(trt, sex, n) adsl$USUBJID[adsl$TRT == trt & adsl$SEX == sex][seq_len(n)]
  ae <- rbind(
    data.frame(USUBJID = c(who("Drug X", "F", 3), who("Control", "F", 3)), SOC = "S1", PT = "Rare"),
    data.frame(USUBJID = who("Drug X", "M", 6), SOC = "S1", PT = "Common"))
  ae <- merge(ae, adsl, by = "USUBJID")
  ard <- cards::ard_stack_hierarchical(ae, variables = c(SOC, PT), by = c(TRT, SEX),
                                       denominator = adsl, id = USUBJID, over_variables = TRUE)
  pts <- function(x) {
    x <- as.data.frame(x)
    unique(hier_chr(x$variable_level[x$variable == "PT"]))
  }
  expect_setequal(pts(f(ard, 5)), "Common")
  expect_setequal(pts(f(ard, 5, "all")), character())
  expect_setequal(pts(f(ard, 3)), c("Common", "Rare"))
  expect_setequal(pts(f(ard, 3.5)), "Common")
})

# two by variables (arm and sex), the sexes of unequal size: 100 F and 50 M in
# each arm; Drug X has 10 subjects of each sex with the term, Control 5
hier_two_by <- function() {
  adsl <- data.frame(USUBJID = sprintf("S%03d", 1:300), TRT = rep(c("Drug X", "Control"), each = 150),
                     SEX = rep(rep(c("F", "M"), c(100, 50)), 2))
  who <- function(trt, sex, n) adsl$USUBJID[adsl$TRT == trt & adsl$SEX == sex][seq_len(n)]
  ae <- data.frame(USUBJID = c(who("Drug X", "F", 10), who("Control", "F", 5),
                               who("Drug X", "M", 10), who("Control", "M", 5)),
                   SOC = "S1", PT = "P1", SEV = factor("MILD", levels = c("MILD", "SEVERE")))
  adsl$TRT <- factor(adsl$TRT, levels = c("Drug X", "Control"))
  adsl$SEX <- factor(adsl$SEX)
  list(adsl = adsl, ae = merge(ae, adsl, by = "USUBJID"))
}

test_that("SR1165 ard_risk_diff: with two by variables each key takes its own N", {
  skip_if_not_installed("cards")
  skip_if_not_installed("ratesci")
  f <- hier_helpers()$ard_risk_diff
  x <- hier_two_by()
  ard <- cards::ard_stack_hierarchical(x$ae, variables = c(SOC, PT), by = c(TRT, SEX),
                                       denominator = x$adsl, id = USUBJID, over_variables = TRUE)
  rd <- as.data.frame(f(ard, "Control", "Drug X"))
  est <- function(sex) {
    i <- rd$variable == "PT" & hier_chr(rd$group1_level) == sex & rd$stat_name == "estimate"
    as.numeric(unlist(rd$stat[i]))
  }
  expect_equal(est("F"), 10 / 100 - 5 / 100)
  expect_equal(est("M"), 10 / 50 - 5 / 50)
  ci <- ratesci::moverci(10, 50, 5, 50, contrast = "RD", type = "wilson")$estimates
  i <- rd$variable == "PT" & hier_chr(rd$group1_level) == "M" & rd$stat_name == "conf.high"
  expect_equal(as.numeric(unlist(rd$stat[i])), unname(ci[1, "upper"]))
})

test_that("SR1165 ard_risk_diff: a stratum where an arm has no subject gives NA, not an error", {
  skip_if_not_installed("cards")
  skip_if_not_installed("ratesci")
  f <- hier_helpers()$ard_risk_diff
  # Control has no F subject: 100 F and 50 M in Drug X, 80 M in Control
  adsl <- data.frame(USUBJID = sprintf("S%03d", 1:230),
                     TRT = factor(rep(c("Drug X", "Control"), c(150, 80)), levels = c("Drug X", "Control")),
                     SEX = factor(c(rep(c("F", "M"), c(100, 50)), rep("M", 80)), levels = c("F", "M")))
  ae <- merge(data.frame(USUBJID = adsl$USUBJID[c(1:10, 101:110, 151:155)], SOC = "S1", PT = "P1"),
              adsl, by = "USUBJID")
  ard <- cards::ard_stack_hierarchical(ae, variables = c(SOC, PT), by = c(TRT, SEX),
                                       denominator = adsl, id = USUBJID, over_variables = TRUE)
  rd <- as.data.frame(f(ard, "Control", "Drug X"))
  v <- function(sex) {
    i <- rd$variable == "PT" & hier_chr(rd$group1_level) == sex
    as.numeric(unlist(rd$stat[i]))
  }
  expect_true(all(is.na(v("F"))))
  expect_equal(v("M")[1L], 10 / 50 - 5 / 80)
})

test_that("SR1006 SR1165 ard_hierarchical_worst: two by variables, min_pct sums the levels of a column's term", {
  skip_if_not_installed("cards")
  skip_if_not_installed("dplyr")
  h <- hier_helpers()
  x <- hier_two_by()
  # a rare term: 3 subjects of the 100 Drug X / F (one MILD, two SEVERE), 3% in all
  rare <- x$adsl$USUBJID[x$adsl$TRT == "Drug X" & x$adsl$SEX == "F"][11:13]
  more <- merge(data.frame(USUBJID = rare, SOC = "S1", PT = "Rare",
                           SEV = factor(c("MILD", "SEVERE", "SEVERE"), levels = c("MILD", "SEVERE"))),
                x$adsl, by = "USUBJID")
  ae <- rbind(x$ae, more)
  w <- h$ard_hierarchical_worst(ae, variables = c(SOC, PT), worst = SEV, denominator = x$adsl,
                                id = USUBJID, by = c(TRT, SEX), over_variables = TRUE)
  pts <- function(a) {
    a <- as.data.frame(a)
    unique(hier_chr(a$variable_level[a$variable == "PT"]))
  }
  expect_setequal(pts(w), c("P1", "Rare"))
  # (Rare's 1 + 2 are 3%, below 5; P1's 10 of the 50 Drug X / M are 20%)
  expect_setequal(pts(h$keep_min_pct(w, 5)), "P1")
  expect_setequal(pts(h$keep_min_pct(w, 3)), c("P1", "Rare"))
})

# SR1306 SR1315 event_count: the events (records) of each row beside its
# subjects, proved against plain R on the package's ADAE
hier_events <- function(a) {
  a <- as.data.frame(a)
  a <- a[a$stat_name %in% "events", , drop = FALSE]
  one <- function(x) vapply(x, function(v) if (length(v)) as.character(v[[1L]]) else NA_character_, "")
  lv <- function(key) {
    out <- rep(NA_character_, nrow(a))
    for (g in grep("^group[0-9]+$", names(a), value = TRUE)) {
      on <- a[[g]] %in% key
      out[on] <- one(a[[paste0(g, "_level")]][on])
    }
    out
  }
  arm <- lv("TRT01A")
  arm[is.na(arm)] <- "Total"
  soc <- lv("AEBODSYS")
  var <- as.character(a$variable)
  pt <- ifelse(var == "AEDECOD", one(a$variable_level), NA_character_)
  soc <- ifelse(var == "AEBODSYS", one(a$variable_level), soc)
  data.frame(arm = arm, soc = soc, pt = pt, any = var == "..ard_hierarchical_overall..",
             events = vapply(a$stat, function(s) as.numeric(s[[1L]]), 0), stringsAsFactors = FALSE)
}

hier_plain_events <- function(arm) {
  ae <- tflspec::adae[tflspec::adae$TRTEMFL == "Y" & tflspec::adae$USUBJID %in%
                        tflspec::adsl$USUBJID[tflspec::adsl$SAFFL == "Y"], ]
  if (!identical(arm, "Total")) ae <- ae[ae$TRT01A == arm, ]
  ae
}

test_that("SR1306 t_hierarchy event_count: each row's records beside its subjects, as plain R counts them", {
  hier_skip()
  d <- hier_study(file.path(tempdir(), "hier-ev"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  for (case in list(list("a", "  total: true"), list("b", c("  total: true", "  min_pct: 30")),
                    list("c", "  any_row: false"), list("d", c("  any_row: false", "  min_pct: 30")))) {
    id <- paste0("H-E", case[[1L]])
    h <- hier_run(d, id, hier_report(id, c(hier_tpl, "  event_count: true", case[[2L]]), hier_teae))
    ev <- hier_events(h$ard)
    expect_gt(nrow(ev), 0L, label = id)
    for (i in seq_len(nrow(ev))) {
      ae <- hier_plain_events(ev$arm[i])
      want <- if (ev$any[i]) nrow(ae) else if (!is.na(ev$pt[i])) sum(ae$AEBODSYS == ev$soc[i] & ae$AEDECOD == ev$pt[i]) else
        sum(ae$AEBODSYS == ev$soc[i])
      expect_identical(ev$events[i], as.numeric(want), label = paste(id, ev$arm[i], ev$soc[i], ev$pt[i]))
    }
    # (the subjects are as without event_count: the n rows of the same call without it)
    nm <- paste0(id, "N")
    off <- hier_run(d, nm, hier_report(nm, c(hier_tpl, case[[2L]]), hier_teae), rtf = FALSE)
    subj <- function(a) {
      a <- as.data.frame(a)
      a <- a[a$context %in% "hierarchical" & a$stat_name %in% c("n", "p") & !a$variable %in% "TRT01A", , drop = FALSE]
      v <- vapply(a$stat, function(s) as.numeric(s[[1L]]), 0)
      sort(paste(a$stat_name, as.character(a$variable), vapply(a$variable_level, function(x) as.character(x[[1L]]), ""), round(v, 8)))
    }
    expect_identical(subj(h$ard), subj(off$ard), label = id)
  }
  # the table: the heading, the events' column per group (and the Total's), as the series writes it
  h <- hier_run(d, "H-Ee", hier_report("H-Ee", c(hier_tpl, "  event_count: true",
                                                  "  total: true", "  total_label: All"), hier_teae))
  txt <- paste(readLines(h$rtf, warn = FALSE), collapse = "\n")
  expect_true(grepl("Events", txt, fixed = TRUE))
  expect_true(grepl("All", txt, fixed = TRUE))
})

test_that("SR1315 t_hierarchy event_count is not with worst_var or risk_diff", {
  hier_skip()
  d <- hier_study(file.path(tempdir(), "hier-ev2"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  bad <- list(c("  worst_var: AESEV", "  worst_levels: [MILD, MODERATE, SEVERE]"),
              c("  ref_group: Control", "  compare: [Drug X]"))
  for (i in seq_along(bad)) {
    id <- paste0("H-Ef", i)
    expect_error(hier_run(d, id, hier_report(id, c(hier_tpl, "  event_count: true", bad[[i]]), hier_teae),
                          rtf = FALSE), "event_count")
  }
})

test_that("SR1308 t_hierarchy sort_by: frequency is the default, levels is the letters' order; sort_column only with frequency", {
  hier_skip()
  d <- hier_study(file.path(tempdir(), "hier-sort"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  rows <- function(h) {
    t <- readLines(h$rtf, warn = FALSE)
    s <- regmatches(t, regexpr("(GASTROINTESTINAL|BLOOD AND LYMPHATIC|GENERAL DISORDERS)[A-Z ]*", t))
    unique(sub(" +$", "", s))
  }
  fr <- rows(hier_run(d, "H-S1", hier_report("H-S1", hier_tpl, hier_teae)))
  fr2 <- rows(hier_run(d, "H-S2", hier_report("H-S2", c(hier_tpl, "  sort_by: frequency"), hier_teae)))
  lv <- rows(hier_run(d, "H-S3", hier_report("H-S3", c(hier_tpl, "  sort_by: levels"), hier_teae)))
  expect_identical(fr, fr2)
  expect_identical(fr[1L], "GASTROINTESTINAL DISORDERS")
  expect_identical(lv, sort(lv))
  expect_error(hier_run(d, "H-S4", hier_report("H-S4", c(hier_tpl, "  sort_by: levels", "  sort_column: Control"),
                                               hier_teae), rtf = FALSE), "sort_column")
})

test_that("SR1307 t_hierarchy total_label is the heading of the Total column; the default is the series' word", {
  hier_skip()
  d <- hier_study(file.path(tempdir(), "hier-tl"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  text <- function(h) paste(readLines(h$rtf, warn = FALSE), collapse = "\n")
  h <- hier_run(d, "H-Tl1", hier_report("H-Tl1", c(hier_tpl, "  total: true", "  total_label: All subjects"), hier_teae))
  expect_true(grepl("All subjects", text(h), fixed = TRUE))
  expect_false(grepl("Total", text(h), fixed = TRUE))
  h0 <- hier_run(d, "H-Tl2", hier_report("H-Tl2", c(hier_tpl, "  total: true"), hier_teae))
  expect_true(grepl("Total", text(h0), fixed = TRUE))
  expect_false(grepl("All subjects", text(h0), fixed = TRUE))
})

# A hierarchy's rows (label, depth, a count an arm) as they should stand, from the records
# alone: each level's terms by `by` (the subjects over the arms, or in the arm `column`), the
# most frequent first and then the letters', or the letters' order alone ("levels"), one word or
# one a level; a term's own row, then the rows under it
hier_want <- function(rec, levs, by = "frequency", column = NULL) {
  arms <- c("Drug X", "Control")
  by <- rep(by, length.out = length(levs))
  n_of <- function(r) vapply(arms, function(a) length(unique(r$USUBJID[r$TRT01A %in% a])), 0L)
  walk <- function(r, k) {
    if (k > length(levs)) return(NULL)
    v <- as.character(r[[levs[k]]])
    terms <- sort(unique(v), method = "radix")
    n <- vapply(terms, function(t) if (is.null(column)) sum(n_of(r[v == t, ])) else n_of(r[v == t, ])[[column]], 0L)
    if (identical(by[k], "frequency")) terms <- terms[order(-n, terms, method = "radix")]
    do.call(rbind, lapply(terms, function(t) {
      own <- n_of(r[v == t, ])
      rbind(data.frame(label = t, depth = k, x = own[[1L]], c = own[[2L]]), walk(r[v == t, ], k + 1L))
    }))
  }
  walk(rec, 1L)
}

# the same of a report's table
hier_rows <- function(d, id, lines) {
  h <- hier_run(d, id, lines)
  st <- tfl_read_study_spec(d)
  o <- tfl_template_resolve(tfl_read_output(file.path(d, "spec", "outputs", paste0(id, ".yml"))), study = d)
  a <- h$ard[setdiff(names(h$ard), c("output_id", "population_id"))]
  p <- tfl_content_run(o, a, study = st$study)
  t <- as.data.frame(rtfreporter::plan_apply(p, "table"))
  n <- function(v) as.integer(sub(" .*$", "", trimws(as.character(v))))
  gk <- grep("^group[0-9]+$", names(t), value = TRUE)
  up <- rowSums(!is.na(t[gk]))
  # (a level's own row holds its term in its group's column, its label empty)
  own <- is.na(t$label)
  label <- as.character(t$label)
  label[own] <- vapply(which(own), function(i) as.character(t[[gk[up[i]]]][i]), "")
  out <- data.frame(label = label, depth = as.integer(up + !own), x = n(t[["Drug X"]]), c = n(t[["Control"]]))
  list(rows = out[-1L, ], pages = suppressMessages(rtfreporter::plan_apply(p)))
}

test_that("SR0753 SR0754 SR1308 t_hierarchy of three levels: every row under its own parent, each level in its order", {
  hier_skip()
  d <- hier_study(file.path(tempdir(), "hier-three"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  ae <- tflspec::adae[tflspec::adae$TRTEMFL %in% "Y", ]
  ae[] <- lapply(ae, function(v) if (is.factor(v)) as.character(v) else v)
  # SOC / PT / grade, a subject at the highest grade of a term; SOC / HLT / PT, the middle
  # level (fictional: by the term's first letter, so one HLT can stand under two SOCs) made in the data step
  kinds <- list(
    G = list(levs = c("AEBODSYS", "AEDECOD", "AETOXGR"),
             then = "dplyr::slice_max(AETOXGR, by = c(USUBJID, AEBODSYS, AEDECOD), with_ties = FALSE)",
             rec = ae[order(-as.integer(ae$AETOXGR)), ][!duplicated(ae[order(-as.integer(ae$AETOXGR)), c("USUBJID", "AEBODSYS", "AEDECOD")]), ]),
    H = list(levs = c("AEBODSYS", "AEHLT", "AEDECOD"),
             then = "dplyr::mutate(AEHLT = paste(\"Group\", substr(AEDECOD, 1, 1)))",
             rec = transform(ae, AEHLT = paste("Group", substr(AEDECOD, 1, 1)))))
  for (k in names(kinds)) {
    x <- kinds[[k]]
    for (how in list(list("frequency", NULL), list("frequency", "Control"), list("levels", NULL),
                     list(c("frequency", "frequency", "levels"), NULL),
                     list(c("levels", "frequency", "frequency"), "Control"))) {
      id <- paste0("H-", k, paste(substr(how[[1L]], 1L, 1L), collapse = ""), substr(paste0(how[[2L]], "A"), 1L, 1L))
      got <- hier_rows(d, id, hier_report(
        id, c("  from: ADAE", "  by: [TRT01A]", sprintf("  hierarchy: [%s]", paste(x$levs, collapse = ", ")),
              if (length(how[[1L]]) == 1L) paste0("  sort_by: ", how[[1L]]) else {
                # (a variable by frequency is not named)
                lv <- how[[1L]] == "levels"
                sprintf("  sort_by: {%s}", paste0(x$levs[lv], ": levels", collapse = ", "))
              }, if (length(how[[2L]])) paste0("  sort_column: ", how[[2L]])),
        c(hier_teae, sprintf("    then: !r '%s'", x$then))))
      want <- hier_want(x$rec, x$levs, how[[1L]], how[[2L]])
      expect_identical(lapply(got$rows, unname), lapply(want, unname), info = id)
      # (no heading without a count but one said again at the top of a page)
      empty <- vapply(got$pages, function(pg) {
        e <- which(is.na(pg$data[[2L]]) | !nzchar(as.character(pg$data[[2L]])))
        length(e) == 0L || identical(e, seq_along(e))
      }, NA)
      expect_true(all(empty), info = paste(id, "a second empty heading"))
    }
  }
})

# A hand-made table for min_pct_in (a group) and min_diff: 100 subjects in each
# of three groups; n of subjects (of 100) with each term, so the percentages
# and the differences are known by heart.
#   term (SOC)   Control  Drug X  Drug Y   Drug X - Control   Drug Y - Control
#   a  (S1)         5       20       8         +15                 +3
#   b  (S1)        10       10      10           0                  0
#   c  (S1)        12        2       5         -10                 -7
#   d  (S2)         5        6      16          +1                +11
#   e  (S2)         3        3       3           0                  0
#   f  (S3)         4        0       0          -4                 -4
#   g, h (S4)       0     6 and 6 (different subjects: S4 itself 12)  0     +6, +6 (S4: +12)
hier_diff_ard <- function() {
  arms <- c("Control", "Drug X", "Drug Y")
  adsl <- data.frame(USUBJID = sprintf("S%03d", 1:300), TRT = rep(arms, each = 100))
  who <- function(arm, from, n) adsl$USUBJID[adsl$TRT == arm][from - 1L + seq_len(n)]
  term <- function(soc, pt, n, from = 1L) do.call(rbind, lapply(names(n), function(arm) {
    if (n[[arm]] == 0L) return(NULL)
    data.frame(USUBJID = who(arm, from, n[[arm]]), SOC = soc, PT = pt)
  }))
  n3 <- function(c, x, y) c(Control = c, `Drug X` = x, `Drug Y` = y)
  ae <- rbind(term("S1", "a", n3(5L, 20L, 8L)), term("S1", "b", n3(10L, 10L, 10L)),
              term("S1", "c", n3(12L, 2L, 5L)), term("S2", "d", n3(5L, 6L, 16L)),
              term("S2", "e", n3(3L, 3L, 3L)), term("S3", "f", n3(4L, 0L, 0L)),
              term("S4", "g", n3(0L, 6L, 0L)), term("S4", "h", n3(0L, 6L, 0L), from = 7L))
  ae <- merge(ae, adsl, by = "USUBJID")
  cards::ard_stack_hierarchical(ae, variables = c(SOC, PT), by = TRT,
                                denominator = adsl, id = USUBJID, over_variables = TRUE)
}

test_that("SR1478 keep_min_pct: met_in can be one group's name; a name that is no group stops", {
  skip_if_not_installed("cards")
  f <- hier_helpers()$keep_min_pct
  ard <- hier_diff_ard()
  pts <- function(x) {
    x <- as.data.frame(x)
    sort(unique(hier_chr(x$variable_level[x$variable == "PT"])))
  }
  expect_equal(pts(f(ard, 10, "Control")), c("b", "c"))
  expect_equal(pts(f(ard, 10, "Drug X")), c("a", "b"))
  expect_equal(pts(f(ard, 6, "Drug X")), c("a", "b", "d", "g", "h"))
  expect_equal(pts(f(ard, 10, "Drug Y")), c("b", "d"))
  # (any and all stay what they were)
  expect_equal(pts(f(ard, 10)), c("a", "b", "c", "d"))
  expect_equal(pts(f(ard, 10, "all")), "b")
  expect_error(f(ard, 10, "Placebo"), "Placebo.*not a group.*Control, Drug X, Drug Y")
  # (a SOC stays when a term under it stays in that group)
  soc <- function(x) { x <- as.data.frame(x); sort(unique(hier_chr(x$variable_level[x$variable == "SOC"]))) }
  expect_equal(soc(f(ard, 10, "Control")), "S1")
  expect_equal(soc(f(ard, 6, "Drug X")), c("S1", "S2", "S4"))
})

test_that("SR1479 SR1480 keep_min_diff: the terms whose difference from the control group reaches min_diff, in any comparison", {
  skip_if_not_installed("cards")
  skip_if_not_installed("ratesci")
  h <- hier_helpers()
  f <- h$keep_min_diff
  ard <- hier_diff_ard()
  lv <- function(x, v) { x <- as.data.frame(x); sort(unique(hier_chr(x$variable_level[x$variable == v]))) }
  pt <- function(x) lv(x, "PT")
  # (Drug X - Control: a +15, b 0, c -10, d +1, e 0, f -4, g +6, h +6)
  expect_equal(pt(f(ard, 10, "Control", "Drug X")), "a")
  expect_equal(lv(f(ard, 10, "Control", "Drug X"), "SOC"), "S1")
  # (any comparison: Drug Y - Control is d +11)
  expect_equal(pt(f(ard, 10, "Control", c("Drug X", "Drug Y"))), c("a", "d"))
  expect_equal(lv(f(ard, 10, "Control", c("Drug X", "Drug Y")), "SOC"), c("S1", "S2"))
  # (compare not written: every other group)
  expect_equal(pt(f(ard, 10, "Control")), c("a", "d"))
  # (the group compared alone: Drug Y)
  expect_equal(pt(f(ard, 10, "Control", "Drug Y")), "d")
  # (signed: 0 keeps the ties and the rises; a negative number keeps what falls less)
  expect_equal(pt(f(ard, 0, "Control", "Drug X")), c("a", "b", "d", "e", "g", "h"))
  expect_equal(pt(f(ard, -4, "Control", "Drug X")), c("a", "b", "d", "e", "f", "g", "h"))
  expect_equal(pt(f(ard, -10, "Control", "Drug X")), c("a", "b", "c", "d", "e", "f", "g", "h"))
  # (a SOC's own difference does not count: S4 is +12 and its terms +6 each)
  expect_equal(lv(f(ard, 10, "Control", "Drug X"), "SOC"), "S1")
  expect_equal(lv(f(ard, 6, "Control", "Drug X"), "SOC"), c("S1", "S4"))
  # (a SOC whose terms are all cut goes)
  expect_false("S3" %in% lv(f(ard, 1, "Control", "Drug X"), "SOC"))
  # (the overall row and the by variable's counts stay)
  o <- as.data.frame(f(ard, 10, "Control", "Drug X"))
  expect_equal(sum(o$variable %in% "..ard_hierarchical_overall.."), sum(as.data.frame(ard)$variable %in% "..ard_hierarchical_overall.."))
  expect_equal(sum(o$variable %in% "TRT"), sum(as.data.frame(ard)$variable %in% "TRT"))
  # (both: after keep_min_pct, a term must hold both)
  both <- f(f(ard, 0, "Control", "Drug X") |> (\(x) h$keep_min_pct(x, 10, "Drug X"))(), 10, "Control", "Drug X")
  expect_equal(pt(both), "a")
  expect_equal(pt(f(h$keep_min_pct(ard, 6, "Drug X"), 6, "Control", "Drug X")), c("a", "g", "h"))
  # (as computed, not as printed: 15 - 5 is 9.99999... in floating point)
  expect_lt(0.15 - 0.05, 0.1)
  adsl <- data.frame(USUBJID = sprintf("S%02d", 1:200), TRT = rep(c("Control", "Drug X"), each = 100))
  ae <- merge(data.frame(USUBJID = c(adsl$USUBJID[101:115], adsl$USUBJID[1:5]), SOC = "S", PT = "p"), adsl, by = "USUBJID")
  ard2 <- cards::ard_stack_hierarchical(ae, variables = c(SOC, PT), by = TRT, denominator = adsl, id = USUBJID, over_variables = TRUE)
  expect_equal(pt(f(ard2, 10, "Control")), "p")
  expect_equal(pt(f(ard2, 10.1, "Control")), character())
  # (the control group is needed)
  expect_error(f(ard, 10), "ref_group")
  expect_error(f(ard, "x", "Control"), "number")
  expect_error(f(ard, 10, "Placebo"), "Placebo")
})

test_that("SR1478 SR1479 SR1480 t_hierarchy: min_pct_in a group's name, min_diff; the counts and the difference keep the same rows", {
  hier_skip()
  skip_if_not_installed("ratesci")
  d <- hier_study3(file.path(tempdir(), "hier-mindiff"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  cl <- c("  TRT01A:", "    - value: Control", "    - value: Drug X", "    - value: Drug Y")
  rep3 <- function(id, tpl) { r <- hier_report(id, tpl, hier_teae); i <- grep("^codelists:", r); c(r[seq_len(i)], cl, r[-seq_len(i + 3L)]) }
  rd <- c("  ref_group: Control", "  compare: [Drug X, Drug Y]")
  all <- hier_run(d, "H-40", rep3("H-40", c(hier_tpl, rd)), rtf = FALSE)
  cut <- hier_run(d, "H-41", rep3("H-41", c(hier_tpl, rd, "  min_diff: 5")), rtf = FALSE)
  x <- as.data.frame(cut$ard)
  # (the same terms in the counts and in the difference; fewer than without)
  l2 <- function(a, ids) { a <- as.data.frame(a); a <- a[a$analysis_id %in% ids & a$stat_name %in% c("n", "estimate"), ]
    sort(unique(hier_chr(a$variable_level))) }
  expect_equal(l2(cut$ard, "L2"), l2(cut$ard, "RD_L2"))
  expect_lt(length(l2(cut$ard, "L2")), length(l2(all$ard, "L2")))
  # (each kept term has a difference of 5 points or more in a comparison)
  e <- x[x$analysis_id == "RD_L2" & x$stat_name == "estimate", ]
  est <- vapply(e$stat, function(s) as.numeric(unlist(s))[1L], 0)
  best <- tapply(est, hier_chr(e$variable_level), max, na.rm = TRUE)
  expect_true(all(best >= 0.05 - 1e-9))
  # (min_pct_in a group's name)
  g <- hier_run(d, "H-42", rep3("H-42", c(hier_tpl, "  min_pct: 25", "  min_pct_in: Drug Y")), rtf = FALSE)
  p <- as.data.frame(g$ard)
  p <- p[p$analysis_id == "L2" & p$stat_name == "p" & hier_chr(p$group1_level) == "Drug Y", ]
  expect_true(all(vapply(p$stat, function(s) as.numeric(unlist(s))[1L], 0) >= 0.25))
  expect_error(hier_run(d, "H-43", rep3("H-43", c(hier_tpl, "  min_pct: 25", "  min_pct_in: Placebo")), rtf = FALSE), "Placebo")
  # (min_diff without ref_group)
  expect_error(hier_run(d, "H-44", rep3("H-44", c(hier_tpl, "  min_diff: 5")), rtf = FALSE), "ref_group")
  # (min_diff 0 is a number: it asks for rises and ties)
  z <- hier_run(d, "H-45", rep3("H-45", c(hier_tpl, rd, "  min_diff: 0")), rtf = FALSE)
  expect_lte(length(l2(z$ard, "L2")), length(l2(all$ard, "L2")))
  expect_equal(l2(z$ard, "L2"), l2(z$ard, "RD_L2"))
})

# The header cells of a run's RTF: the groups' (the cells with an N) and the difference columns' (the cells
# that say "Risk difference"), each in the order the page prints them, the text of its first line
hier_head_cells <- function(rtf) {
  x <- paste(readLines(rtf, warn = FALSE), collapse = "\n")
  row <- grep("n \\(%\\)", strsplit(x, "\\trowd", fixed = TRUE)[[1L]], value = TRUE)[1L]
  cells <- strsplit(row, "\\cell", fixed = TRUE)[[1L]]
  cells <- trimws(sub("^.*\\\\ri0 ", "", cells))
  first <- sub("\\\\line.*$", "", cells)
  list(groups = first[grepl("(N=", cells, fixed = TRUE)],
       pairs = first[grepl("Risk difference", cells, fixed = TRUE)])
}

# A report of the three-group study with the by variable's code list as given (NULL: none)
hier_report3 <- function(id, tpl, list_lines = NULL) {
  r <- hier_report(id, tpl, hier_teae)
  i <- grep("^codelists:", r)
  c(r[seq_len(i - 1L)], if (length(list_lines)) c("codelists:", list_lines), r[-seq_len(i + 3L)])
}

test_that("SR1464 SR1483 t_hierarchy: the difference columns follow the group columns -- the report's list in another order, with labels, a planned group nobody has", {
  hier_skip()
  skip_if_not_installed("ratesci")
  d <- hier_study3(file.path(tempdir(), "hier-one-source"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  ref <- c("  ref_group: Control")
  agree <- function(h, ref_name, order = NULL) {
    others <- setdiff(h$groups, ref_name)
    want <- paste(order %||% others, "vs", ref_name)
    expect_equal(h$pairs, want)
  }
  # (the list in another order: the columns in it, the pairs after it, compare not written)
  rev <- hier_run(d, "H-50", hier_report3("H-50", c(hier_tpl, ref),
                    c("  TRT01A:", "    - value: Drug Y", "    - value: Control", "    - value: Drug X")))
  h <- hier_head_cells(rev$rtf)
  expect_equal(h$groups, c("Drug Y", "Control", "Drug X"))
  agree(h, "Control")
  # (labels in the list: the columns show them and the pairs name the same)
  lab <- c("  TRT01A:", "    - {value: Control, label: Placebo}", "    - {value: Drug X, label: High dose}",
           "    - {value: Drug Y, label: Low dose}")
  l1 <- hier_run(d, "H-51", hier_report3("H-51", c(hier_tpl, ref), lab))
  h <- hier_head_cells(l1$rtf)
  expect_equal(h$groups, c("Placebo", "High dose", "Low dose"))
  agree(h, "Placebo")
  # (compare written, in another order than the groups: its order holds, the names are the columns')
  l2 <- hier_run(d, "H-52", hier_report3("H-52", c(hier_tpl, ref, "  compare: [Drug Y, Drug X]"), lab))
  h <- hier_head_cells(l2$rtf)
  expect_equal(h$groups, c("Placebo", "High dose", "Low dose"))
  agree(h, "Placebo", order = c("Low dose", "High dose"))
  # (a group the list plans that nobody has: its column stands, its difference cells are a dash, no stop)
  plan <- c("  TRT01A:", "    - value: Control", "    - value: Drug X", "    - value: Drug Y", "    - value: Drug Z")
  p1 <- hier_run(d, "H-53", hier_report3("H-53", c(hier_tpl, ref), plan))
  h <- hier_head_cells(p1$rtf)
  expect_equal(h$groups, c("Control", "Drug X", "Drug Y", "Drug Z"))
  agree(h, "Control")
  rtf <- paste(readLines(p1$rtf, warn = FALSE), collapse = "\n")
  expect_gt(lengths(regmatches(rtf, gregexpr("\\li0\\ri0 -\\cell", rtf, fixed = TRUE))), 0L)
  # (SR1546: the study's own list, where the report gives none: the columns in
  # its order with its labels, and the pairs name the same)
  f <- file.path(d, "spec", "defaults.yml")
  y <- yaml::read_yaml(f) %||% list()
  y$codelists$TRT01A <- list(list(value = "Drug Y", label = "Low"), list(value = "Control", label = "Plc"),
                             list(value = "Drug X", label = "High"))
  yaml::write_yaml(y, f)
  s1 <- hier_run(d, "H-54", hier_report3("H-54", c(hier_tpl, ref, "  compare: [Drug X, Drug Y]")))
  h <- hier_head_cells(s1$rtf)
  expect_equal(h$groups, c("Low", "Plc", "High"))
  agree(h, "Plc", order = c("High", "Low"))
})

test_that("SR1464 SR1483 t_hierarchy: three groups, no compare and no code list of the report's: the program stops and says the line to write", {
  hier_skip()
  skip_if_not_installed("ratesci")
  d <- hier_study3(file.path(tempdir(), "hier-one-source-stop"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  expect_error(hier_run(d, "H-55", hier_report3("H-55", c(hier_tpl, "  ref_group: Control")), rtf = FALSE),
               "Write the line `compare: \\[Drug (X|Y), Drug (X|Y)\\]`")
})

test_that("SR1464 t_hierarchy: three differences or more get narrower row-title and group columns, one and two stay as they are", {
  hier_skip()
  d <- hier_study3(file.path(tempdir(), "hier-widths"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  widths <- function(compare) {
    r <- hier_report("H-60", c(hier_tpl, "  ref_group: Control", compare), hier_teae,
                     codelists = c("    - value: Drug Y", "    - value: Drug Z"))
    f <- tempfile(fileext = ".yml")
    writeLines(r, f)
    o <- tfl_template_resolve(tfl_read_output(f), study = d)
    it <- Filter(function(i) identical(i$fn, "plan_columns"), o$content)
    unlist(it[[length(it)]]$args$widths)
  }
  expect_equal(widths("  compare: [Drug X, Drug Y]"), c(row_label = 40, .values = 18, `Drug X vs Control` = 24, `Drug Y vs Control` = 24))
  expect_equal(widths("  compare: [Drug X, Drug Y, Drug Z]"),
               c(row_label = 26, .values = 16, `Drug X vs Control` = 28, `Drug Y vs Control` = 28, `Drug Z vs Control` = 28))
  expect_equal(widths("  compare: [Drug X]"), c(row_label = 40, .values = 18, risk_diff = 24))
})

test_that("SR1461 t_hierarchy sort_by: a word for every variable or by variable; an unnamed one takes frequency, an unknown one stops", {
  keys <- function(...) {
    r <- tfl_template_resolve(list(id = "X", kind = "table", template = list(
      name = "tflspec_v1/t_hierarchy", from = "ADAE", by = "TRT01A", ...)))
    as.character(unlist(Filter(function(i) identical(i$fn, "plan_sort"), r$content)[[1L]]$args$keys))
  }
  h3 <- c("AEBODSYS", "AEDECOD", "AETOXGR")
  all_of <- function(w) as.list(stats::setNames(rep(w, 3L), h3))
  # one word is that word for every variable
  expect_identical(keys(hierarchy = h3, sort_by = "frequency"), keys(hierarchy = h3))
  expect_identical(keys(hierarchy = h3, sort_by = all_of("frequency")), keys(hierarchy = h3))
  expect_identical(keys(hierarchy = h3, sort_by = all_of("levels")), keys(hierarchy = h3, sort_by = "levels"))
  # a variable not named takes frequency
  expect_identical(keys(hierarchy = h3, sort_by = list(AETOXGR = "levels")),
                   c(".overall", "-n@group1", "group1", "-n@group2", "group2", ".depth"))
  expect_identical(keys(hierarchy = h3, sort_by = list(AEBODSYS = "frequency", AETOXGR = "levels")),
                   keys(hierarchy = h3, sort_by = list(AETOXGR = "levels")))
  # a variable that is not in hierarchy, a list, another word
  expect_error(keys(hierarchy = h3, sort_by = list(AESOC = "levels")),
               "sort_by names AESOC, not a variable of hierarchy (AEBODSYS, AEDECOD, AETOXGR).", fixed = TRUE)
  expect_error(keys(hierarchy = h3, sort_by = c("frequency", "frequency", "levels")),
               "(`sort_by: {<variable>: levels}`); the report gives a list of 3.", fixed = TRUE)
  expect_error(keys(hierarchy = h3, sort_by = list(AEDECOD = "often")),
               "sort_by (AEDECOD) is one of frequency, levels, risk_diff; the report gives \"often\"", fixed = TRUE)
  # (a list of one word in a report's file is that word)
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("id: X", "kind: table", "template:", "  name: tflspec_v1/t_hierarchy", "  from: ADAE", "  by: TRT01A",
               "  hierarchy: [AEBODSYS, AEDECOD, AETOXGR]", "  sort_by: [levels]"), f)
  r <- Filter(function(i) identical(i$fn, "plan_sort"), tfl_template_resolve(f)$content)[[1L]]$args$keys
  expect_identical(as.character(unlist(r)), keys(hierarchy = h3, sort_by = "levels"))
  # (sort_column counts for a level by frequency: with none, an error)
  expect_error(keys(hierarchy = h3, sort_by = all_of("levels"), sort_column = "Control"), "sort_column")
})

test_that("SR1461 SR1464 t_hierarchy: ref_group with sort_by by variable -- the sort and the difference columns go together", {
  hier_skip()
  skip_if_not_installed("ratesci")
  d <- hier_study3(file.path(tempdir(), "hier-sort-rd"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  lst <- c("  TRT01A:", "    - value: Control", "    - value: Drug X", "    - value: Drug Y")
  r <- hier_run(d, "H-70", hier_report3("H-70", c(hier_tpl, "  ref_group: Control", "  compare: [Drug X, Drug Y]",
                                                  "  sort_by:", "    AEBODSYS: levels", "    AEDECOD: frequency"), lst))
  h <- hier_head_cells(r$rtf)
  expect_equal(h$pairs, c("Drug X vs Control", "Drug Y vs Control"))
  # (the SOC rows in the letters' order, the difference rows beside the counts: one RD row for each term of the counts)
  a <- as.data.frame(r$ard)
  soc <- function(id) { x <- a[a$analysis_id == id & a$stat_name %in% c("n", "estimate"), ]; unique(hier_chr(x$variable_level)) }
  expect_setequal(soc("L1"), soc("RD_L1"))
  expect_setequal(soc("L2"), soc("RD_L2"))
})

# The table of a run as a data frame (the overall row first, a level's own row with an empty label)
hier_table <- function(d, id, lines, edit = identity) {
  h <- hier_run(d, id, lines, rtf = FALSE)
  st <- tfl_read_study_spec(d)
  o <- tfl_template_resolve(tfl_read_output(file.path(d, "spec", "outputs", paste0(id, ".yml"))), study = d)
  a <- edit(h$ard)
  p <- tfl_content_run(o, a[setdiff(names(a), c("output_id", "population_id"))], study = st$study)
  as.data.frame(rtfreporter::plan_apply(p, "table"))
}

test_that("SR1481 SR1482 t_hierarchy sort_by risk_diff: the first comparison's difference, largest first, at each level; ref_group is needed", {
  hier_skip()
  skip_if_not_installed("ratesci")
  d <- hier_study3(file.path(tempdir(), "hier-sort-diff"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  lst <- c("  TRT01A:", "    - value: Control", "    - value: Drug X", "    - value: Drug Y")
  est <- function(t, col) as.numeric(sub(" .*$", "", trimws(as.character(t[[col]]))))
  # a level's own rows (label empty, after the overall row), and the terms under each
  check <- function(t, col) {
    e <- est(t, col)
    own <- is.na(t$label) & seq_len(nrow(t)) > 1L
    expect_false(is.unsorted(rev(e[own])))
    blk <- cumsum(own)
    for (b in unique(blk[blk > 0L])) {
      i <- which(blk == b & !own)
      expect_false(is.unsorted(rev(e[i])))
    }
    expect_gt(sum(own), 3L)
  }
  # the first comparison is the first of compare: Drug Y here, then Drug X
  y <- hier_table(d, "H-81", hier_report3("H-81", c(hier_tpl, "  ref_group: Control", "  compare: [Drug Y, Drug X]",
                                                  "  sort_by: risk_diff"), lst))
  expect_equal(grep("vs Control", names(y), value = TRUE), c("Drug Y vs Control", "Drug X vs Control"))
  check(y, "Drug Y vs Control")
  x <- hier_table(d, "H-82", hier_report3("H-82", c(hier_tpl, "  ref_group: Control", "  compare: [Drug X, Drug Y]",
                                                  "  sort_by: risk_diff"), lst))
  check(x, "Drug X vs Control")
  # (another first comparison, another order)
  expect_false(identical(x$label, y$label))
  # one word for a variable, frequency for the other
  m <- hier_table(d, "H-83", hier_report3("H-83", c(hier_tpl, "  ref_group: Control", "  compare: [Drug X, Drug Y]",
                                                  "  sort_by:", "    AEBODSYS: risk_diff"), lst))
  own <- is.na(m$label) & seq_len(nrow(m)) > 1L
  expect_false(is.unsorted(rev(est(m, "Drug X vs Control")[own])))
  # no ref_group: an error that names it; sort_column with a variable by frequency is no error
  expect_error(hier_run(d, "H-84", hier_report3("H-84", c(hier_tpl, "  sort_by: risk_diff"), lst), rtf = FALSE),
               "ref_group", fixed = TRUE)
  expect_no_error(hier_run(d, "H-85", hier_report3("H-85", c(hier_tpl, "  ref_group: Control", "  compare: [Drug X, Drug Y]",
                                                           "  sort_column: Control", "  sort_by:", "    AEBODSYS: risk_diff"), lst), rtf = FALSE))
})

test_that("SR1481 SR1482 t_hierarchy sort_by risk_diff: the keys -- the difference, the count, the name; one level, one comparison or several", {
  keys <- function(...) {
    r <- tfl_template_resolve(list(id = "X", kind = "table", template = list(
      name = "tflspec_v1/t_hierarchy", from = "ADAE", by = "TRT01A", ...)))
    as.character(unlist(Filter(function(i) identical(i$fn, "plan_sort"), r$content)[[1L]]$args$keys))
  }
  expect_identical(keys(hierarchy = c("AEBODSYS", "AEDECOD"), sort_by = "risk_diff", ref_group = "Control"),
                   c(".overall", "-estimate@group1", "-n@group1", "group1", ".depth", "-estimate", "-n", "label"))
  expect_identical(keys(hierarchy = c("AEBODSYS", "AEDECOD"), sort_by = "risk_diff", ref_group = "Control", compare = c("Drug Y", "Drug X")),
                   c(".overall", "-estimate@group1[Drug Y vs Control]", "-n@group1", "group1", ".depth",
                     "-estimate[Drug Y vs Control]", "-n", "label"))
  expect_identical(keys(hierarchy = "AEDECOD", sort_by = "risk_diff", ref_group = "Control"),
                   c(".overall", ".depth", "-estimate", "-n", "label"))
  # (a variable by frequency beside one by risk_diff: sort_column is its, no stop)
  expect_identical(keys(hierarchy = c("AEBODSYS", "AEDECOD"), sort_by = list(AEBODSYS = "risk_diff"), ref_group = "Control", sort_column = "Control"),
                   c(".overall", "-estimate@group1", "-n@group1", "group1", ".depth", "-n[Control]", "label"))
  expect_error(keys(hierarchy = c("AEBODSYS", "AEDECOD"), sort_by = "risk_diff", ref_group = "Control", sort_column = "Control"), "sort_column")
  expect_error(keys(hierarchy = c("AEBODSYS", "AEDECOD"), sort_by = "risk_diff"), "sort_by risk_diff orders the rows by the risk difference: write ref_group")
})

test_that("SR1481 t_hierarchy sort_by risk_diff: a row with no estimate goes last in its block, at each level", {
  hier_skip()
  skip_if_not_installed("ratesci")
  d <- hier_study3(file.path(tempdir(), "hier-sort-na"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  lst <- c("  TRT01A:", "    - value: Control", "    - value: Drug X", "    - value: Drug Y")
  lines <- function(id) hier_report3(id, c(hier_tpl, "  ref_group: Control", "  compare: [Drug X, Drug Y]", "  sort_by: risk_diff"), lst)
  base <- hier_table(d, "H-86", lines("H-86"))
  own <- is.na(base$label) & seq_len(nrow(base)) > 1L
  top_soc <- as.character(base$group1[own][1L])
  top_pt <- as.character(base$label[!own & seq_len(nrow(base)) > 1L][1L])
  # (the same report; the first comparison's estimate of its best SOC and of the best term of that SOC, taken away)
  blank <- function(ard) {
    x <- as.data.frame(ard)
    first <- x$stat_name %in% "estimate" & x$COMPARISON %in% "Drug X vs Control"
    lv <- hier_chr(x$variable_level)
    g1 <- hier_chr(x$group1_level)
    hit <- first & ((x$analysis_id %in% "RD_L1" & lv %in% top_soc) | (x$analysis_id %in% "RD_L2" & g1 %in% top_soc & lv %in% top_pt))
    expect_equal(sum(hit), 2L)
    ard$stat[hit] <- list(NA_real_)
    ard
  }
  t <- hier_table(d, "H-87", lines("H-87"), edit = blank)
  own2 <- is.na(t$label) & seq_len(nrow(t)) > 1L
  socs <- as.character(t$group1[own2])
  # (the best SOC is now the last one; the others keep their order)
  expect_equal(socs, c(setdiff(as.character(base$group1[own]), top_soc), top_soc))
  # (and its best term the last of its own block)
  blk <- t$label[!own2 & t$group1 %in% top_soc & seq_len(nrow(t)) > 1L]
  expect_equal(as.character(blk[length(blk)]), top_pt)
  expect_gt(length(blk), 1L)
})

# A level of the worst-level column that worst_levels lacks: the run stops with the count and the way out, and
# tfl_check_spec(adam = ) says it first as an error (SR1524)
wl_count <- function(col, level, extra = TRUE) {
  ae <- as.data.frame(tflspec::adae)
  saf <- as.data.frame(tflspec::adsl)$USUBJID[as.data.frame(tflspec::adsl)$SAFFL %in% "Y"]
  sum(ae$TRTEMFL %in% "Y" & ae$USUBJID %in% saf & as.character(ae[[col]]) %in% level & extra)
}
wl_run <- function(d, id, ...) {
  tryCatch(hier_run(d, id, hier_report(id, c(hier_tpl, ...), hier_teae), rtf = FALSE), error = conditionMessage)
}

test_that("SR1524 t_hierarchy: a level outside worst_levels stops with its count and the way out, and the check says the same first", {
  hier_skip()
  d <- hier_study(file.path(tempdir(), "hier-worst-out"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  # one level outside: the grade 5 (the records of the safety set's treatment-emergent events)
  n5 <- wl_count("ATOXGR", "5")
  expect_gt(n5, 1L)
  one <- sprintf("worst_var ATOXGR: %d records have the level 5, which is not in worst_levels (1, 2, 3, 4); add the level to worst_levels.", n5)
  err <- wl_run(d, "H-30", "  worst_var: ATOXGR", "  worst_levels: [\"1\", \"2\", \"3\", \"4\"]")
  expect_match(err, one, fixed = TRUE)
  # the check, before any run, in the same words, as an error
  ck <- suppressMessages(suppressWarnings(tfl_check_spec(d, adam = TRUE)))
  ck <- ck[ck$output_id %in% "H-30" & ck$level %in% "error", , drop = FALSE]
  expect_identical(nrow(ck), 1L)
  expect_identical(ck$message, one)
  # several levels outside, each with its count
  n3 <- wl_count("ATOXGR", "3"); n4 <- wl_count("ATOXGR", "4")
  err <- wl_run(d, "H-31", "  worst_var: ATOXGR", "  worst_levels: [\"1\", \"2\"]")
  expect_match(err, sprintf("worst_var ATOXGR: %d records have levels that are not in worst_levels (1, 2): 3 (%d records), 4 (%d records), 5 (%d records); add the levels to worst_levels.",
                            n3 + n4 + n5, n3, n4, n5), fixed = TRUE)
  # all the levels given: it goes on
  ok <- wl_run(d, "H-32", "  worst_var: ATOXGR", "  worst_levels: [\"1\", \"2\", \"3\", \"4\", \"5\"]")
  expect_true(is.list(ok))
})

test_that("SR1524 t_hierarchy: a level only in the records the report drops is no stop and no check row", {
  hier_skip()
  d <- hier_study(file.path(tempdir(), "hier-worst-drop"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  # the grade 5 is only in records the report's own condition drops
  r <- c("  - id: rec_sub", "    where: !r TRTEMFL == \"Y\" & ATOXGR != \"5\"")
  rep <- hier_report("H-33", c(hier_tpl, "  worst_var: ATOXGR", "  worst_levels: [\"1\", \"2\", \"3\", \"4\"]"), r)
  res <- tryCatch(hier_run(d, "H-33", rep, rtf = FALSE), error = conditionMessage)
  expect_true(is.list(res))
  ck <- suppressMessages(suppressWarnings(tfl_check_spec(d, adam = TRUE)))
  expect_identical(nrow(ck[ck$output_id %in% "H-33" & ck$level %in% "error", , drop = FALSE]), 0L)
})

test_that("SR1524 ard_hierarchical_worst(): the levels are compared as text (the grade 5 as a number and as a text), and a level outside names its count", {
  skip_on_cran()
  skip_if_not_installed("cards")
  e <- new.env(parent = globalenv())
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = e)
  ae <- data.frame(USUBJID = paste0("S", 1:6), TRT = c("A", "A", "A", "B", "B", "B"), SOC = "X", PT = "Y",
                   GR = c(1, 5, 5, 2, 5, 1), stringsAsFactors = FALSE)
  den <- data.frame(USUBJID = paste0("S", 1:6), TRT = c("A", "A", "A", "B", "B", "B"), stringsAsFactors = FALSE)
  run <- function(...) e$ard_hierarchical_worst(ae, by = TRT, variables = c(SOC, PT), worst = GR, id = USUBJID,
                                                denominator = den, ...)
  # (the number 5 and the text "5" are the same level)
  expect_s3_class(run(worst_levels = c("1", "2", "5")), "data.frame")
  expect_s3_class(run(worst_levels = c(1, 2, 5)), "data.frame")
  expect_error(run(worst_levels = c(1, 2)), "worst_var GR: 3 records have the level 5, which is not in worst_levels (1, 2); add the level to worst_levels.", fixed = TRUE)
  expect_error(run(worst_levels = "1"), "worst_var GR: 4 records have levels that are not in worst_levels (1): 2 (1 record), 5 (3 records); add the levels to worst_levels.", fixed = TRUE)
  # (one record: the singular)
  ae$GR[c(2, 3)] <- 1
  expect_error(run(worst_levels = c(1, 2)), "1 record has the level 5, which is not in worst_levels (1, 2)", fixed = TRUE)
})

test_that("SR1464 t_hierarchy: a code list the report gives by reference makes the same difference columns as the list in place", {
  hier_skip()
  skip_if_not_installed("ratesci")
  d <- hier_study3(file.path(tempdir(), "hier-rd-ref"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  arms <- c("Control", "Drug X", "Drug Y")
  rep_of <- function(id, cl, study = NULL) {
    if (length(study)) writeLines(c("codelists:", study), file.path(d, "spec", "defaults.yml"))
    c(paste0("id: ", id), "kind: table", "label: Records by hierarchy", "codelists:", cl,
      "template:", "  name: tflspec_v1/t_hierarchy", "  population: SAF", hier_tpl, "  ref_group: Control",
      "data:", hier_teae)
  }
  pairs <- function(r) sort(unique(as.data.frame(r$ard)$COMPARISON[as.data.frame(r$ard)$analysis_id == "RD_ANY"]))
  heads <- function(r) {
    txt <- paste(readLines(r$rtf, warn = FALSE), collapse = "")
    sort(unique(trimws(regmatches(txt, gregexpr("[A-Za-z ]+ vs [A-Za-z ]+", txt))[[1L]])))
  }
  want <- c("Drug X vs Control", "Drug Y vs Control")
  rows <- c("  TRT01A:", paste0("    - value: ", arms))
  inplace <- hier_run(d, "RF-1", rep_of("RF-1", rows, "  ARMS: [Control, Drug X, Drug Y]"))
  expect_setequal(pairs(inplace), want)
  # (the study's list of another name, by reference: no compare written, no stop)
  ref <- hier_run(d, "RF-2", rep_of("RF-2", "  TRT01A: {list: ARMS}"))
  expect_setequal(pairs(ref), want)
  expect_setequal(heads(ref), want)
  expect_identical(as.data.frame(ref$ard)$stat, as.data.frame(inplace$ard)$stat)
  # (the same name, the whole list)
  same <- hier_run(d, "RF-3", rep_of("RF-3", "  TRT01A: {list: TRT01A}", "  TRT01A: [Control, Drug X, Drug Y]"))
  expect_setequal(pairs(same), want)
  # (codes: the columns the report picks, of the study's list of another name and of the same name)
  for (cl in c("ARMS", "TRT01A")) {
    pick <- hier_run(d, "RF-4", rep_of("RF-4", paste0("  TRT01A: {list: ", cl, ", codes: [Control, Drug X, Drug Y]}"),
                                        paste0("  ", cl, ": [Control, Drug X, Drug Y, Drug Z]")), rtf = FALSE)
    expect_setequal(pairs(pick), want)
  }
  # (the sheets keep the reference, not its rows)
  st <- tfl_read_study_spec(d)
  sp <- tfl_template_to_spec(tfl_read_output(file.path(d, "spec", "outputs", "RF-4.yml")), st)
  expect_identical(sp$codelists$TRT01A$list, "TRT01A")
  # (K31 says nothing of a list the report has)
  old <- setwd(d)
  on.exit(setwd(old), add = TRUE)
  r <- suppressMessages(suppressWarnings(tfl_check_spec(d, adam = TRUE)))
  expect_identical(nrow(r[r$item %in% c("plan_levels", "codelists") & r$level %in% "warning", , drop = FALSE]), 0L)
})

test_that("SR1464 t_hierarchy: two groups, by reference or in place: the one difference column as before", {
  hier_skip()
  skip_if_not_installed("ratesci")
  d <- hier_study(file.path(tempdir(), "hier-rd-ref2"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  writeLines(c("codelists:", "  ARMS: [Control, Drug X]"), file.path(d, "spec", "defaults.yml"))
  mk <- function(id, cl) c(paste0("id: ", id), "kind: table", "label: Records by hierarchy", "codelists:", cl,
    "template:", "  name: tflspec_v1/t_hierarchy", "  population: SAF", hier_tpl, "  ref_group: Control", "data:", hier_teae)
  a <- hier_run(d, "RF-5", mk("RF-5", c("  TRT01A:", "    - value: Control", "    - value: Drug X")), rtf = FALSE)
  b <- hier_run(d, "RF-6", mk("RF-6", "  TRT01A: {list: ARMS}"), rtf = FALSE)
  expect_identical(as.data.frame(b$ard)$stat, as.data.frame(a$ard)$stat)
})

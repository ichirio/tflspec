# tflspec_v1/tflspec_hierarchy: the series base template for the records of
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
hier_report <- function(id, tpl, data = character()) {
  c(paste0("id: ", id), "kind: table", "label: Records by hierarchy",
    "common:", "  population: SAF",
    "codelists:", "  TRT01A:", "    - value: Drug X", "    - value: Control",
    "template:", "  name: tflspec_v1/tflspec_hierarchy", tpl,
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

test_that("tflspec_hierarchy on ADAE gives the AE code SPEC's ARD (ae_soc_pt's) and an RTF", {
  hier_skip()
  d <- hier_study(file.path(tempdir(), "hier-ae"))
  on.exit(unlink(d, recursive = TRUE))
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

test_that("tflspec_hierarchy: analysis_ids rename the depths", {
  hier_skip()
  d <- hier_study(file.path(tempdir(), "hier-ids"))
  on.exit(unlink(d, recursive = TRUE))
  h <- hier_run(d, "H-2", hier_report("H-2", c(hier_tpl, "  analysis_ids: {ANY: AEANY, L2: AEPT}"),
                                      hier_teae), rtf = FALSE)
  expect_identical(unique(as.character(h$ard$analysis_id)), c("BIGN", "AEANY", "L1", "AEPT"))
})

test_that("tflspec_hierarchy: from and hierarchy default to ADAE's SOC and PT (D4); by stays required", {
  rep <- function(tpl) list(id = "X", kind = "table",
                            template = c(list(name = "tflspec_v1/tflspec_hierarchy"), tpl))
  r <- tfl_template_resolve(rep(list(by = "TRT01A")))
  expect_identical(r$ard$analysis_data[[2L]]$from, "ADAE")
  a <- tfl_arg_defs(template = "tflspec_v1/tflspec_hierarchy")
  expect_false(any(a$required[a$name %in% c("from", "hierarchy")]))
  expect_identical(unlist(a$default[[which(a$name == "hierarchy")]]), c("AEBODSYS", "AEDECOD"))
  expect_error(tfl_template_resolve(rep(list(from = "ADAE"))), "needs by")
  # the filters: none by default, the rows' where when given (canon 12-07)
  expect_null(r$ard$analysis_data[[2L]]$where)
  r <- tfl_template_resolve(rep(list(by = "TRT01A", where = tfl_r("AESER == \"Y\""),
                                     subject_where = tfl_r("AGE >= 65"))))
  expect_identical(as.character(r$ard$analysis_data[[2L]]$where), "AESER == \"Y\"")
  expect_identical(as.character(r$ard$analysis_data[[1L]]$where), "AGE >= 65")
})

test_that("tflspec_hierarchy: sort_column orders the rows by one arm's count", {
  hier_skip()
  d <- hier_study(file.path(tempdir(), "hier-sort"))
  on.exit(unlink(d, recursive = TRUE))
  # the keys: the arm's count, the SOC by its own
  r <- tfl_template_resolve(
    list(id = "X", kind = "table", template = list(
      name = "tflspec_v1/tflspec_hierarchy", from = "ADAE", by = "TRT01A",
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

test_that("tflspec_hierarchy: empty_text prints when no record is left; none when unset", {
  hier_skip()
  d <- hier_study(file.path(tempdir(), "hier-empty"))
  on.exit(unlink(d, recursive = TRUE))
  none <- c("  - id: rec_sub", "    where: !r TRTEMFL == \"Z\"")
  h <- hier_run(d, "H-4", hier_report("H-4", hier_tpl, none))
  expect_true(any(grepl("No records were reported.", readLines(h$rtf, warn = FALSE), fixed = TRUE)))
  # a report's own sentence
  h <- hier_run(d, "H-5", hier_report("H-5", c(hier_tpl, "  empty_text: No events."), none))
  expect_true(any(grepl("No events.", readLines(h$rtf, warn = FALSE), fixed = TRUE)))
  # unset: no plan_empty card
  r <- tfl_template_resolve(
    list(id = "X", kind = "table", template = list(
      name = "tflspec_v1/tflspec_hierarchy", from = "ADAE", by = "TRT01A",
      hierarchy = "AEDECOD", empty_text = tfl_unset())))
  expect_false("plan_empty" %in% vapply(r$content, function(i) i$fn, ""))
  y <- tfl_template_resolve(
    list(id = "X", kind = "table", template = list(
      name = "tflspec_v1/tflspec_hierarchy", from = "ADAE", by = "TRT01A",
      hierarchy = "AEDECOD", empty_text = "")))
  expect_false("plan_empty" %in% vapply(y$content, function(i) i$fn, ""))
})

test_that("tflspec_hierarchy: min_pct filters the rows; total needs the Total column", {
  hier_skip()
  d <- hier_study(file.path(tempdir(), "hier-pct"))
  on.exit(unlink(d, recursive = TRUE))
  all <- hier_run(d, "H-6", hier_report("H-6", hier_tpl, hier_teae), rtf = FALSE)
  few <- hier_run(d, "H-7", hier_report("H-7", c(hier_tpl, "  min_pct: 20"), hier_teae), rtf = FALSE)
  rows <- function(a) length(unique(as.character(unlist(as.data.frame(a)$variable_level))))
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

test_that("SR0999 SR1000 SR1002 tflspec_hierarchy: risk_diff adds the RD analyses, a difference and its interval a row", {
  hier_skip()
  skip_if_not_installed("ratesci")
  d <- hier_study(file.path(tempdir(), "hier-rd"))
  on.exit(unlink(d, recursive = TRUE))
  h <- hier_run(d, "H-10", hier_report("H-10", c(hier_tpl, "  risk_diff: true",
                                                 "  risk_diff_arms: [Drug X, Control]"), hier_teae))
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
})

test_that("SR1004 tflspec_hierarchy: worst_var splits each arm by the worst level, the code list's order", {
  hier_skip()
  d <- hier_study(file.path(tempdir(), "hier-worst"))
  on.exit(unlink(d, recursive = TRUE))
  expect_no_warning(h <- hier_run(d, "H-11", hier_report(
    "H-11", c(hier_tpl, "  worst_var: AESEV", "  total: true"), hier_teae)))
  a <- as.data.frame(h$ard)
  s <- a[a$analysis_id == "ANY" & a$stat_name == "n" & a$group1 == "TRT01A", ]
  expect_setequal(unique(hier_chr(s$group2_level)), c("MILD", "MODERATE", "SEVERE"))
  # (a subject once, under the worst level: the levels sum to the arm's subjects)
  ae <- tflspec::adae[tflspec::adae$TRTEMFL %in% "Y" & tflspec::adae$TRT01A %in% "Drug X", ]
  by_arm <- sum(as.numeric(unlist(s$stat[hier_chr(s$group1_level) %in% "Drug X"])))
  expect_identical(by_arm, as.numeric(length(unique(ae$USUBJID))))
  # (the Total column, split too)
  txt <- paste(readLines(h$rtf, warn = FALSE), collapse = "\n")
  expect_true(grepl("Total", txt, fixed = TRUE))
  # (the levels' columns in the code list's order)
  pos <- vapply(c("MILD", "MODERATE", "SEVERE"), function(l) regexpr(l, txt, fixed = TRUE)[[1L]], 0)
  expect_true(all(pos > 0) && !is.unsorted(pos))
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

test_that("SR1006 tflspec_hierarchy: min_pct sums a split term's levels", {
  hier_skip()
  d <- hier_study(file.path(tempdir(), "hier-worst-pct"))
  on.exit(unlink(d, recursive = TRUE))
  all <- hier_run(d, "H-12", hier_report("H-12", c(hier_tpl, "  worst_var: AESEV"), hier_teae), rtf = FALSE)
  few <- hier_run(d, "H-13", hier_report("H-13", c(hier_tpl, "  worst_var: AESEV", "  min_pct: 20"),
                                         hier_teae), rtf = FALSE)
  term <- function(a) unique(as.character(unlist(as.data.frame(a)$variable_level[as.data.frame(a)$analysis_id == "L2"])))
  expect_lt(length(term(few$ard)), length(term(all$ard)))
  expect_gt(length(term(few$ard)), 0L)
})

test_that("SR1003 SR1007 SR1008 SR1009 tflspec_hierarchy: the risk difference and the worst level need their pieces, and not each other", {
  rep <- function(...) list(id = "X", kind = "table", template = list(
    name = "tflspec_v1/tflspec_hierarchy", from = "ADAE", by = "TRT01A", ...))
  expect_error(tfl_template_resolve(rep(risk_diff = TRUE)), "risk_diff_arms")
  expect_error(tfl_template_resolve(rep(risk_diff = TRUE, risk_diff_arms = c("Drug X", "Control"),
                                        worst_var = "AESEV")), "worst_var")
  expect_error(tfl_template_resolve(rep(worst_var = "AESEV", value_header = "n (%)")), "worst_var")
  # (off: no RD analysis, no `worst` in the count's call)
  r <- tfl_template_resolve(rep())
  ids <- vapply(r$ard$analyses, function(x) as.character(x$id %||% ""), "")
  expect_false(any(grepl("RD", ids)))
  expect_false(any(grepl("worst", unlist(lapply(r$ard$analyses, function(x) as.character(x$args))))))
})

test_that("SR1010 tflspec_hierarchy: risk_diff and worst_var with no record left", {
  hier_skip()
  skip_if_not_installed("ratesci")
  d <- hier_study(file.path(tempdir(), "hier-rdsev-none"))
  on.exit(unlink(d, recursive = TRUE))
  none <- c("  - id: rec_sub", "    where: !r TRTEMFL == \"Z\"")
  h <- hier_run(d, "H-14", hier_report("H-14", c(hier_tpl, "  risk_diff: true",
                                                 "  risk_diff_arms: [Drug X, Control]"), none))
  expect_true(any(grepl("No records were reported.", readLines(h$rtf, warn = FALSE), fixed = TRUE)))
  h <- hier_run(d, "H-15", hier_report("H-15", c(hier_tpl, "  worst_var: AESEV"), none))
  expect_true(any(grepl("No records were reported.", readLines(h$rtf, warn = FALSE), fixed = TRUE)))
})

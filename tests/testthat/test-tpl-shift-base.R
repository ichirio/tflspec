# tflspec_v1/t_shift: the series base template for a shift table, a
# category at baseline (rows) by the same after it (columns under each
# group), a page a parameter.  The package's sample data (fictional) only.

shb_skip <- function() {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("rtfreporter")
}

# The sample ADLB: one ALT subject with no category at baseline (the
# Missing row)
shb_adlb <- function() {
  lb <- tflspec::adlb
  one <- lb$USUBJID[lb$PARAMCD == "ALT"][1L]
  lb$BNRIND[lb$PARAMCD == "ALT" & lb$USUBJID == one] <- NA
  lb
}

# A study of the sample data: ADSL and ADLB, the sample-01 copy of the
# series (its page and cards, fixtures/twin/series/)
shb_study <- function(d) {
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in list(list("adsl", tflspec::adsl), list("adlb", shb_adlb()))) {
    haven::write_xpt(tflspec:::.ai_chr(x[[2L]]), file.path(d, "adam", paste0(x[[1L]], ".xpt")))
  }
  .test_study_init(d, adam = "adam", study_id = "SHB-1")
  copy_series_templates(d, series = "tflspec_v1", dir = test_path("fixtures", "twin", "series"))
  d
}

# The study rule of the worked example (the template's help and the AI
# kit): a subject's worst category after baseline for a parameter, High
# when it has both Low and High
shb_rule <- "dplyr::arrange(match(ANRIND, c(\"HIGH\", \"LOW\", \"NORMAL\"))) |> dplyr::distinct(USUBJID, PARAMCD, .keep_all = TRUE)"

# The report's rec_sub row: after baseline, two parameters, then the rule
shb_rec <- c("  - id: rec_sub",
             "    where: !r PARAMCD %in% c(\"ALT\", \"HGB\") & !ABLFL %in% \"Y\" & AVISIT != \"WORST POST-BASELINE\"",
             paste0("    then: !r '", shb_rule, "'"))

# A report of the template: `tpl` the lines under `template:` (after its
# name), `more` the report's other lines
shb_report <- function(id, tpl, data = shb_rec, more = character()) {
  c(paste0("id: ", id), "kind: table", "label: Shift from baseline",
    "template:", "  name: tflspec_v1/t_shift", "  population: SAF", tpl,
    if (length(data)) c("data:", data), more)
}

shb_tpl <- "  by: [TRT01A]"

# The report written to the study, as its code SPEC; its ARD and RTF
shb_run <- function(d, id, lines, rtf = TRUE) {
  f <- file.path(d, "spec", "outputs", paste0(id, ".yml"))
  writeLines(lines, f)
  invisible(copy_series_templates(d, series = "tflspec_v1"))
  st <- tfl_read_study_spec(d)
  tfl_write_output(tfl_template_to_spec(tfl_read_output(f), st), f)
  st <- tfl_read_study_spec(d)
  ard <- suppressMessages(tfl_build_ard(st, dir = d, output_id = id, save = FALSE))
  list(ard = as.data.frame(ard), rtf = if (rtf) tfl_run_output(id, dir = d))
}

# An ARD's list cell as text ("" for none)
shb_chr <- function(v) {
  if (!is.list(v)) return(ifelse(is.na(v), "", as.character(v)))
  vapply(v, function(x) if (is.null(x) || !length(x) || is.na(x[[1L]])) "" else
    as.character(x[[1L]]), "")
}

# The cells' counts of an ARD: "arm / parameter / post / baseline" -> n
shb_cells <- function(a) {
  a <- a[a$analysis_id != "BIGN" & a$stat_name == "n" & shb_chr(a$group3) != "", ]
  stats::setNames(as.integer(unlist(a$stat)),
                  paste(shb_chr(a$group1_level), shb_chr(a$group2_level),
                        shb_chr(a$group3_level), shb_chr(a$variable_level), sep = " / "))
}

# The same counted with dplyr from the sample data
shb_direct <- function() {
  sl <- tflspec::adsl
  arm <- as.character(sl$TRT01A)
  saf <- data.frame(USUBJID = as.character(sl$USUBJID), TRT01A = arm,
                    stringsAsFactors = FALSE)[sl$SAFFL %in% "Y" & !is.na(arm) & nzchar(arm), ]
  lb <- shb_adlb()
  lb$TRT01A <- NULL
  for (v in c("USUBJID", "PARAMCD", "ANRIND", "BNRIND", "AVISIT", "ABLFL")) {
    lb[[v]] <- as.character(lb[[v]])
  }
  x <- dplyr::inner_join(lb, saf, by = "USUBJID", relationship = "many-to-one")
  x <- dplyr::filter(x, PARAMCD %in% c("ALT", "HGB"), !ABLFL %in% "Y",
                     AVISIT != "WORST POST-BASELINE")
  x <- dplyr::distinct(dplyr::arrange(x, match(ANRIND, c("HIGH", "LOW", "NORMAL"))),
                       USUBJID, PARAMCD, .keep_all = TRUE)
  x$BNRIND[is.na(x$BNRIND) | !nzchar(x$BNRIND)] <- "Missing"
  x <- x[!is.na(x$ANRIND) & nzchar(x$ANRIND), ]
  n <- dplyr::count(x, TRT01A, PARAMCD, ANRIND, BNRIND)
  stats::setNames(n$n, paste(n$TRT01A, n$PARAMCD, n$ANRIND, n$BNRIND, sep = " / "))
}

test_that("t_shift: the worst record by then, counts as dplyr's, a page a parameter", {
  shb_skip()
  d <- shb_study(file.path(tempdir(), "shb-main"))
  on.exit(unlink(d, recursive = TRUE))
  r <- shb_run(d, "S-1", shb_report("S-1", shb_tpl))
  # an analysis a parameter, BIGN first
  expect_identical(unique(as.character(r$ard$analysis_id)), c("BIGN", "ALT", "HGB", "ANY_RECORD"))
  got <- shb_cells(r$ard)
  want <- shb_direct()
  expect_identical(got[got > 0L][sort(names(want))], want[sort(names(want))])
  expect_true(all(got[setdiff(names(got), names(want))] == 0L))
  # the Missing row: the one ALT subject with no baseline category
  miss <- got[grepl("/ ALT / .* / Missing$", names(got))]
  expect_identical(sum(miss), 1L)
  expect_true(all(got[grepl("/ HGB / .* / Missing$", names(got))] == 0L))
  # the Total row: the categories after baseline by the parameter
  tr <- r$ard[r$ard$analysis_id %in% c("ALT", "HGB") & r$ard$variable == "ANRIND" &
                r$ard$stat_name == "n", ]
  expect_gt(nrow(tr), 0L)
  # a page a parameter, its name in the titles; the Total row printed
  txt <- readLines(r$rtf, warn = FALSE)
  # (no list: the name is PARAM's text, SR1549)
  expect_identical(sum(grepl("Parameter: Alanine Aminotransferase (U/L)", txt, fixed = TRUE)), 1L)
  expect_identical(sum(grepl("Parameter: Hemoglobin (g/L)", txt, fixed = TRUE)), 1L)
  expect_true(any(grepl("Missing", txt, fixed = TRUE)))
  expect_true(any(grepl("Total", txt, fixed = TRUE)))
})

test_that("SR0774 t_shift: the Total row and column, on and off, and their calls", {
  res <- function(...) {
    tfl_template_resolve(list(id = "X", kind = "table", template = list(
      name = "tflspec_v1/t_shift", by = "TRT01A", ...)))
  }
  calls <- function(r) length(r$ard$analyses[[2L]]$ards)
  total <- function(r) {
    hit <- Filter(function(i) identical(i$fn, "plan_total"), r$content)
    if (length(hit)) hit[[1L]]$args$direction else "none"
  }
  r <- res()
  expect_identical(c(calls(r), total(r)), c("2", "rows"))
  r <- res(post_total = TRUE)
  expect_identical(c(calls(r), total(r)), c("4", "both"))
  r <- res(baseline_total = FALSE, post_total = TRUE)
  expect_identical(c(calls(r), total(r)), c("2", "cols"))
  r <- res(baseline_total = FALSE)
  expect_identical(c(calls(r), total(r)), c("1", "none"))
  shb_skip()
  d <- shb_study(file.path(tempdir(), "shb-total"))
  on.exit(unlink(d, recursive = TRUE))
  both <- shb_run(d, "S-2", shb_report("S-2", c(shb_tpl, "  post_total: true")))
  # the Total column: the categories at baseline by the parameter (two
  # groups), as the cells summed over the categories after baseline
  tc <- both$ard[both$ard$analysis_id == "ALT" & both$ard$variable == "BNRIND" &
                   both$ard$stat_name == "n" & shb_chr(both$ard$group3) == "", ]
  cells <- shb_cells(both$ard)
  alt <- cells[grepl("/ ALT /", names(cells))]
  for (i in seq_len(nrow(tc))) {
    arm <- shb_chr(tc$group1_level)[i]
    base <- shb_chr(tc$variable_level)[i]
    sub <- alt[startsWith(names(alt), paste0(arm, " / ALT / ")) & endsWith(names(alt), paste0(" / ", base))]
    expect_identical(as.integer(unlist(tc$stat))[i], sum(sub), info = paste(arm, base))
  }
  # the corner: the subjects of a parameter in each group
  expect_gt(sum(both$ard$analysis_id %in% c("ALT", "HGB") & both$ard$variable == "PARAMCD"), 0L)
  expect_true(file.exists(both$rtf))
  # rtfreporter#1103: BIGN's rows are not the table's (tflspec hands their N
  # to the header apart): a page a parameter and no page of BIGN's own
  # ("group_0"), the header's N each group's, the Total column the last
  # under each group
  x <- paste(readLines(both$rtf, warn = FALSE), collapse = "\n")
  expect_false(grepl("group_0", x, fixed = TRUE))
  expect_false(grepl("N=NA", x, fixed = TRUE))
  big <- tflspec::adsl[tflspec::adsl$SAFFL %in% "Y", ]
  for (arm in unique(as.character(big$TRT01A))) {
    expect_true(grepl(sprintf("N=%d", sum(big$TRT01A %in% arm)), x, fixed = TRUE), info = arm)
  }
  old <- setwd(d)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  pages <- rtfreporter::plan_apply(tflspec:::.output_build_content(tfl_read_outputs(d)[["S-2"]],
                                                                   tfl_read_study_spec(d)))
  expect_length(pages, 2L)
  expect_false(any(grepl("group_0", names(pages), fixed = TRUE)))
  cols <- names(pages[[1L]]$data)
  last <- vapply(split(cols, sub("____.*$", "", cols)), function(v) v[length(v)], "")
  last <- last[grepl("____", last)]
  expect_true(length(last) > 0L && all(grepl("____Total$", last)), info = paste(cols, collapse = " | "))
  none <- shb_run(d, "S-3", shb_report("S-3", c(shb_tpl, "  baseline_total: false")), rtf = FALSE)
  expect_false(any(none$ard$variable == "ANRIND"))
})

test_that("t_shift: the Total column across the groups (total), its counts the groups' summed over all the groups' N (#1147)", {
  res <- function(...) {
    tfl_template_resolve(list(id = "X", kind = "table", template = list(
      name = "tflspec_v1/t_shift", by = "TRT01A", ...)))
  }
  plan_total <- function(r) Filter(function(i) identical(i$fn, "plan_total"), r$content)
  # off by default (the series' total): no overall, as before
  r <- res()
  expect_false(isTRUE(r$ard$analyses[[2L]]$overall))
  # on: the item's overall, its by the groups; plan_total of the columns
  # with total_label
  r <- res(total = TRUE, baseline_total = FALSE, total_label = "All")
  sh <- r$ard$analyses[[2L]]
  expect_true(isTRUE(sh$overall))
  expect_identical(unlist(sh$by), "TRT01A")
  expect_identical(plan_total(r)[[1L]]$args[c("direction", "label", "row_label", "over")],
                   list(direction = "cols", label = "All", row_label = "Total", over = "TRT01A"))
  # with the Total row and post_total's columns: both, over the groups and
  # the categories after baseline, the Total row its own label
  r <- res(total = TRUE, post_total = TRUE, baseline_total_label = "All rows")
  expect_identical(plan_total(r)[[1L]]$args[c("direction", "label", "row_label", "over")],
                   list(direction = "both", label = "Total", row_label = "All rows",
                        over = c("TRT01A", "ANRIND")))
  shb_skip()
  d <- shb_study(file.path(tempdir(), "shb-all"))
  on.exit(unlink(d, recursive = TRUE))
  r <- shb_run(d, "S-6", shb_report("S-6", c(shb_tpl, "  total: true", "  baseline_total: false")))
  a <- r$ard
  # the overall rows: a parameter and a category after baseline, no group
  ov <- a[a$analysis_id %in% c("ALT", "HGB") & shb_chr(a$group1) == "PARAMCD" &
            a$variable == "BNRIND", ]
  expect_gt(nrow(ov), 0L)
  expect_identical(unique(as.character(ov$analysis_id)), c("ALT", "HGB"))
  n <- ov[ov$stat_name == "n", ]
  got <- stats::setNames(as.integer(unlist(n$stat)),
                         paste(shb_chr(n$group1_level), shb_chr(n$group2_level),
                               shb_chr(n$variable_level), sep = " / "))
  # each the groups' cells summed
  cells <- shb_cells(a)
  summed <- tapply(cells, sub("^[^/]* / ", "", names(cells)), sum)
  expect_identical(got[sort(names(got))], c(summed[sort(names(got))]))
  expect_identical(sum(got), sum(cells))
  # the denominator: all the groups' N, BIGN's subjects together
  big <- tflspec::adsl[tflspec::adsl$SAFFL %in% "Y", ]
  expect_true(all(as.numeric(unlist(ov$stat[ov$stat_name == "N"])) == nrow(big)))
  p <- as.numeric(unlist(ov$stat[ov$stat_name == "p"]))
  expect_equal(p, as.numeric(unlist(n$stat)) / nrow(big))
  # the RTF: the Total column, last, its N all the groups'
  x <- paste(readLines(r$rtf, warn = FALSE), collapse = "\n")
  expect_true(grepl(sprintf("Total (N=%d)", nrow(big)), x, fixed = TRUE))
  old <- setwd(d)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  pages <- rtfreporter::plan_apply(tflspec:::.output_build_content(tfl_read_outputs(d)[["S-6"]],
                                                                   tfl_read_study_spec(d)))
  expect_length(pages, 2L)
  cols <- grep("____", names(pages[[1L]]$data), value = TRUE)
  expect_identical(unique(sub("____.*$", "", cols))[3L], "Total")
  expect_true(all(startsWith(cols[seq.int(length(cols) - 2L, length(cols))], "Total____")))
  # the same report without total: no overall row, no Total column
  none <- shb_run(d, "S-7", shb_report("S-7", c(shb_tpl, "  baseline_total: false")))
  expect_false(any(none$ard$analysis_id %in% c("ALT", "HGB") & shb_chr(none$ard$group1) == "PARAMCD"))
  expect_false(grepl("Total (N=", paste(readLines(none$rtf, warn = FALSE), collapse = "\n"),
                     fixed = TRUE))
})

test_that("t_shift: total with the Total row and post_total -- the Total group's own Total row and Total column, the row its own label (#1147)", {
  shb_skip()
  d <- shb_study(file.path(tempdir(), "shb-all2"))
  on.exit(unlink(d, recursive = TRUE))
  big <- tflspec::adsl[tflspec::adsl$SAFFL %in% "Y", ]
  for (post in c(FALSE, TRUE)) {
    id <- if (post) "S-9" else "S-8"
    r <- shb_run(d, id, shb_report(id, c(shb_tpl, "  total: true",
                                          if (post) "  post_total: true",
                                          "  baseline_total_label: All rows")))
    a <- r$ard
    # the Total row's overall: the categories after baseline by parameter
    tr <- a[a$analysis_id %in% c("ALT", "HGB") & a$variable == "ANRIND" &
              shb_chr(a$group1) == "PARAMCD" & a$stat_name == "n", ]
    expect_gt(nrow(tr), 0L)
    # the RTF: the Total group's N all the groups', the Total row's label
    x <- paste(readLines(r$rtf, warn = FALSE), collapse = "\n")
    expect_true(grepl(sprintf("Total (N=%d)", nrow(big)), x, fixed = TRUE), info = id)
    expect_true(grepl("All rows", x, fixed = TRUE), info = id)
    old <- setwd(d)
    pages <- rtfreporter::plan_apply(tflspec:::.output_build_content(tfl_read_outputs(d)[[id]],
                                                                     tfl_read_study_spec(d)))
    setwd(old)
    expect_length(pages, 2L)
    tab <- pages[[1L]]$data
    cols <- grep("____", names(tab), value = TRUE)
    expect_identical(unique(sub("____.*$", "", cols))[3L], "Total", info = id)
    # the Total row last, labelled baseline_total_label; under the Total
    # group each count the groups' summed
    expect_identical(tab$row_label[nrow(tab)], "All rows")
    n <- function(k) as.integer(sub("\\s.*$", "", trimws(tab[[k]])))
    for (v in c("HIGH", "LOW", "NORMAL")) {
      expect_identical(n(paste0("Total____", v)),
                       n(paste0("Drug X____", v)) + n(paste0("Control____", v)), info = v)
    }
    # with post_total: each group's Total column and the Total group's own
    expect_identical("Total____Total" %in% cols, post, info = id)
    if (post) {
      inner <- n("Total____HIGH") + n("Total____LOW") + n("Total____NORMAL")
      expect_identical(n("Total____Total"), inner)
      expect_true(all(c("Drug X____Total", "Control____Total") %in% cols))
    }
  }
})

test_that("SR0770 SR0771 t_shift: missing_row off, analysis_ids, and the study's code lists", {
  shb_skip()
  d <- shb_study(file.path(tempdir(), "shb-opts"))
  on.exit(unlink(d, recursive = TRUE))
  r <- shb_run(d, "S-4", shb_report("S-4", c(shb_tpl, "  missing_row: false",
                                              "  analysis_ids: {ALT: ALT_SHIFT}")), rtf = FALSE)
  expect_identical(unique(as.character(r$ard$analysis_id)), c("BIGN", "ALT_SHIFT", "HGB", "ANY_RECORD"))
  expect_false(any(grepl("Missing$", names(shb_cells(r$ard)))))
  # the categories' order and the rows with no subject: the code lists
  # (the sample study has none for BNRIND / ANRIND: the report's own here)
  cl <- c("codelists:",
          "  BNRIND: [{value: LOW}, {value: NORMAL}, {value: HIGH}]",
          "  ANRIND: [{value: LOW}, {value: NORMAL}, {value: HIGH}]")
  r <- shb_run(d, "S-5", shb_report("S-5", shb_tpl, more = cl), rtf = FALSE)
  cells <- shb_cells(r$ard)
  for (p in c("ALT", "HGB")) {
    lv <- unique(sub("^.* / ", "", names(cells)[grepl(paste0("/ ", p, " /"), names(cells))]))
    expect_identical(lv, c("LOW", "NORMAL", "HIGH", "Missing"), info = p)
  }
})

test_that("SR0781 t_shift: by is required", {
  expect_error(tfl_template_resolve(list(id = "X", kind = "table",
                                         template = list(name = "tflspec_v1/t_shift"))),
               "tflspec_v1/t_shift needs by", fixed = TRUE)
})

# the default header's cells of a report of the template with `by`
shb_header <- function(by) {
  r <- tfl_template_resolve(list(id = "X", kind = "table", template = list(
    name = "tflspec_v1/t_shift", by = by)))
  Filter(function(i) identical(i$fn, "plan_col_header"), r$content)[[1L]]$args$header
}

test_that("SR0918 t_shift: one by keeps its two header lines; two by, a spanner line each", {
  expect_identical(shb_header("TRT01A"), list(
    list(line = "1", cols = "row_label"),
    list(line = "1", cols = ".values", span = "TRT01A", text = "{col1} (N={n})"),
    list(line = "2", cols = "row_label", text = "Baseline"),
    list(line = "2", cols = ".values", span = "each", text = "{col}")))
  h <- shb_header(list("TRT01A", "SEX"))
  cell <- function(ln, cols) Filter(function(x) identical(x$line, ln) && identical(x$cols, cols), h)
  expect_identical(cell("1", ".values")[[1L]][c("span", "text")], list(span = "TRT01A", text = "{col1} (N={n})"))
  expect_identical(cell("2", ".values")[[1L]][c("span", "text")], list(span = "SEX", text = "{col2}"))
  expect_identical(cell("3", "row_label")[[1L]]$text, "Baseline")
  expect_identical(cell("3", ".values")[[1L]]$span, "each")
})

test_that("SR0918 t_shift with by [TRT01A, SEX]: the RTF's header has the arms (N) over F and M; sep :: the same", {
  shb_skip()
  d <- shb_study(file.path(tempdir(), "shb-by2"))
  on.exit(unlink(d, recursive = TRUE))
  r <- shb_run(d, "S-2", shb_report("S-2", "  by: [TRT01A, SEX]"))
  txt <- readLines(r$rtf, warn = FALSE)
  expect_true(any(grepl("(N=", txt, fixed = TRUE)))
  expect_gte(sum(grepl("\\bF\\b", txt)), 1L)
  expect_gte(sum(grepl("\\bM\\b", txt)), 1L)
  r2 <- shb_run(d, "S-3", shb_report("S-3", "  by: [TRT01A, SEX]",
                                     more = c("content:", "  - plan_columns: {sep: \"::\"}")))
  txt2 <- readLines(r2$rtf, warn = FALSE)
  expect_identical(sum(grepl("(N=", txt2, fixed = TRUE)), sum(grepl("(N=", txt, fixed = TRUE)))
  expect_identical(sum(grepl("\\bF\\b", txt2)), sum(grepl("\\bF\\b", txt)))
})

test_that("SR1190 code lists also go on a variable only the item's calls (ards:) use: t_shift's post category in its list's order", {
  shb_skip()
  d <- shb_study(file.path(tempdir(), "shb-post-cl"))
  on.exit(unlink(d, recursive = TRUE))
  cl <- c("codelists:",
          "  ANRIND: [{value: LOW}, {value: NORMAL}, {value: HIGH}]")
  r <- shb_run(d, "S-6", shb_report("S-6", shb_tpl, more = cl), rtf = FALSE)
  a <- r$ard[r$ard$analysis_id == "ALT" & r$ard$stat_name == "n" & shb_chr(r$ard$group3) == "ANRIND", ]
  expect_identical(unique(shb_chr(a$group3_level)), c("LOW", "NORMAL", "HIGH"))
})

test_that("SR0918 t_shift with by [TRT01A, SEX] and total: the Total column's heading has its N, not NA", {
  shb_skip()
  d <- shb_study(file.path(tempdir(), "shb-by2-total"))
  on.exit(unlink(d, recursive = TRUE))
  w <- character()
  r <- withCallingHandlers(
    shb_run(d, "S-9", shb_report("S-9", c("  by: [TRT01A, SEX]", "  total: true"))),
    warning = function(x) { w <<- c(w, conditionMessage(x)); invokeRestart("muffleWarning") })
  txt <- readLines(r$rtf, warn = FALSE)
  expect_false(any(grepl("N=NA", txt, fixed = TRUE)))
  # (the subjects counted from the data: each group's, the Total their sum)
  sl <- tflspec::adsl
  arm <- as.character(sl$TRT01A)[sl$SAFFL %in% "Y" & !is.na(sl$TRT01A) & nzchar(as.character(sl$TRT01A))]
  n <- table(arm)
  head <- gsub("\\\\[a-z0-9]+ ?", "", grep("N=", txt, value = TRUE))
  expect_true(any(grepl(sprintf("Total (N=%d)", length(arm)), head, fixed = TRUE)))
  for (a in names(n)) expect_true(any(grepl(sprintf("%s (N=%d)", a, n[[a]]), head, fixed = TRUE)), label = a)
  expect_false(any(grepl("printed as NA", w, fixed = TRUE)))
})

# SR1378 with t_shift: a category that is a factor with the missing row's
# level itself (no code list) keeps it with 0, as the baseline's row and as
# the column after baseline (SR1376); with no such level and no missing
# value there is neither.
shb_study_factor <- function(d, lv) {
  dir.create(file.path(d, "adam"), recursive = TRUE)
  lb <- tflspec::adlb
  for (v in c("BNRIND", "ANRIND")) {
    x <- as.character(lb[[v]]); x[is.na(x)] <- "NORMAL"
    lb[[v]] <- factor(x, levels = lv)
  }
  saveRDS(tflspec:::.ai_chr(tflspec::adsl), file.path(d, "adam", "adsl.rds"))
  saveRDS(lb, file.path(d, "adam", "adlb.rds"))
  .test_study_init(d, adam = "adam", study_id = "SHB-1")
  copy_series_templates(d, series = "tflspec_v1", dir = test_path("fixtures", "twin", "series"))
  d
}

test_that("t_shift: a factor's own Missing level stays, with 0, as the baseline row and the post column; none without it", {
  shb_skip()
  d <- shb_study_factor(file.path(tempdir(), "shb-f1"), c("LOW", "NORMAL", "HIGH", "Missing"))
  on.exit(unlink(d, recursive = TRUE))
  r <- shb_run(d, "S-F1", shb_report("S-F1", shb_tpl), rtf = FALSE)
  cells <- shb_cells(r$ard)
  expect_true(any(grepl("/ Missing$", names(cells))))
  expect_true(all(cells[grepl("/ Missing$", names(cells))] == 0L))
  expect_true(any(grepl("/ Missing / ", names(cells))))
  # missing_row off: as today, the level no record has goes
  r <- shb_run(d, "S-F2", shb_report("S-F2", c(shb_tpl, "  missing_row: false")), rtf = FALSE)
  expect_false(any(grepl("/ Missing$", names(shb_cells(r$ard)))))
  # no such level and no missing value: neither row nor column
  d2 <- shb_study_factor(file.path(tempdir(), "shb-f2"), c("LOW", "NORMAL", "HIGH"))
  on.exit(unlink(d2, recursive = TRUE), add = TRUE)
  r <- shb_run(d2, "S-F3", shb_report("S-F3", shb_tpl), rtf = FALSE)
  expect_false(any(grepl("Missing", names(shb_cells(r$ard)))))
})

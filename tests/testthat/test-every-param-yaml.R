# Every param of every template in the package's series (tfl_series_list()'s
# package folders: tflspec_v1) through the YAML files and into the code:
# the report of the template, with its required args and the rest at their
# defaults, gets each value arg_samples() makes for one param; it is
# written (tfl_write_output()), read back (tfl_read_output()) and must give
# the param identical (after the reader's own normalisation only); resolved
# for the study (tfl_resolve_output()), its code (tfl_content_code(),
# tfl_report_code(), tfl_ard_code()) must differ from the code with the
# param absent -- or the param is display-only by the template's
# definition.  dev-rep RULES section 4.  The study is the fictional sample
# study's data (as_study()).  Fictional data only.

# each template's report: what a report of it needs (its required args, by
# step, and its own data rows); the other params at their defaults
# (the purpose templates left tflspec_v1, canon 2026-11-24: not shipped, not
# walked here)
ep_reports <- list(
  # (a report template: t_summary with other defaults; its analysis
  # variables are the report's)
  t_dm_baseline = c("kind: table", "template:", "  name: tflspec_v1/t_dm_baseline",
                     "  continuous: [AGE]", "  categorical: [SEX]"),
  f_forest_hr = c("kind: figure", "template:", "  name: tflspec_v1/f_forest_hr",
                "  param: OS", "  subgroup_vars: [SEX]",
                "  by: TRT01A",
                "  conditions:", "    - {subgroup: SEX, subgroup_lvl: F, where: !r SEX == \"F\"}"),
  f_km = c("kind: figure", "template:", "  name: tflspec_v1/f_km",
               "  population: ITT", "  param: OS", "  by: TRT01A"),
  f_km_fn = c("kind: figure", "template:", "  name: tflspec_v1/f_km_fn",
                "  population: ITT", "  param: OS", "  by: TRT01A"),
  # (the samples of series functions, tflspec_v1/R: their reports as
  # test-sample-fns.R and inst/examples/dm-three-forms write them)
  sample_dm_fn = c("kind: table", "template:", "  name: tflspec_v1/sample_dm_fn",
                   "  by: [TRT01A]"),
  sample_dm_rows = c("kind: table", "template:", "  name: tflspec_v1/sample_dm_rows",
                     "  by: [TRT01A]"),
  sample_km_fn = c("kind: figure", "template:", "  name: tflspec_v1/sample_km_fn",
                   "  by: [TRT01A]", "  population: ITT"),
  sample_km_hybrid = c("kind: figure", "template:", "  name: tflspec_v1/sample_km_hybrid",
                       "  by: [TRT01A]", "  population: ITT"),
  sample_shift_fn = c("kind: table", "template:", "  name: tflspec_v1/sample_shift_fn",
                      "  by: [TRT01A]", "  conditions:",
                      "    - {analysis_id: SH_ALT, param: ALT}", "    - {analysis_id: SH_HGB, param: HGB}",
                      "  where: !r PARAMCD %in% c(\"ALT\", \"HGB\") & !ABLFL %in% \"Y\""),
  t_event = c("kind: table", "template:", "  name: tflspec_v1/t_event",
                    "  from: ADAE", "  by: [TRT01A]", "  events:",
                    "    - {id: ANY, label: Any TEAE}",
                    "    - {id: SER, label: Any serious TEAE, where: !r AESER == \"Y\"}"),
  t_hierarchy = c("kind: table", "template:", "  name: tflspec_v1/t_hierarchy",
                        "  from: ADAE",
                        "  by: [TRT01A]", "  hierarchy: [AEBODSYS, AEDECOD]"),
  l_records = c("kind: listing", "template:", "  name: tflspec_v1/l_records",
                      "  from: ADAE",
                      "  columns:", "    - {vars: [USUBJID], label: Subject}",
                      "    - {vars: [AEDECOD], label: Preferred term}"),
  t_pk_conc = c("kind: table", "template:", "  name: tflspec_v1/t_pk_conc",
                "  population: SAF", "  from: ADLB", "  by: [TRT01A]", "  across: AVISIT"),
  t_listing_summary = c("kind: table", "template:", "  name: tflspec_v1/t_listing_summary",
                              "  population: SAF", "  from: ADLB", "  by: [TRT01A]", "  across: PARAMCD"),
  t_shift = c("kind: table", "template:", "  name: tflspec_v1/t_shift",
                    "  by: [TRT01A]"),
  t_by_visit = c("kind: table", "template:", "  name: tflspec_v1/t_by_visit",
                       "  population: SAF", "  from: ADLB", "  param: [ALT]", "  by: [TRT01A]"),
  f_trend = c("kind: figure", "template:", "  name: tflspec_v1/f_trend",
                    "  population: SAF", "  from: ADLB", "  param: ALT", "  by: TRT01A", "  value: CHG"),
  f_box = c("kind: figure", "template:", "  name: tflspec_v1/f_box",
                  "  population: SAF", "  from: ADLB", "  param: ALT", "  by: TRT01A", "  value: AVAL"),
  t_summary = c("kind: table", "template:", "  name: tflspec_v1/t_summary",
                      "  population: SAF", "  by: [TRT01A]", "  continuous: [AGE]", "  categorical: [SEX]")
)

# params a case needs beside the one walked, by `template.param`: (step,
# name, value) each, for it and for the case with it absent
ep_with <- list(
  l_records.by_break = list(list("content", "by", "AESEV")),
  l_records.by_heading = list(list("content", "by", "AESEV")),
  t_pk_conc.blq_label = list(list("data", "blq", tfl_r("ANRIND == \"LOW\""))),
  t_listing_summary.analysis_ids = list(list("analysis", "param_var", "PARCAT1")),
  f_km.legend_inside = list(list("content", "legend_position", "inside")),
  # (an axis title longer than the widths walked)
  f_km.axis_title_width = list(list("content", "x_label", strrep("word ", 30))),
  f_box.axis_title_width = list(list("content", "x_label", strrep("word ", 30))),
  f_trend.axis_title_width = list(list("content", "x_label", strrep("word ", 30))),
  # (a discrete x has a break at each value)
  f_box.x_breaks = list(list("content", "x_type", "continuous")),
  f_trend.x_breaks = list(list("content", "x_type", "continuous")),
  # (the summary table's corner and headings: only with the table, SR0937)
  f_km.summary_position = list(list("content", "summary_stats", list("n", "pvalue"))),
  f_km.summary_labels = list(list("content", "summary_stats", list("n", "pvalue"))),
  # (the comparison's and the summary's params: only with what they change)
  f_km.ref_group = list(list("content", "summary_stats", list("hr"))),
  f_km.strata = list(list("content", "summary_stats", list("hr"))),
  f_km.formats = list(list("content", "summary_stats", list("median", "hr"))),
  # (the Total column's heading: only with the column)
  t_summary.total_label = list(list("analysis", "total", TRUE)),
  t_dm_baseline.total_label = list(list("analysis", "total", TRUE)),
  sample_dm_rows.total_label = list(list("analysis", "total", TRUE)),
  sample_dm_fn.total_label = list(list("analysis", "total", TRUE)),
  t_shift.total_label = list(list("analysis", "total", TRUE)),
  t_event.total_label = list(list("analysis", "total", TRUE)),
  sample_shift_fn.total_label = list(list("analysis", "total", TRUE)),
  t_by_visit.total_label = list(list("analysis", "total", TRUE)),
  # (the risk difference's params: with it on, its two arms given; the
  # worst level's order: with its column)
  t_hierarchy.risk_diff = list(list("analysis", "risk_diff_arms", c("Drug X", "Control"))),
  t_hierarchy.risk_diff_arms = list(list("analysis", "risk_diff", TRUE)),
  t_hierarchy.risk_diff_method = list(list("analysis", "risk_diff", TRUE),
                                            list("analysis", "risk_diff_arms", c("Drug X", "Control"))),
  t_hierarchy.conf_level = list(list("analysis", "risk_diff", TRUE),
                                      list("analysis", "risk_diff_arms", c("Drug X", "Control"))),
  t_hierarchy.risk_diff_cell = list(list("analysis", "risk_diff", TRUE),
                                          list("analysis", "risk_diff_arms", c("Drug X", "Control"))),
  t_hierarchy.risk_diff_header = list(list("analysis", "risk_diff", TRUE),
                                            list("analysis", "risk_diff_arms", c("Drug X", "Control"))),
  t_hierarchy.worst_levels = list(list("analysis", "worst_var", "AESEV"))
)

# A param whose value changes nothing in the code, and why (one a line;
# `template.param`, or `template.param=value` for one value).
ep_allow <- c(
  l_records.formats = "a listing counts nothing: formats is kept as every template has it",
  "f_box.x_angle=\"0\"" = "the default, level",
  "f_trend.x_angle=\"0\"" = "the default, level",
  t_hierarchy.risk_diff_method = "newcombe is the one method: its only value is the default"
)

# Values that stop with a message of their own, as they should
ep_stops <- c(
  "t_hierarchy.from=!unset" = "a row reads the data row rec_sub, whose dataset is the argument from; give from"
)

# Cases a GitHub issue holds (each skipped with its number), by
# `template.param`, or `template.param=!unset` for its !unset only
ep_issues <- character()

# the issue a walk's row is held by, or NA
ep_issue_of <- function(r) {
  k2 <- paste(sub("^.*/", "", r$fn), r$arg, sep = ".")
  k1 <- paste0(k2, "=", ifelse(r$unset, "!unset", r$value))
  unname(ifelse(k1 %in% names(ep_issues), ep_issues[k1], ep_issues[k2]))
}

# the package's templates, `<series>/<template>`
ep_templates <- function() {
  sl <- tfl_series_list()
  sl <- sl[sl$source == "package", , drop = FALSE]
  unlist(lapply(seq_len(nrow(sl)), function(i) {
    f <- sub("[.]yml$", "", list.files(file.path(sl$path[i], "templates"), "[.]yml$"))
    f <- setdiff(f, .style_def_names(sl$name[i]))
    paste0(sl$name[i], "/", f)
  }))
}

# the study with every template's report in it (its id X-<template>)
ep_study <- function(root) {
  d <- as_study(root)
  unlink(list.files(file.path(d, "spec", "outputs"), full.names = TRUE))
  for (nm in names(ep_reports)) {
    txt <- ep_reports[[nm]]
    # (a template with a denominator or a header N's data row: a second
    # data row it may name)
    if (any(tfl_arg_defs(template = paste0("tflspec_v1/", nm))$name %in% c("denominator", "col_header_n_data"))) {
      at <- grep("^data:$", txt)
      txt <- if (length(at)) append(txt, c("  - id: adsl_all", "    from: ADSL"), at) else
        c("data:", "  - id: adsl_all", "    from: ADSL", txt)
    }
    writeLines(c(paste0("id: X-", nm), paste0("label: ", nm), txt),
               file.path(d, "spec", "outputs", paste0("X-", nm, ".yml")))
  }
  invisible(suppressMessages(copy_series_templates(d, paste0("tflspec_v1/", names(ep_reports)))))
  # (the study's efficacy set: its data has ITT, no FAS)
  invisible(suppressMessages(set_series_values(d, "tflspec_v1", list(population_efficacy = "ITT"))))
  d
}

# a param's value in a report's template (its arguments one list, written
# flat under `template:`; `step` is the param's, not where it is written)
ep_put <- function(o, step, name, v) {
  if (is.null(v)) {
    o$template$args[[name]] <- NULL
    if (!length(o$template$args)) o$template$args <- NULL
  } else {
    o$template$args[name] <- list(v)
  }
  o
}

ep_code <- function(st, o) {
  one <- function(expr) tryCatch(expr, error = function(e) paste("ERROR:", conditionMessage(e)))
  r <- one(suppressMessages(tfl_resolve_output(o, st)))
  c(if (inherits(r, "tfl_output")) one(suppressMessages(tfl_content_code(r, study = st))) else r,
    one(suppressMessages(tfl_report_code(o, study = st))),
    # (the ARD program, and the report's own data: a figure's records)
    one(suppressMessages(tfl_ard_code(st, output_id = o$id, save = FALSE))),
    one(suppressMessages(tfl_ard_code(st, output_id = o$id, save = FALSE, part = "data"))))
}

# one template's walk: a row a value (template, arg, value, read, changed,
# error)
ep_walk_tpl <- function(d, tpl, first_only = FALSE) {
  nm <- sub("^.*/", "", tpl)
  id <- paste0("X-", nm)
  f <- file.path(d, "spec", "outputs", paste0(id, ".yml"))
  o0 <- tfl_read_output(f)
  on.exit(tfl_write_output(o0, f), add = TRUE)
  # (the study's other reports aside while this one is walked: the ARD's
  # code reads every report of the folder)
  held <- file.path(d, "held")
  dir.create(held, showWarnings = FALSE)
  others <- setdiff(list.files(dirname(f), "[.]yml$", full.names = TRUE), f)
  file.rename(others, file.path(held, basename(others)))
  on.exit(file.rename(file.path(held, basename(others)), others), add = TRUE)
  st <- tfl_read_study_spec(d)
  defs <- tfl_arg_defs(template = tpl, study_dir = d)
  # (the resolve's and the checks' warnings are not what is walked)
  run <- function(o) suppressWarnings({
    tfl_write_output(o, f)
    back <- tfl_read_output(f)
    list(back = back, code = ep_code(st, back))
  })
  # (the series' values: a param's `!series` default is the value it has)
  sv <- tfl_series_read(sub("/.*$", "", tpl), dir = file.path(d, "spec", "series"))$values
  # (the report as it is makes its code)
  base_err <- grep("^ERROR:", run(o0)$code, value = TRUE)
  rows <- if (length(base_err)) {
    list(data.frame(fn = tpl, arg = "(report)", value = "", read = TRUE, read_as = "",
                    changed = TRUE, layered = FALSE, error = paste(base_err, collapse = " | "),
                    unset = FALSE, stringsAsFactors = FALSE))
  } else list()
  absent_cache <- list()
  for (i in seq_len(nrow(defs))) {
    def <- defs[i, ]
    dflt <- def$default[[1L]]
    if (identical(def$default_kind, "series")) dflt <- sv[[dflt$value]]
    vals <- arg_samples(def, tpl, default = dflt)
    if (first_only) vals <- vals[1L]
    o1 <- o0
    for (w in ep_with[[paste(sub("^.*/", "", tpl), def$name, sep = ".")]]) {
      o1 <- ep_put(o1, w[[1L]], w[[2L]], w[[3L]])
    }
    absent <- ep_put(o1, def$step, def$name, NULL)
    ak <- as_key(absent$template)
    if (is.null(absent_cache[[ak]])) absent_cache[[ak]] <- run(absent)
    a0 <- absent_cache[[ak]]
    for (v in vals) {
      got <- run(ep_put(o1, def$step, def$name, v))
      rb <- got$back$template$args[[def$name]]
      err <- grep("^ERROR:", got$code, value = TRUE)
      rows[[length(rows) + 1L]] <- data.frame(
        fn = tpl, arg = def$name, value = as_key(v),
        read = identical(rb, as_read(v)), read_as = as_key(rb),
        changed = !identical(got$code, a0$code), layered = FALSE,
        error = paste(setdiff(err, grep("^ERROR:", a0$code, value = TRUE)), collapse = " | "),
        unset = inherits(v, "tfl_unset"), stringsAsFactors = FALSE)
    }
  }
  do.call(rbind, rows)
}

# what a walk's rows say is wrong: one line a case
ep_problems <- function(r) {
  if (is.null(r) || !nrow(r)) return(character())
  key <- paste(sub("^.*/", "", r$fn), r$arg, sep = ".")
  allowed <- key %in% names(ep_allow) | paste0(key, "=", r$value) %in% names(ep_allow)
  stop_of <- unname(ep_stops[paste0(key, "=", ifelse(r$unset, "!unset", r$value))])
  said <- !is.na(stop_of) & mapply(function(m, e) grepl(m, e, fixed = TRUE), ifelse(is.na(stop_of), "", stop_of), r$error)
  bad <- !r$read | (nzchar(r$error) & !said) | (!r$changed & !r$unset & !allowed)
  r <- r[bad, , drop = FALSE]
  if (!nrow(r)) return(character())
  sprintf("%s(%s = %s): %s", r$fn, r$arg, substr(r$value, 1L, 80L),
          ifelse(!r$read, paste("read back as", substr(r$read_as, 1L, 80L)),
                 ifelse(nzchar(r$error), substr(r$error, 1L, 200L), "the code does not change")))
}

test_that("every template in the package has a report here", {
  expect_setequal(paste0("tflspec_v1/", names(ep_reports)), ep_templates())
})

test_that("every template param survives the YAML file and reaches the code", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- ep_study(withr_tempdir())
  first_only <- identical(Sys.getenv("CI"), "true")
  for (tpl in ep_templates()) {
    r <- ep_walk_tpl(d, tpl, first_only = first_only)
    p <- ep_problems(r[is.na(ep_issue_of(r)), , drop = FALSE])
    expect(length(p) == 0L, paste(c(paste0(tpl, ":"), p), collapse = "\n  "))
  }
})

test_that("the series' count_cell is the count's cell of every table that counts", {
  d <- ep_study(withr_tempdir())
  tables <- c("t_summary", "t_event", "t_hierarchy", "t_shift")
  cells <- function() {
    st <- tfl_read_study_spec(d)
    os <- tfl_read_outputs(d)
    vapply(tables, function(nm) {
      o <- suppressMessages(tfl_resolve_output(os[[paste0("X-", nm)]], st))
      cards <- Filter(function(i) identical(i$fn, "plan_cells"), o$content)
      paste(unlist(lapply(cards, function(i) as.character(unlist(i$args$categorical)))), collapse = " | ")
    }, "")
  }
  # (a 0 is style_table's `0`, but in the shift table)
  zero <- c("n == 0 ~ '0' | ", "n == 0 ~ '0' | ", "n == 0 ~ '0' | ", "")
  expect_identical(unname(cells()), paste0(zero, "{n} ({p:.1f%})"))
  set_series_values(d, "tflspec_v1", list(count_cell = "{n} [{p:.0f%}]"))
  expect_identical(unname(cells()), paste0(zero, "{n} [{p:.0f%}]"))
})

# the cases an issue holds: they pass once it is fixed (then take them off
# ep_issues and this skip)
for (iss in unique(ep_issues)) {
  local({
    n <- iss
    test_that(paste0("the template cases of ", n, " survive the YAML file"), {
      skip(n)
      d <- ep_study(withr_tempdir())
      tpls <- paste0("tflspec_v1/", unique(sub("[.].*$", "", names(ep_issues)[ep_issues == n])))
      for (tpl in tpls) {
        r <- ep_walk_tpl(d, tpl)
        p <- ep_problems(r[ep_issue_of(r) %in% n, , drop = FALSE])
        expect(length(p) == 0L, paste(c(paste0(tpl, ":"), p), collapse = "\n  "))
      }
    })
  })
}

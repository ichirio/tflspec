# Every function a generated program calls is one the program can find in a
# fresh R session that has not loaded tflspec: defined in the program or in
# the written setup and helper files (the study's setup, figure setup, helpers
# and the series' own R files), exported by a package the program attaches
# with library(), or in base R and the default packages.  tflspec's own
# namespace never counts.  Qualified calls (pkg::fn) need only be exported by
# pkg.  One rule over every bundled template, not one case per function
# (spec: 6-2-7, SR0454, and 6-2-7-1, SR0881).

# each template's report: its kind and the arguments it needs (its other
# params at their defaults); a template added to the series needs a line here
gf_reports <- list(
  demog_baseline = list("table", list(continuous = list("AGE"), categorical = list("SEX"))),
  forest_hr = list("figure", list(subgroup_vars = list("SEX"), by = "TRT01A", conditions = list(
    list(subgroup = "SEX", subgroup_lvl = "F", where = tfl_r("SEX == \"F\""))))),
  km_1 = list("figure", list(by = "TRT01A")),
  km_simple = list("figure", list(by = "TRT01A")),
  sample_dm_fn = list("table", list(by = list("TRT01A"))),
  sample_dm_rows = list("table", list(by = list("TRT01A"))),
  sample_km_fn = list("figure", list(by = list("TRT01A"), population = "ITT")),
  sample_km_hybrid = list("figure", list(by = list("TRT01A"), population = "ITT")),
  sample_shift_fn = list("table", list(by = list("TRT01A"), conditions = list(
    list(analysis_id = "SH_ALT", param = "ALT"), list(analysis_id = "SH_HGB", param = "HGB")),
    where = tfl_r("PARAMCD %in% c(\"ALT\", \"HGB\") & !ABLFL %in% \"Y\""))),
  tflspec_box = list("figure", list(population = "SAF", from = "ADLB", param = "ALT",
                                    by = "TRT01A", value = "AVAL")),
  tflspec_by_visit = list("table", list(population = "SAF", from = "ADLB", param = list("ALT"),
                                        by = list("TRT01A"))),
  tflspec_hierarchy = list("table", list(from = "ADAE", by = list("TRT01A"),
                                         hierarchy = list("AEBODSYS", "AEDECOD"))),
  # (a template's other layouts: `<template>__<what>`; their own code)
  tflspec_hierarchy__risk_diff = list("table", list(
    from = "ADAE", by = list("TRT01A"), hierarchy = list("AEBODSYS", "AEDECOD"),
    risk_diff = TRUE, risk_diff_arms = list("Drug X", "Control"))),
  tflspec_hierarchy__worst = list("table", list(
    from = "ADAE", by = list("TRT01A"), hierarchy = list("AEBODSYS", "AEDECOD"),
    worst_var = "AESEV", worst_levels = list("MILD", "MODERATE", "SEVERE"))),
  tflspec_listing = list("listing", list(from = "ADAE", columns = list(
    list(vars = list("USUBJID"), label = "Subject"),
    list(vars = list("AEDECOD"), label = "Preferred term")))),
  tflspec_shift = list("table", list(by = list("TRT01A"))),
  tflspec_summary = list("table", list(by = list("TRT01A"), continuous = list("AGE"),
                                       categorical = list("SEX"))),
  tflspec_trend = list("figure", list(population = "SAF", from = "ADLB", param = "ALT",
                                      by = "TRT01A", value = "CHG"))
)

# the series' templates, <series>/<name>, the styles left out
gf_templates <- function() {
  dir <- system.file("series", "tflspec_v1", "templates", package = "tflspec")
  f <- sub("[.]yml$", "", list.files(dir, "[.]yml$"))
  setdiff(f, tflspec:::.style_def_names("tflspec_v1"))
}

# the study of the bundled ADaM data, a report of each template in it, and
# the series copied whole (its R files with it)
gf_study <- function(root) {
  d <- file.path(root, "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adae", "adlb", "adtte", "adrs")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)),
                     file.path(d, "adam", paste0(x, ".xpt")))
  }
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "GUARD-1"))
  copy_series_templates(d, series = "tflspec_v1")
  # (the study's efficacy set: its data has ITT, no FAS)
  invisible(suppressMessages(set_series_values(d, "tflspec_v1", list(population_efficacy = "ITT"))))
  dir.create(file.path(d, "spec", "outputs"), showWarnings = FALSE)
  d
}

# every program of the study, by name: the setup files and, for each template,
# its report's ARD, data, content and report code (what a program is made of).
# The figure setup attaches what the figures' code says it needs (its `libs`
# attribute), as a study's caller does for the setup it writes.
gf_programs <- function(d) {
  one <- function(expr) suppressWarnings(suppressMessages(expr))
  out_dir <- file.path(d, "spec", "outputs")
  held <- file.path(d, "held")
  dir.create(held)
  for (nm in names(gf_reports)) {
    id <- paste0("X-", nm)
    o <- tfl_output(id, gf_reports[[nm]][[1L]], label = nm, template = list(
      name = paste0("tflspec_v1/", sub("__.*$", "", nm)), args = gf_reports[[nm]][[2L]]))
    tfl_write_output(o, file.path(held, paste0(id, ".yml")))
  }
  progs <- libs <- list()
  # (a report's ARD code reads every report of the folder: one at a time)
  for (nm in names(gf_reports)) {
    id <- paste0("X-", nm)
    file.copy(file.path(held, paste0(id, ".yml")), out_dir)
    st <- tfl_read_study_spec(d)
    o <- tfl_read_outputs(d)[[id]]
    ro <- one(tfl_resolve_output(o, st))
    if (identical(ro$kind, "figure")) {
      libs[[nm]] <- attr(one(tflspec:::.content_fig_code_out(ro, d)), "libs")
    }
    progs[[nm]] <- c(
      one(tfl_ard_code(st, output_id = id, save = FALSE)),
      unlist(one(tfl_data_code(o, st))),
      one(tfl_content_code(ro, study = st)),
      one(tfl_report_code(o, setup = TRUE, study = st)))
    unlink(file.path(out_dir, paste0(id, ".yml")))
  }
  st <- tfl_read_study_spec(d)
  for (f in c("study_setup", "company_setup", "study_helpers")) {
    progs[[f]] <- one(tfl_setup_program(f, study = st))
  }
  progs[["fig_setup"]] <- one(tfl_setup_program(
    "fig_setup", study = st, fig_libs = setdiff(unique(unlist(libs)), c("ggplot2", "patchwork", "dplyr"))))
  progs
}

# What a program's code defines, attaches and calls: parsed, never run.
# `defs`: every name assigned, and every function argument; `libs`: the
# packages a top-level library() or require() names; `calls`: the functions
# called without a package; `qualified`: the "pkg::fn" ones.
gf_scan <- function(code) {
  ex <- parse(text = paste(code, collapse = "\n"), keep.source = FALSE)
  defs <- libs <- calls <- qualified <- character()
  walk <- function(e, top = TRUE) {
    if (is.pairlist(e)) {
      for (a in as.list(e)) if (!missing(a)) walk(a, top)
      return(invisible())
    }
    if (!is.call(e)) return(invisible())
    h <- e[[1L]]
    if (is.name(h)) {
      f <- as.character(h)
      if (f %in% c("<-", "<<-", "=", "->", "->>") && length(e) == 3L) {
        lhs <- if (f %in% c("->", "->>")) e[[3L]] else e[[2L]]
        while (is.call(lhs) && length(lhs) >= 2L) lhs <- lhs[[2L]]
        defs <<- c(defs, if (is.name(lhs)) as.character(lhs) else if (is.character(lhs)) lhs)
      }
      if (f == "function") {
        defs <<- c(defs, names(e[[2L]]))
        top <- FALSE
      }
      if (f == "assign" && length(e) >= 2L && is.character(e[[2L]])) defs <<- c(defs, e[[2L]])
      if (f == "for" && is.name(e[[2L]])) defs <<- c(defs, as.character(e[[2L]]))
      if (top && f %in% c("library", "require") && length(e) >= 2L) {
        p <- e[[2L]]
        libs <<- c(libs, if (is.name(p)) as.character(p) else if (is.character(p)) p)
      }
      # (`x$name(...)`: name is a field, not a function)
      if (f %in% c("$", "@")) {
        walk(e[[2L]], top)
        return(invisible())
      }
      calls <<- c(calls, f)
      # (a quoted expression is data: bquote(bold(x)) is plotmath, not a call of bold())
      if (f %in% c("quote", "bquote", "expression", "substitute")) return(invisible())
    } else if (is.call(h) && is.name(h[[1L]]) && as.character(h[[1L]]) %in% c("::", ":::") &&
               length(h) == 3L) {
      qualified <<- c(qualified, paste0(as.character(h[[2L]]), "::", as.character(h[[3L]])))
    } else {
      walk(h, top)
    }
    for (a in as.list(e)[-1L]) if (!missing(a)) walk(a, top)
    invisible()
  }
  for (e in ex) walk(e)
  list(defs = unique(defs), libs = unique(libs), calls = unique(calls),
       qualified = unique(qualified))
}

# The functions of `pkg`'s exports, as a package that is attached gives them
gf_exports <- function(pkg) getNamespaceExports(pkg)

# Calls no program part of the study can resolve: "<program>: <fn>", one line
# a call.  `fns` the study's setup and helper files and the series' R files,
# scanned; a program part sees them, the packages its own and the setup's
# library() lines attach, and base R with the default packages.
gf_unresolved <- function(progs, rfiles) {
  setup_names <- c("study_setup", "company_setup", "fig_setup", "study_helpers")
  scans <- lapply(progs, gf_scan)
  rs <- lapply(rfiles, function(f) gf_scan(readLines(f, warn = FALSE)))
  fixed <- c(scans[setup_names], rs)
  defs <- unique(unlist(lapply(fixed, `[[`, "defs")))
  libs <- unique(unlist(lapply(fixed, `[[`, "libs")))
  default <- unique(unlist(lapply(
    c("base", "stats", "utils", "methods", "graphics", "grDevices"),
    function(p) ls(asNamespace(p), all.names = TRUE))))
  out <- character()
  for (nm in names(scans)) {
    s <- scans[[nm]]
    attached <- unique(c(libs, s$libs))
    ex <- unlist(lapply(attached, gf_exports))
    miss <- setdiff(s$calls, c(defs, s$defs, default, ex))
    q <- s$qualified
    bad_q <- q[!vapply(strsplit(q, "::", fixed = TRUE), function(x) {
      requireNamespace(x[[1L]], quietly = TRUE) && x[[2L]] %in% gf_exports(x[[1L]])
    }, NA)]
    out <- c(out, if (length(miss)) paste0(nm, ": ", miss),
             if (length(bad_q)) paste0(nm, " (not exported): ", bad_q))
  }
  out
}

test_that("a generated program calls only functions it defines, attaches or finds in base R", {
  skip_on_cran()
  skip_if_not_installed("haven")
  for (p in c("rtfreporter", "cards", "dplyr", "ggplot2", "patchwork", "ggsurvfit", "survival",
              "ratesci")) {
    skip_if_not_installed(p)
  }
  expect_setequal(unique(sub("__.*$", "", names(gf_reports))), gf_templates())
  d <- gf_study(withr_tempdir())
  progs <- gf_programs(d)
  rdir <- file.path(tflspec:::.study_series_root(d), "tflspec_v1", "R")
  miss <- gf_unresolved(progs, list.files(rdir, "[.]R$", full.names = TRUE))
  expect(length(miss) == 0L, paste(c(
    "a function a generated program calls is in no written setup or helper file,",
    "no attached package and no default package (tflspec's own namespace is not there):",
    paste0("  ", miss)), collapse = "\n"))
})

test_that("the guard is not satisfied by tflspec's own namespace, and reads a call right", {
  progs <- list(
    study_setup = "library(stats)\nhelper_fn <- function(x) x",
    company_setup = "", fig_setup = "", study_helpers = "",
    prog = c("helper_fn(1)", "lst$tfl_output()", "tfl_output('X', 'table')",
             "tflspec::tfl_output('X', 'table')", "tflspec::no_such_fn(1)", "bquote(bold(.(x)))",
             "g <- function(h) h(1)"))
  got <- gf_unresolved(progs, character())
  expect_identical(got, c("prog: tfl_output", "prog (not exported): tflspec::no_such_fn"))
})

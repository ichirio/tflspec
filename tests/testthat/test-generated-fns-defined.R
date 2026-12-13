# Every function a generated program calls is one the program can find in a
# fresh R session that has not loaded tflspec: defined in the program or in
# the setup and helper files THAT PROGRAM SOURCES (its source() calls, and
# theirs in turn: the ARD program sources study_setup.R, which sources
# study_helpers.R, company_setup.R and the series' R files; a figure program
# also sources fig_setup.R), exported by a package it or those files attach
# with library(), or in base R and the default packages.  A file the program
# does not source does not count: a function written only into fig_setup.R
# is not there for an ARD program.  tflspec's own namespace never counts.
# Qualified calls (pkg::fn) need only be exported by pkg.  One rule over
# every bundled template, not one case per function (spec: 6-2-7, SR0454,
# and 6-2-7-1, SR0881).

# each template's report: its kind and the arguments it needs (its other
# params at their defaults); a template added to the series needs a line here.
# A template with optional parts has several entries, "<template>#<suffix>":
# each argument set switches other parts on, so their calls are scanned too.
gf_reports <- list(
  demog_baseline = list("table", list(continuous = list("AGE"), categorical = list("SEX"))),
  forest_hr = list("figure", list(subgroup_vars = list("SEX"), by = "TRT01A", conditions = list(
    list(subgroup = "SEX", subgroup_lvl = "F", where = tfl_r("SEX == \"F\""))))),
  km_1 = list("figure", list(by = "TRT01A")),
  `km_1#options` = list("figure", list(by = "TRT01A", risktable = FALSE, median_line = TRUE,
                                       conf_band = "pointwise")),
  `km_1#risktable_stats` = list("figure", list(by = "TRT01A",
                                               risktable_stats = list("n.risk", "cum.event"))),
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
  `tflspec_hierarchy#options` = list("table", list(
    from = "ADAE", by = list("TRT01A"), hierarchy = list("AEBODSYS", "AEDECOD"),
    any_row = FALSE, total = TRUE, min_pct = 5, count_cell = "n")),
  `tflspec_hierarchy#one_level` = list("table", list(
    from = "ADAE", by = list("TRT01A"), hierarchy = list("AEDECOD"), sort_column = "TRT01A")),
  `tflspec_hierarchy#risk_diff` = list("table", list(
    from = "ADAE", by = list("TRT01A"), hierarchy = list("AEBODSYS", "AEDECOD"),
    risk_diff = TRUE, risk_diff_arms = list("Drug X", "Control"))),
  `tflspec_hierarchy#worst` = list("table", list(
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

# a report's template and its output id ("km_1#options": km_1, "X-km_1-options")
# the reports to run: the risk difference's needs the package ratesci, and only it
gf_names <- function() {
  nm <- names(gf_reports)
  if (requireNamespace("ratesci", quietly = TRUE)) nm else setdiff(nm, "tflspec_hierarchy#risk_diff")
}

gf_template <- function(nm) sub("#.*$", "", nm)
gf_id <- function(nm) paste0("X-", gsub("#", "-", nm, fixed = TRUE))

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

# every program of the study, by name: the setup files and, for each report,
# its report program (data, content and report parts, as the study's program
# writer makes it) and its ARD program when it has analyses.  The programs
# are the writer's own text, so their source() lines are the real ones.  The
# figure setup attaches what the figures' code says it needs (its `libs`
# attribute), as a study's caller does for the setup it writes.
gf_programs <- function(d) {
  one <- function(expr) suppressWarnings(suppressMessages(expr))
  out_dir <- file.path(d, "spec", "outputs")
  held <- file.path(d, "held")
  dir.create(held)
  # (the packages the study's setup attaches)
  att <- c("cards", "dplyr", "rtfreporter")
  for (nm in gf_names()) {
    id <- gf_id(nm)
    o <- tfl_output(id, gf_reports[[nm]][[1L]], label = nm, template = list(
      name = paste0("tflspec_v1/", gf_template(nm)), args = gf_reports[[nm]][[2L]]))
    tfl_write_output(o, file.path(held, paste0(id, ".yml")))
  }
  progs <- libs <- list()
  # (a report's ARD code reads every report of the folder: one at a time)
  for (nm in gf_names()) {
    id <- gf_id(nm)
    file.copy(file.path(held, paste0(id, ".yml")), out_dir)
    st <- tfl_read_study_spec(d)
    o <- tfl_read_outputs(d)[[id]]
    ro <- one(tfl_resolve_output(o, st))
    kind <- gf_reports[[nm]][[1L]]
    if (identical(kind, "figure")) {
      libs[[nm]] <- attr(one(tflspec:::.content_fig_code_out(ro, d)), "libs")
    }
    code <- function(x) if (length(x)) paste(x, collapse = "\n") else NA_character_
    r <- list(id = id, type = kind, program = paste0(id, ".R"), file = paste0(id, ".rtf"),
              output = o, ard_object = "ard",
              steps = list(data = code(unlist(one(tfl_data_code(o, st)))),
                           content = code(one(tfl_content_code(ro, study = st)))))
    progs[[paste("report", id)]] <- one(tfl_report_program(
      r, study = st, shared = list(report_setup = TRUE), attached = att))
    # (a report with no analysis has no ARD program)
    sp <- one(tflspec:::.ard_spec_of_study(st, output_id = id))
    ard <- tryCatch(one(tfl_ard_program(sp$spec, id, dir = d, codelists = sp$codelists,
                                        attached = att)),
                    error = function(e) {
                      if (!grepl("^No analyses for", conditionMessage(e))) stop(e)
                      NULL
                    })
    if (!is.null(ard)) progs[[paste("ARD", id)]] <- ard
    unlink(file.path(out_dir, paste0(id, ".yml")))
  }
  # (the setup of the whole study: every report's ARD section)
  file.copy(list.files(held, full.names = TRUE), out_dir)
  st <- tfl_read_study_spec(d)
  sp <- one(tflspec:::.ard_spec_of_study(st))
  for (f in c("study_setup", "company_setup", "study_helpers")) {
    progs[[f]] <- one(tfl_setup_program(f, study = st, ard = sp$spec, attached = att))
  }
  progs[["fig_setup"]] <- one(tfl_setup_program(
    "fig_setup", study = st, ard = sp$spec, attached = att,
    fig_libs = setdiff(unique(unlist(libs)), c("ggplot2", "patchwork", "dplyr"))))
  progs
}

# What a program's code defines, attaches and calls: parsed, never run.
# `defs`: every name assigned, and every function argument; `libs`: the
# packages a top-level library() or require() names; `calls`: the functions
# called without a package; `qualified`: the "pkg::fn" ones; `sources`: what
# its source() calls read, "file:<path>" for a path written in the call (or in
# a variable or a c(name = path) it reads) and "dir:<path>" for the R files
# of a folder a for loop sources one by one.
gf_scan <- function(code) {
  ex <- parse(text = paste(code, collapse = "\n"), keep.source = FALSE)
  defs <- libs <- calls <- qualified <- sources <- character()
  consts <- loops <- list()
  lits <- function(e) {
    if (is.character(e)) return(e)
    if (is.call(e)) return(unlist(lapply(as.list(e), lits)))
    character()
  }
  src_of <- function(a) {
    if (is.character(a) && length(a) == 1L) return(paste0("file:", a))
    # x[["key"]] of a c(key = path) made above
    if (is.call(a) && identical(a[[1L]], as.name("[[")) && is.name(a[[2L]]) &&
        is.character(a[[3L]])) {
      v <- consts[[as.character(a[[2L]])]][[a[[3L]]]]
      return(if (is.character(v)) paste0("file:", v))
    }
    if (is.name(a)) {
      v <- consts[[as.character(a)]]
      if (is.character(v) && length(v) == 1L) return(paste0("file:", v))
      l <- loops[[as.character(a)]]
      if (length(l)) return(paste0("dir:", paste(l, collapse = "/")))
    }
  }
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
        rhs <- if (f %in% c("->", "->>")) e[[2L]] else e[[3L]]
        if (is.name(lhs)) {
          if (is.character(rhs)) consts[[as.character(lhs)]] <<- rhs
          if (is.call(rhs) && identical(rhs[[1L]], as.name("c")) &&
              all(vapply(as.list(rhs)[-1L], is.character, NA))) {
            consts[[as.character(lhs)]] <<- unlist(as.list(rhs)[-1L])
          }
        }
      }
      if (f == "function") {
        defs <<- c(defs, names(e[[2L]]))
        top <- FALSE
      }
      if (f == "assign" && length(e) >= 2L && is.character(e[[2L]])) defs <<- c(defs, e[[2L]])
      if (f == "for" && is.name(e[[2L]])) {
        defs <<- c(defs, as.character(e[[2L]]))
        # (the folder a loop's files are listed in: its path's words, not
        # the file pattern)
        l <- lits(e[[3L]])
        loops[[as.character(e[[2L]])]] <<- l[!grepl("[[$*]", l)]
      }
      if (f == "source" && length(e) >= 2L) sources <<- c(sources, src_of(e[[2L]]))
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
       qualified = unique(qualified), sources = unique(sources))
}

# The functions of `pkg`'s exports, as a package that is attached gives them
gf_exports <- function(pkg) getNamespaceExports(pkg)

# Calls no program can resolve: "<program> [<file>]: <fn>", one line a call.
# `progs` every program and written setup file by name, `rfiles` the series'
# R files.  A program sees what it defines, what the files it sources define
# (their source() calls followed in turn: a "file:" source is the written
# file of that name, a "dir:" source the series' R files of that folder), the
# packages it and those files attach with library(), and base R with the
# default packages.  The files only others source (company_setup.R,
# study_helpers.R) are checked as part of the program that sources them.
gf_unresolved <- function(progs, rfiles, parts = c("company_setup", "study_helpers")) {
  scans <- lapply(progs, gf_scan)
  rs <- lapply(rfiles, function(f) gf_scan(readLines(f, warn = FALSE)))
  names(rs) <- rfiles
  default <- unique(unlist(lapply(
    c("base", "stats", "utils", "methods", "graphics", "grDevices"),
    function(p) ls(asNamespace(p), all.names = TRUE))))
  # the scans a source() reads
  targets <- function(src) {
    if (startsWith(src, "dir:")) {
      d <- sub("^dir:", "", src)
      return(rs[dirname(rfiles) == d | endsWith(dirname(rfiles), paste0("/", d))])
    }
    key <- sub("[.][Rr]$", "", basename(sub("^file:", "", src)))
    if (key %in% names(scans)) scans[key]
  }
  # the files a program reads, itself first, each once
  reads <- function(nm) {
    seen <- list(scans[[nm]])
    names(seen) <- nm
    todo <- list(scans[[nm]])
    while (length(todo)) {
      x <- todo[[1L]]
      todo <- todo[-1L]
      for (src in x$sources) {
        for (t in names(targets(src))) {
          if (t %in% names(seen)) next
          seen[[t]] <- targets(src)[[t]]
          todo[[length(todo) + 1L]] <- targets(src)[[t]]
        }
      }
    }
    seen
  }
  out <- character()
  for (nm in setdiff(names(scans), parts)) {
    seen <- reads(nm)
    defs <- unique(unlist(lapply(seen, `[[`, "defs")))
    ex <- unlist(lapply(unique(unlist(lapply(seen, `[[`, "libs"))), gf_exports))
    for (i in seq_along(seen)) {
      # (the series' R files define what a template's code calls; their own
      # calls run only where a program calls them, e.g. a figure's theme_tfl()
      # in a figure program: not checked here)
      if (names(seen)[i] %in% rfiles) next
      s <- seen[[i]]
      who <- if (i == 1L) nm else paste0(nm, " [", basename(names(seen)[i]), "]")
      miss <- setdiff(s$calls, c(defs, default, ex))
      q <- s$qualified
      # (ratesci's call is in the helpers; without the package only its report is left out)
      if (!requireNamespace("ratesci", quietly = TRUE)) q <- q[!startsWith(q, "ratesci::")]
      bad_q <- q[!vapply(strsplit(q, "::", fixed = TRUE), function(x) {
        requireNamespace(x[[1L]], quietly = TRUE) && x[[2L]] %in% gf_exports(x[[1L]])
      }, NA)]
      out <- c(out, if (length(miss)) paste0(who, ": ", miss),
               if (length(bad_q)) paste0(who, " (not exported): ", bad_q))
    }
  }
  unique(out)
}

test_that("a generated program calls only functions it defines, attaches or finds in base R", {
  skip_on_cran()
  skip_if_not_installed("haven")
  for (p in c("rtfreporter", "cards", "dplyr", "ggplot2", "patchwork", "ggsurvfit", "survival")) {
    skip_if_not_installed(p)
  }
  expect_setequal(unique(gf_template(names(gf_reports))), gf_templates())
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
    study_setup = "library(stats)\nsource(\"programs/study_helpers.R\")",
    company_setup = "", fig_setup = "", study_helpers = "helper_fn <- function(x) x",
    prog = c("source(\"programs/study_setup.R\")", "helper_fn(1)", "lst$tfl_output()",
             "tfl_output('X', 'table')", "tflspec::tfl_output('X', 'table')",
             "tflspec::no_such_fn(1)", "bquote(bold(.(x)))", "g <- function(h) h(1)"))
  got <- gf_unresolved(progs, character())
  expect_identical(got, c("prog: tfl_output", "prog (not exported): tflspec::no_such_fn"))
})

test_that("a program finds only what the files it sources define (the source chain)", {
  progs <- list(
    study_setup = c(".tfl_free <- c(company = \"programs/company_setup.R\", user = \"u.R\")",
                    "source(.tfl_free[[\"company\"]], local = environment())",
                    "source(\"programs/study_helpers.R\", local = environment())",
                    "for (.f in list.files(file.path(p, \"series\", \"s1\", \"R\"), \"[.]R$\")) {",
                    "  source(.f, local = environment())", "}"),
    company_setup = "company_fn <- function() 1",
    study_helpers = c("helper_fn <- function() company_fn()", "bad_helper <- function() fig_only()"),
    fig_setup = c("source(\"programs/study_setup.R\")", "fig_only <- function() 1"),
    ard = c("source(\"programs/study_setup.R\")", "helper_fn()", "company_fn()", "series_fn()",
            "fig_only()"),
    fig = c("source(\"programs/study_setup.R\")", "source(\"programs/tfl/fig_setup.R\")",
            "helper_fn()", "fig_only()", "series_fn()"))
  rf <- withr::local_tempfile(pattern = "s1")
  dir.create(file.path(rf, "series", "s1", "R"), recursive = TRUE)
  f <- file.path(rf, "series", "s1", "R", "a.R")
  writeLines("series_fn <- function() 1", f)
  got <- gf_unresolved(progs, f)
  # (a series' folder of R files is matched by its path's tail)
  expect_identical(got, c("study_setup [study_helpers]: fig_only", "ard: fig_only",
                          "ard [study_helpers]: fig_only"))
})

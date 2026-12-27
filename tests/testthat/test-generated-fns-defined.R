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
  t_dm_baseline = list("table", list(continuous = list("AGE"), categorical = list("SEX"))),
  t_ae_sev_soc_pt = list("table", list()),
  t_disposition = list("table", list(population = "SAF")),
  t_ae_overview = list("table", list()),
  t_ae_soc_pt = list("table", list()),
  t_ae_ser_soc_pt = list("table", list()),
  t_lab_by_visit = list("table", list(param = list("ALT"))),
  t_ae_related_soc_pt = list("table", list()),
  t_ae_disc_soc_pt = list("table", list()),
  t_vs_by_visit = list("table", list(param = list("DIABP"))),
  t_lab_shift = list("table", list(param = list("ALT"), where = tfl_r("AVISIT == \"WORST POST-BASELINE\""))),
  t_lab_shift_grade = list("table", list(param = list("ALT"), direction = "high")),
  f_forest_hr = list("figure", list(param = "OS", ref_group = "Control", subgroup_vars = list("SEX"), by = "TRT01A", conditions = list(
    list(subgroup = "SEX", subgroup_lvl = "F", where = tfl_r("SEX == \"F\""))))),
  f_km = list("figure", list(population = "ITT", param = "OS", by = "TRT01A")),
  `f_km#options` = list("figure", list(population = "ITT", param = "OS", by = "TRT01A", risktable = FALSE, median_line = TRUE,
                                       conf_band = "pointwise")),
  `f_km#summary` = list("figure", list(population = "ITT", param = "OS", by = "TRT01A", ref_group = "Control",
                                         summary_stats = list("n", "events", "median_ci",
                                                              "hr_ci", "pvalue"))),
  `f_km#risktable_stats` = list("figure", list(population = "ITT", param = "OS", by = "TRT01A",
                                               risktable_stats = list("n.risk", "cum.event"))),
  f_km_fn = list("figure", list(population = "ITT", param = "OS", by = "TRT01A")),
  sample_dm_fn = list("table", list(by = list("TRT01A"))),
  sample_dm_rows = list("table", list(by = list("TRT01A"))),
  sample_km_fn = list("figure", list(by = list("TRT01A"), population = "ITT")),
  sample_km_hybrid = list("figure", list(by = list("TRT01A"), population = "ITT")),
  sample_shift_fn = list("table", list(by = list("TRT01A"), conditions = list(
    list(analysis_id = "SH_ALT", param = "ALT"), list(analysis_id = "SH_HGB", param = "HGB")),
    where = tfl_r("PARAMCD %in% c(\"ALT\", \"HGB\") & !ABLFL %in% \"Y\""))),
  f_box = list("figure", list(population = "SAF", from = "ADLB", param = "ALT",
                                    by = "TRT01A", value = "AVAL")),
  t_by_visit = list("table", list(population = "SAF", from = "ADLB", param = list("ALT"),
                                        by = list("TRT01A"))),
  t_event = list("table", list(by = list("TRT01A"), events = list(
    list(id = "ANY", label = "Any TEAE")), from = "ADAE")),
  `t_event#event_count` = list("table", list(by = list("TRT01A"), events = list(
    list(id = "ANY", label = "Any TEAE"), list(id = "SUBJ", label = "Subjects", data = "adsl_sub")),
    from = "ADAE", event_count = TRUE, total = TRUE)),
  t_hierarchy = list("table", list(from = "ADAE", by = list("TRT01A"),
                                         hierarchy = list("AEBODSYS", "AEDECOD"))),
  `t_hierarchy#options` = list("table", list(
    from = "ADAE", by = list("TRT01A"), hierarchy = list("AEBODSYS", "AEDECOD"),
    any_row = FALSE, total = TRUE, min_pct = 5, count_cell = "n")),
  `t_hierarchy#one_level` = list("table", list(
    from = "ADAE", by = list("TRT01A"), hierarchy = list("AEDECOD"), sort_column = "TRT01A")),
  `t_hierarchy#risk_diff` = list("table", list(
    from = "ADAE", by = list("TRT01A"), hierarchy = list("AEBODSYS", "AEDECOD"),
    ref_group = "Control", compare = list("Drug X"))),
  `t_hierarchy#worst` = list("table", list(
    from = "ADAE", by = list("TRT01A"), hierarchy = list("AEBODSYS", "AEDECOD"),
    worst_var = "AESEV", worst_levels = list("MILD", "MODERATE", "SEVERE"))),
  l_records = list("listing", list(from = "ADAE", columns = list(
    list(vars = list("USUBJID"), label = "Subject"),
    list(vars = list("AEDECOD"), label = "Preferred term")))),
  t_listing_summary = list("table", list(population = "SAF", from = "ADLB",
    by = list("TRT01A"), param_var = "PARAMCD", across = "AVISIT")),
  t_pk_conc = list("table", list(population = "SAF", from = "ADLB",
    by = list("TRT01A"), across = "AVISIT")),
  t_response = list("table", list(population = "ITT", param = "BOR", by = list("TRT01A"))),
  `t_response#compare` = list("table", list(population = "ITT", param = "BOR", by = list("TRT01A"), ref_group = "Control",
                                            stats = list("rate", "diff", "odds_ratio", "pvalue"), test = "cmh",
                                            strata = list("STRATA1"))),
  t_shift = list("table", list(by = list("TRT01A"))),
  t_survival = list("table", list(population = "ITT", param = "PFS", by = "TRT01A", ref_group = "Control",
                                        stats = list("events", "median", "quartiles", "rate", "hr", "pvalue"),
                                        times = list(6, 12))),
  t_summary = list("table", list(population = "SAF", by = list("TRT01A"), continuous = list("AGE"),
                                       categorical = list("SEX"))),
  f_scatter_ref = list("figure", list(from = "ADLB", by = "TRT01A", x = "BASE", y = "AVAL",
                                      where = tfl_r("PARAMCD == \"ALT\" & AVISIT == \"CYCLE 2 DAY 1\""))),
  f_trend = list("figure", list(population = "SAF", from = "ADLB", param = "ALT",
                                      by = "TRT01A", value = "CHG")),
  f_rate_plot = list("figure", list(population = "SAF", from = "ADAE", by = "TRT01A", row_var = "AEDECOD",
                                          ref_group = "Control"))
)

# a report's template and its output id ("f_km#options": f_km, "X-f_km-options")
# the reports to run: the ones with a risk difference need the package ratesci, and only they
gf_names <- function() {
  nm <- names(gf_reports)
  if (requireNamespace("ratesci", quietly = TRUE)) nm else setdiff(nm, c("t_hierarchy#risk_diff", "t_response#compare", "f_rate_plot"))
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
  for (x in c("adsl", "adae", "adlb", "adtte", "adrs", "advs")) {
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

# the programs of each report, one group a report: its report program, its ARD
# program when it has analyses, and the setup files as that report's study
# writes them (study_setup.R, company_setup.R, study_helpers.R and, for a
# figure, fig_setup.R).  The programs are the writer's own text, so their
# source() lines are the real ones.  Each group is checked on its own, so the
# packages a setup attaches are the ones that report needs (the figure setup
# attaches what the figure's code says it needs: its `libs` attribute, as a
# study's caller does for the setup it writes).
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
  groups <- list()
  # (a report's ARD code reads every report of the folder: one at a time)
  for (nm in gf_names()) {
    id <- gf_id(nm)
    file.copy(file.path(held, paste0(id, ".yml")), out_dir)
    st <- tfl_read_study_spec(d)
    o <- tfl_read_outputs(d)[[id]]
    ro <- one(tfl_resolve_output(o, st))
    kind <- gf_reports[[nm]][[1L]]
    libs <- NULL
    if (identical(kind, "figure")) {
      libs <- attr(one(tflspec:::.content_fig_code_out(ro, d)), "libs")
    }
    code <- function(x) if (length(x)) paste(x, collapse = "\n") else NA_character_
    r <- list(id = id, type = kind, program = paste0(id, ".R"), file = paste0(id, ".rtf"),
              output = o, ard_object = "ard",
              steps = list(data = code(unlist(one(tfl_data_code(o, st)))),
                           content = code(one(tfl_content_code(ro, study = st)))))
    progs <- list()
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
    for (f in c("study_setup", "company_setup", "study_helpers")) {
      progs[[f]] <- one(tfl_setup_program(f, study = st, ard = sp$spec, attached = att))
    }
    if (identical(kind, "figure")) {
      progs[["fig_setup"]] <- one(tfl_setup_program(
        "fig_setup", study = st, ard = sp$spec, attached = att,
        fig_libs = setdiff(unique(unlist(libs)), c("ggplot2", "patchwork", "dplyr"))))
    }
    groups[[id]] <- progs
    unlink(file.path(out_dir, paste0(id, ".yml")))
  }
  groups
}

# What a program's code defines, attaches and calls: parsed, never run.
# `tops`: the names assigned at the top level (a top-level function too), the
# only names every file of a chain can see; the other names assigned, and the
# function arguments, are local: they resolve only inside their own function
# (`scopes`: scope 1 is the top level, each function or local() a scope of
# its own, `defs` what it defines, `parent` the scope around it); `libs`: the
# packages a top-level library() or require() names; `calls`: each function
# called without a package, with the scope it is called in and, for a call in
# a top-level function's body, that function's name (`owner`; NA for code that
# runs when the file is sourced); `qualified`: the "pkg::fn" ones, with their
# owner; `sources`: what its source() calls read, "file:<path>" for a path
# written in the call (or in a variable or a c(name = path) it reads) and
# "dir:<path>" for the R files of a folder a for loop sources one by one;
# `unresolved`: the source() arguments that name neither.
gf_scan <- function(code) {
  ex <- parse(text = paste(code, collapse = "\n"), keep.source = FALSE)
  tops <- libs <- sources <- unresolved <- character()
  parent <- 0L
  sdefs <- list(character())
  cname <- cscope <- cowner <- qname <- qowner <- NULL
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
  def <- function(nm, scope) {
    if (scope == 1L) tops <<- c(tops, nm) else sdefs[[scope]] <<- c(sdefs[[scope]], nm)
  }
  new_scope <- function(scope, defs = character()) {
    parent <<- c(parent, scope)
    sdefs[[length(parent)]] <<- as.character(defs)
    length(parent)
  }
  walk <- function(e, scope = 1L, owner = NA_character_) {
    if (is.pairlist(e)) {
      for (a in as.list(e)) if (!missing(a)) walk(a, scope, owner)
      return(invisible())
    }
    if (!is.call(e)) return(invisible())
    h <- e[[1L]]
    if (is.name(h)) {
      f <- as.character(h)
      if (f %in% c("<-", "<<-", "=", "->", "->>") && length(e) == 3L) {
        back <- f %in% c("->", "->>")
        lhs <- if (back) e[[3L]] else e[[2L]]
        while (is.call(lhs) && length(lhs) >= 2L) lhs <- lhs[[2L]]
        nm <- if (is.name(lhs)) as.character(lhs) else if (is.character(lhs)) lhs
        # (`<<-` assigns in the scope around the function it is in)
        if (length(nm)) def(nm, if (f %in% c("<<-", "->>")) max(1L, parent[scope]) else scope)
        rhs <- if (back) e[[2L]] else e[[3L]]
        if (is.name(lhs)) {
          if (is.character(rhs)) consts[[as.character(lhs)]] <<- rhs
          if (is.call(rhs) && identical(rhs[[1L]], as.name("c")) &&
              all(vapply(as.list(rhs)[-1L], is.character, NA))) {
            consts[[as.character(lhs)]] <<- unlist(as.list(rhs)[-1L])
          }
        }
        if (scope == 1L && length(nm) && is.call(rhs) && identical(rhs[[1L]], as.name("function"))) {
          owner <- nm
        }
      }
      if (f == "function") {
        s <- new_scope(scope, names(e[[2L]]))
        walk(e[[2L]], s, owner)
        walk(e[[3L]], s, owner)
        return(invisible())
      }
      if (f == "local" && length(e) >= 2L) {
        cname <<- c(cname, f)
        cscope <<- c(cscope, scope)
        cowner <<- c(cowner, owner)
        walk(e[[2L]], new_scope(scope), owner)
        return(invisible())
      }
      if (f == "assign" && length(e) >= 2L && is.character(e[[2L]])) {
        def(e[[2L]], if ("envir" %in% names(e)) 1L else scope)
      }
      if (f == "for" && is.name(e[[2L]])) {
        def(as.character(e[[2L]]), scope)
        # (the folder a loop's files are listed in: its path's words, not
        # the file pattern)
        l <- lits(e[[3L]])
        loops[[as.character(e[[2L]])]] <<- l[!grepl("[[$*]", l)]
      }
      if (f == "source" && length(e) >= 2L) {
        src <- src_of(e[[2L]])
        if (length(src)) {
          sources <<- c(sources, src)
        } else {
          unresolved <<- c(unresolved, paste(deparse(e[[2L]]), collapse = ""))
        }
      }
      if (scope == 1L && f %in% c("library", "require") && length(e) >= 2L) {
        p <- e[[2L]]
        libs <<- c(libs, if (is.name(p)) as.character(p) else if (is.character(p)) p)
      }
      # (`x$name(...)`: name is a field, not a function)
      if (f %in% c("$", "@")) {
        walk(e[[2L]], scope, owner)
        return(invisible())
      }
      cname <<- c(cname, f)
      cscope <<- c(cscope, scope)
      cowner <<- c(cowner, owner)
      # (a quoted expression is data: bquote(bold(x)) is plotmath, not a call of bold())
      if (f %in% c("quote", "bquote", "expression", "substitute")) return(invisible())
    } else if (is.call(h) && is.name(h[[1L]]) && as.character(h[[1L]]) %in% c("::", ":::") &&
               length(h) == 3L) {
      qname <<- c(qname, paste0(as.character(h[[2L]]), "::", as.character(h[[3L]])))
      qowner <<- c(qowner, owner)
    } else {
      walk(h, scope, owner)
    }
    for (a in as.list(e)[-1L]) if (!missing(a)) walk(a, scope, owner)
    invisible()
  }
  for (e in ex) walk(e)
  list(tops = unique(tops), libs = unique(libs), parent = parent, sdefs = sdefs,
       calls = data.frame(name = as.character(cname), scope = as.integer(cscope),
                          owner = as.character(cowner), stringsAsFactors = FALSE),
       qualified = data.frame(name = as.character(qname), owner = as.character(qowner),
                              stringsAsFactors = FALSE),
       sources = unique(sources), unresolved = unique(unresolved))
}

# The functions of `pkg`'s exports, as a package that is attached gives them
gf_exports <- function(pkg) getNamespaceExports(pkg)

# the calls of a scan no local definition answers: a name called in a function
# that defines it (an argument, a variable or a function made there) or in a
# function around it is found there, not in the chain
gf_free <- function(s) {
  cl <- s$calls
  keep <- vapply(seq_len(nrow(cl)), function(k) {
    sc <- cl$scope[k]
    while (sc > 1L) {
      if (cl$name[k] %in% s$sdefs[[sc]]) return(FALSE)
      sc <- s$parent[sc]
    }
    TRUE
  }, NA)
  cl[keep, , drop = FALSE]
}

# the source() reads that need no written file: a file the study's user keeps,
# or a path the study's own run sets; each with its reason
gf_free_sources <- c(
  "file:study_user.R" = "the study's own file, in the user's hands, written only as a stub",
  "file:run_paths.R" = "written by the runner of the study, not by a program of it")

# Calls no program can resolve: "<program> [<file>]: <fn>", one line a call;
# and a source() that reads nothing the guard can follow.  `progs` every
# program and written setup file by name, `rfiles` the series' R files.  A
# program sees what it defines at the top level, what the files it sources
# define at the top level (their source() calls followed in turn: a "file:"
# source is the written file of that name, a "dir:" source the series' R
# files of that folder), the packages it and those files attach with
# library(), and the exports of base R and the default packages.  A name
# assigned inside a function, or an argument, is found only in that function.
# The files only others source (company_setup.R, study_helpers.R) are checked
# as part of the program that sources them.  A series R file's function runs
# where it is called: its body is checked in each program whose files call it
# (and, through it, the functions it calls), against that program's chain.
gf_unresolved <- function(progs, rfiles, parts = c("company_setup", "study_helpers"),
                          free_sources = names(gf_free_sources)) {
  scans <- lapply(progs, gf_scan)
  rs <- lapply(rfiles, function(f) gf_scan(readLines(f, warn = FALSE)))
  names(rs) <- rfiles
  default <- unique(c(
    ls(baseenv(), all.names = TRUE),
    unlist(lapply(c("stats", "utils", "methods", "graphics", "grDevices"), gf_exports))))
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
        tg <- targets(src)
        for (t in names(tg)) {
          if (t %in% names(seen)) next
          seen[[t]] <- tg[[t]]
          todo[[length(todo) + 1L]] <- tg[[t]]
        }
      }
    }
    seen
  }
  out <- character()
  for (nm in setdiff(names(scans), parts)) {
    seen <- reads(nm)
    isr <- names(seen) %in% rfiles
    defs <- unique(unlist(lapply(seen, `[[`, "tops")))
    ex <- unlist(lapply(unique(unlist(lapply(seen, `[[`, "libs"))), gf_exports))
    known <- c(defs, default, ex)
    free <- lapply(seen, gf_free)
    # (the series' functions that run in this program: those its own files
    # call, and those they call in turn; the code a series file runs when it
    # is sourced always runs)
    queue <- unique(unlist(lapply(free[!isr], `[[`, "name")))
    for (f in free[isr]) queue <- c(queue, f$name[is.na(f$owner)])
    reach <- character()
    repeat {
      new <- character()
      for (f in free[isr]) new <- c(new, setdiff(f$owner[f$owner %in% queue], reach))
      new <- unique(new)
      if (!length(new)) break
      reach <- c(reach, new)
      for (f in free[isr]) queue <- c(queue, f$name[f$owner %in% new])
    }
    for (i in seq_along(seen)) {
      s <- seen[[i]]
      who <- if (i == 1L) nm else paste0(nm, " [", basename(names(seen)[i]), "]")
      cl <- free[[i]]
      q <- s$qualified
      if (isr[i]) {
        cl <- cl[is.na(cl$owner) | cl$owner %in% reach, , drop = FALSE]
        q <- q[is.na(q$owner) | q$owner %in% reach, , drop = FALSE]
      }
      miss <- setdiff(cl$name, known)
      q <- unique(q$name)
      # (ratesci's call is in the helpers; without the package only its reports are left out)
      if (!requireNamespace("ratesci", quietly = TRUE)) q <- q[!startsWith(q, "ratesci::")]
      bad_q <- q[!vapply(strsplit(q, "::", fixed = TRUE), function(x) {
        requireNamespace(x[[1L]], quietly = TRUE) && x[[2L]] %in% gf_exports(x[[1L]])
      }, NA)]
      # (a source() of a file the guard cannot read is code it does not check)
      lost <- c(s$unresolved,
                Filter(function(src) !length(targets(src)), s$sources))
      lost <- lost[!(sub("^(file:)?.*?([^/]*)$", "\\1\\2", lost, perl = TRUE) %in% free_sources)]
      out <- c(out, if (length(miss)) paste0(who, ": ", miss),
               if (length(bad_q)) paste0(who, " (not exported): ", bad_q),
               if (length(lost)) paste0(who, ": ", lost))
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
  groups <- gf_programs(d)
  rdir <- file.path(tflspec:::.study_series_root(d), "tflspec_v1", "R")
  rfiles <- list.files(rdir, "[.]R$", full.names = TRUE)
  miss <- unlist(lapply(names(groups), function(g) {
    got <- gf_unresolved(groups[[g]], rfiles)
    if (length(got)) paste0("[", g, "] ", got)
  }))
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
  got <- gf_unresolved(progs, f, free_sources = "file:u.R")
  # (a series' folder of R files is matched by its path's tail)
  expect_identical(got, c("study_setup [study_helpers]: fig_only", "ard: fig_only",
                          "ard [study_helpers]: fig_only"))
})

test_that("local names and arguments do not count as definitions of the chain", {
  progs <- list(
    study_setup = c("make <- function(nest) { one <- function() 1; nest(one()) }",
                    "other <- function() { given <- 1; given }"),
    company_setup = "", study_helpers = "",
    prog = c("source(\"programs/study_setup.R\")", "nest(1)", "one()", "given()", "make(2)"))
  got <- gf_unresolved(progs, character())
  expect_identical(got, c("prog: nest", "prog: one", "prog: given"))
})

test_that("a series function's body is checked in each program that calls it", {
  rf <- withr::local_tempfile(pattern = "s1")
  dir.create(file.path(rf, "series", "s1", "R"), recursive = TRUE)
  f <- file.path(rf, "series", "s1", "R", "a.R")
  writeLines(c("uses_help <- function() help_fn()", "uses_fig <- function() fig_fn()",
               "never_called <- function() nowhere()"), f)
  progs <- list(
    study_setup = c("source(\"programs/study_helpers.R\")",
                    "for (.f in list.files(file.path(p, \"series\", \"s1\", \"R\"), \"[.]R$\")) {",
                    "  source(.f, local = environment())", "}"),
    company_setup = "", study_helpers = "help_fn <- function() 1",
    fig_setup = c("source(\"programs/study_setup.R\")", "fig_fn <- function() 1"),
    ard = c("source(\"programs/study_setup.R\")", "uses_help()", "uses_fig()"),
    fig = c("source(\"programs/study_setup.R\")", "source(\"programs/tfl/fig_setup.R\")",
            "uses_fig()"))
  got <- gf_unresolved(progs, f)
  expect_identical(got, "ard [a.R]: fig_fn")
})

test_that("a source() the guard cannot follow is a failure unless listed", {
  progs <- list(
    study_setup = c("source(\"programs/missing.R\")", "source(file.path(a, \"x.R\"))",
                    "source(\"programs/listed.R\")"),
    company_setup = "", study_helpers = "", prog = "source(\"programs/study_setup.R\")")
  got <- gf_unresolved(progs, character(), free_sources = "file:listed.R")
  expect_identical(got, c("study_setup: file.path(a, \"x.R\")",
                          "study_setup: file:programs/missing.R",
                          "prog [study_setup]: file.path(a, \"x.R\")",
                          "prog [study_setup]: file:programs/missing.R"))
})

test_that("SR1265 SR1266 the sample templates' own functions read with no typo or own-function warning", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- gf_study(withr::local_tempdir("gfsample"))
  nms <- c("sample_dm_fn", "sample_dm_rows", "sample_shift_fn")
  for (nm in nms) {
    o <- tfl_output(gf_id(nm), gf_reports[[nm]][[1L]], label = nm, template = list(
      name = paste0("tflspec_v1/", nm), args = gf_reports[[nm]][[2L]]))
    tfl_write_output(o, file.path(d, "spec", "outputs", paste0(gf_id(nm), ".yml")))
  }
  st <- tfl_read_study_spec(d)
  w <- character()
  withCallingHandlers({
    for (nm in nms) {
      tflspec:::.ard_spec_of_study(st, output_id = gf_id(nm))
      tfl_ard_code(st, output_id = gf_id(nm), save = FALSE)
    }
  }, warning = function(x) {
    w <<- c(w, conditionMessage(x))
    invokeRestart("muffleWarning")
  }, message = function(m) invokeRestart("muffleMessage"))
  expect_false(any(grepl("a typo\\?|own function", w)))
  # (the series defines them: no "defined nowhere" row in the check)
  p <- suppressWarnings(tfl_check_spec(d, adam = FALSE))
  expect_false(any(grepl("no function of this name is defined", p$message, fixed = TRUE)))
})

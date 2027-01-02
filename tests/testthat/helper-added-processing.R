# A report that adds processing, the most ordinary use of the package: a data
# row, a condition, a step, an analysis, a content card, a layer, own R, on
# templates of each level.  One case a row of inst/validation/added-processing/cases.yml:
# the report, and its numbers by plain R.  Each case is made twice, by the report's
# programs (run by an R of their own) and by the direct run (tfl_build_ard(),
# tfl_run_output()): both have the numbers of plain R, and both print the same.
# The tests: test-added-processing-1.R (level 1), -2.R (levels 2 and 3).
# Fictional data only (tflspec's sample data, ten treated subjects outside the set).

# the cases: the checkout's when in the source tree, else the installed package's
ap_file <- function() {
  f <- test_path("..", "..", "inst", "validation", "added-processing", "cases.yml")
  if (file.exists(f)) f else system.file("validation", "added-processing", "cases.yml", package = "tflspec", mustWork = TRUE)
}
ap_cases <- function() {
  x <- yaml::read_yaml(ap_file())$cases
  stats::setNames(x, vapply(x, `[[`, "", "id"))
}
ap_kind <- function(id) c(T = "table", L = "listing", F = "figure")[[substr(id, 1L, 1L)]]

# the study: every case a report of it; ten treated subjects outside the safety set
ap_study <- function(cases, env = parent.frame()) {
  d <- file.path(withr::local_tempdir(.local_envir = env), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  adam <- lapply(stats::setNames(nm = c("adsl", "adae", "adtte", "advs")), function(x) .ai_chr(getExportedValue("tflspec", x)))
  adam$adsl$SAFFL[which(adam$adsl$SAFFL == "Y")[seq(1L, by = 9L, length.out = 10L)]] <- "N"
  # (the few vital signs the cases read: each run reads the data anew)
  adam$advs <- adam$advs[adam$advs$PARAMCD %in% "SYSBP" & adam$advs$AVISITN <= 6, ]
  for (x in names(adam)) haven::write_xpt(adam[[x]], file.path(d, "adam", paste0(x, ".xpt")))
  .test_study_init(d, adam = "adam", study_id = "ADD-1")
  copy_series_templates(d, series = "tflspec_v1")
  for (x in cases) {
    writeLines(c(paste("id:", x$id), paste("kind:", ap_kind(x$id)), paste("label:", x$id), x$report),
               file.path(d, "spec", "outputs", paste0(x$id, ".yml")))
  }
  adam$saf <- adam$adsl[adam$adsl$SAFFL == "Y", ]
  list(dir = d, adam = adam)
}

# the study's programs written, and run in one R of their own beside this one,
# from the study folder: what stopped at the writing, said (ap_collect() waits
# for the run and takes its results)
ap_programs <- function(d, cases) {
  st <- tfl_read_study_spec(d)
  # (the ARD definition as the planner has it: the sheets, as they are)
  ard <- tfl_sheets_from_yaml(d, templates = "expand")$ard
  # (the figures named, as the planner names them: a model only the figure reads is not in its ARD program)
  ard$figures <- names(cases)[vapply(names(cases), ap_kind, "") == "figure"]
  for (f in c("programs/tfl", "programs/ard", "output/tfl", "output/ard/report")) {
    dir.create(file.path(d, f), recursive = TRUE, showWarnings = FALSE)
  }
  put <- function(f, code) writeLines(enc2utf8(unlist(code)), file.path(d, "programs", f), useBytes = TRUE)
  # (one report's part of it: a definition that does not hold is its own report's)
  of <- function(id) lapply(ard, function(s) if (is.data.frame(s) && "output_id" %in% names(s)) s[is.na(s$output_id) | s$output_id %in% id, , drop = FALSE] else s)
  holds <- Filter(function(id) !is.null(tryCatch(tfl_ard_spec(of(id)), error = function(e) NULL)), names(cases))
  std <- list(ard_statistics = tfl_ard_statistics(), ard_methods = tfl_ard_methods())
  put("study_setup.R", tfl_setup_program("study_setup", meta = list(study_id = "ADD-1"), study = st, ard = tfl_ard_spec(of(holds)),
                                          standards = std))
  put("company_setup.R", tfl_setup_program("company_setup", meta = list(study_id = "ADD-1")))
  put("study_helpers.R", tfl_helpers_code())
  put("tfl/fig_setup.R", tfl_setup_program("fig_setup", meta = list(study_id = "ADD-1"), study = st,
                                              standards = std, fig_libs = "ggsurvfit"))
  outs <- tfl_read_outputs(d)
  not <- list()
  for (id in names(cases)) {
    not[[id]] <- tryCatch({
      kind <- ap_kind(id)
      # (a model item makes no ARD: f_km's curves)
      an <- any(.items_make_ard(ard$analyses[ard$analyses$output_id %in% id, , drop = FALSE]))
      spec <- structure(of(id), class = "tfl_ard_spec")
      if (an) put(file.path("ard", paste0(id, ".R")), tfl_ard_program(spec, id, dir = d))
      o <- outs[[id]]
      ad <- ard$analysis_data[ard$analysis_data$output_id %in% id, , drop = FALSE]
      own <- if (inherits(o$content, "tfl_r")) as.character(o$content) else NA_character_
      r <- list(id = id, type = kind, program = paste0(id, ".R"), file = paste0(id, ".rtf"), output = o, spec_output = o,
                template_listing = identical(kind, "listing"),
                steps = list(data = NA_character_, content = own),
                datasets = if (!is.na(own)) unique(ad$from),
                adata = list(ids = ad$data_id, reads = unique(ad$from)), design = list(figure = TRUE),
                ard_source = list(kind = if (an) "own" else "none", id = id), size = list(width_in = 7, height_in = 4))
      if (!identical(kind, "figure")) r$adata <- r$design <- NULL
      put(file.path("tfl", paste0(id, ".R")), tfl_report_program(r, study = st, shared = list(ard = spec, ard_spec = tfl_ard_spec(of(id)))))
      NULL
    }, error = function(e) paste("the program is not written:", conditionMessage(e)))
  }
  todo <- setdiff(names(cases), names(not))
  writeLines(c(
    sprintf("ids <- c(%s)", paste0("\"", todo, "\"", collapse = ", ")),
    paste(c("legend_of <-", deparse(ap_legend)), collapse = "\n"),
    # (the plot as the program places it, kept: an rtfplot has its picture only)
    "rtfplot <- function(p, ...) { drawn <<- p; rtfreporter::rtfplot(p, ...) }",
    # (each program as in an R of its own: no package or function of the one before)
    "first <- search()",
    "alone <- function() {",
    "  for (x in setdiff(search(), first)) detach(x, character.only = TRUE)",
    "  rm(list = setdiff(ls(globalenv(), all.names = TRUE), keep), envir = globalenv())",
    "}",
    "drawn <- e <- f <- id <- r <- keep <- NULL",
    "keep <- ls(globalenv(), all.names = TRUE)",
    "for (id in ids) {",
    "  drawn <- NULL",
    "  e <- new.env(parent = globalenv())",
    "  r <- tryCatch({",
    "    for (f in file.path('programs', c('ard', 'tfl'), paste0(id, '.R'))) if (file.exists(f)) {",
    "      alone()",
    "      suppressMessages(suppressWarnings(sys.source(f, e)))",
    "    }",
    "    list(content = drawn, legend = legend_of(drawn))",
    "  }, error = function(err) list(error = conditionMessage(err)))",
    "  saveRDS(r, paste0(id, '.rds'))",
    "}",
    "writeLines('done', 'run.done')"), file.path(d, "run.R"))
  withr::local_envvar(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
  withr::local_dir(d)
  system2(file.path(R.home("bin"), "Rscript"), "run.R", stdout = "run.out", stderr = "run.err", wait = FALSE)
  not
}
# the results of the programs' run: each report's ARD, the plot it placed, its RTF's rows
ap_collect <- function(d, cases, not, wait = 600) {
  withr::local_dir(d)
  end <- Sys.time() + wait
  while (!file.exists("run.done") && Sys.time() < end) Sys.sleep(0.5)
  lapply(stats::setNames(nm = names(cases)), function(id) {
    if (!is.null(not[[id]])) return(list(error = not[[id]]))
    f <- paste0(id, ".rds")
    r <- if (file.exists(f)) readRDS(f) else list(error = paste(utils::tail(readLines("run.err", warn = FALSE), 5L), collapse = "\n"))
    # (the report's own ARD file: the program takes the heads' N out of its `ard`)
    if (file.exists(a <- file.path("output", "ard", "report", f))) r$ard <- readRDS(a)
    r$rows <- ap_rows(file.path("output", "tfl", paste0(id, ".rtf")))
    r
  })
}

# the direct run: the same report made here by tfl_run_output(), without a program;
# the ARD and the content it makes on its way, kept.  In a study of this report alone
# (`d`, a copy with no report): each run reads all the reports a study has
ap_direct <- function(d, file) {
  file.copy(file, file.path(d, "spec", "outputs"))
  on.exit(unlink(file.path(d, "spec", "outputs", basename(file))))
  kept <- new.env()
  build <- tfl_build_ard
  write <- .output_write_rtf
  local_mocked_bindings(
    tfl_build_ard = function(...) kept$ard <- build(...),
    .output_write_rtf = function(output, content, ...) {
      kept$content <- content
      write(output, content, ...)
    }, .package = "tflspec")
  tryCatch({
    f <- suppressWarnings(tfl_run_output(sub("[.]yml$", "", basename(file)), d))
    p <- if (inherits(kept$content, "ggplot")) kept$content
    list(ard = kept$ard, content = p, legend = ap_legend(p), rows = ap_rows(f))
  }, error = function(e) list(error = conditionMessage(e)))
}

# the names of a figure's legend, as its colour scale writes them
ap_legend <- function(p) {
  s <- Filter(function(s) "colour" %in% s$aesthetics, p$scales$scales)
  x <- c("Drug X", "Control")
  if (length(s) && is.function(s[[1L]]$labels)) stats::setNames(s[[1L]]$labels(x), x)
}

# an RTF's rows of cells, as text (the page's lines with the run's time or the program left out)
ap_rows <- function(f) {
  if (!file.exists(f)) return(NULL)
  s <- paste(readLines(f, warn = FALSE), collapse = "\n")
  rows <- regmatches(s, gregexpr("\\\\trowd[\\s\\S]*?\\\\row\\b", s, perl = TRUE))[[1L]]
  x <- lapply(rows, function(r) {
    x <- strsplit(r, "\\\\cell(?![a-z])", perl = TRUE)[[1L]]
    x <- gsub("\\\\line|\\\\u-?[0-9]+ ?\\??", " ", x)
    x <- trimws(gsub("\\s+", " ", gsub("[{}]", " ", gsub("\\\\'[0-9a-f]{2}|\\\\~|\\\\[a-z]+-?[0-9]* ?", " ", x))))
    x[-length(x)]
  })
  Filter(function(r) !any(grepl("Generated on|programs/", r)), x)
}

# what a case's `read` finds the numbers with, in the result `r`
ap_reader <- function(r) {
  chr <- function(v) vapply(v, function(y) paste(unlist(y), collapse = "/"), "")
  rows <- function(id, stat, variable = NULL) {
    a <- as.data.frame(r$ard)
    a[(if (is.null(id)) !a$analysis_id %in% "BIGN" else a$analysis_id %in% id) & a$stat_name %in% stat &
        (if (is.null(variable)) TRUE else chr(a$variable) %in% variable), , drop = FALSE]
  }
  e <- new.env(parent = globalenv())
  e$arms <- c("Drug X", "Control")
  # an analysis's statistic, named by its groups (the arm) and the variable's level
  e$ard <- function(id, stat, variable = NULL) {
    a <- rows(id, stat, variable)
    n <- identical(id, "BIGN")
    arm <- if (n || !"group1_level" %in% names(a)) "" else chr(a$group1_level)
    lv <- chr(a$variable_level)
    one <- length(unique(lv)) == 1L && !n
    stats::setNames(suppressWarnings(as.numeric(unlist(a$stat))), trimws(paste(arm, if (one) "" else lv)))
  }
  e$arm_of <- function(id, stat, variable = NULL) unname(chr(rows(id, stat, variable)$group1_level))
  e$level_of <- function(id, stat, variable = NULL, group = FALSE) {
    a <- rows(id, stat, variable)
    unname(if (group) chr(a$group3_level %||% a$group2_level) else chr(a$variable_level))
  }
  # (the Total's rows have no arm)
  e$nona <- function(x) ifelse(is.na(x) | x %in% c("NA", "NULL"), "", x)
  e$nonzero <- function(x) x[x != 0]
  e$by_arm <- function(x) x[grepl("^(Drug X|Control)( |$)", names(x))]
  # the printed table: the cells of the row of a label; the N of the columns' heads
  e$cells <- function(label) {
    hit <- Filter(function(x) length(x) > 1L && identical(x[1L], label), r$rows)
    if (length(hit)) hit[[1L]][-1L] else NA_character_
  }
  e$heads <- function() {
    h <- unlist(Filter(function(x) any(grepl("N ?=", x)), r$rows)[1L])
    sub("^.*N ?= ?([0-9]+).*$", "\\1", h[grepl("N ?=", h)])
  }
  e$pct <- function(x) sub("%", "", gsub("\\( +", "(", x), fixed = TRUE)
  # the listing's lines of a subject
  e$lines <- function() {
    x <- Filter(function(x) grepl("^XYZ|^DMY|-[0-9]{3,}$", x[1L]), r$rows)
    vapply(x, function(v) trimws(gsub(" +", " ", paste(v, collapse = " "))), "")
  }
  # the data a layer of the figure draws (a number, or the PARAMCD of its records)
  e$drawn <- function(i) {
    p <- r$content
    if (is.null(p)) stop("no figure")
    ds <- lapply(p$layers, function(l) if (is.data.frame(l$data)) l$data else p$data)
    if (is.character(i)) i <- which(vapply(ds, function(x) is.data.frame(x) && all(x[["PARAMCD"]] %in% i) && length(x[["PARAMCD"]]) > 0L, NA))[1L]
    as.data.frame(ds[[i]])
  }
  e$km <- function() {
    f <- r$content$data
    at0 <- f[f$time == 0, ]
    c(stats::setNames(as.numeric(sub("^.*N ?= ?([0-9]+).*$", "\\1", r$legend)), paste("N", names(r$legend))),
      stats::setNames(at0$n.risk, paste("risk", at0$strata)), surv = sum(f$estimate[f$time > 0]))
  }
  e
}
ap_plain <- function(case, adam) {
  e <- list2env(adam, parent = asNamespace("dplyr"))
  e$kv <- function(k, v) stats::setNames(v, trimws(k))
  e$sd <- stats::sd; e$median <- stats::median; e$IQR <- stats::IQR; e$setNames <- stats::setNames
  eval(parse(text = case$plain), e)
}
# the numbers of a result, or why there are none
ap_read <- function(case, r) {
  if (!is.null(r$error)) return(paste("stops:", r$error))
  tryCatch(eval(parse(text = case$read), new.env(parent = ap_reader(r))), error = function(e) paste("not read:", conditionMessage(e)))
}
# an ARD's rows as text, for the comparison of two runs
ap_ard <- function(a) {
  if (is.null(a)) return(NULL)
  # (ANY_RECORD, the subjects with a record: the direct run adds it, no table prints it)
  a <- as.data.frame(a[!a$analysis_id %in% .any_record_id, ])
  one <- function(v) vapply(v, function(y) if (is.function(y)) "" else paste(format(unlist(y), digits = 10L), collapse = "/"), "")
  k <- grep("^(group|variable|analysis_id|stat_name|stat$|stat_fmt)", names(a), value = TRUE)
  sort(do.call(paste, c(lapply(a[sort(k)], one), sep = "|")), method = "radix")
}
# the check's warnings on a report, their text
ap_warned <- function(d, id) {
  f <- withr::with_dir(d, tfl_check_spec(tfl_read_study_spec("."), output_id = id))
  f$message[f$level %in% "warning"]
}
ap_say <- function(x) paste(utils::head(paste(names(x), unlist(x), sep = " = "), 12L), collapse = "; ")
ap_same <- function(x, y) {
  if (!is.null(names(x)) && !is.null(names(y))) {
    x <- x[order(names(x), method = "radix")]
    y <- y[order(names(y), method = "radix")]
  }
  num <- function(v) if (is.character(v) && !anyNA(suppressWarnings(as.numeric(v)))) stats::setNames(as.numeric(v), names(v)) else v
  isTRUE(all.equal(num(x), num(y), tolerance = 1e-6))
}

# the cases of the template levels `level` against plain R, both ways
ap_expect <- function(level) {
  skip_on_cran()
  for (p in c("haven", "cards", "cardx", "survival", "ggsurvfit", "ggplot2", "patchwork")) skip_if_not_installed(p)
  cases <- ap_cases()
  cases <- cases[substr(names(cases), 2L, 2L) %in% level]
  s <- ap_study(cases, environment())
  one <- file.path(withr::local_tempdir(), "study")
  dir.create(one)
  file.copy(list.files(s$dir, full.names = TRUE), one, recursive = TRUE)
  unlink(list.files(file.path(one, "spec", "outputs"), full.names = TRUE))
  not <- suppressWarnings(ap_programs(s$dir, cases))
  direct <- lapply(stats::setNames(nm = names(cases)), function(id) {
    ap_direct(one, file.path(s$dir, "spec", "outputs", paste0(id, ".yml")))
  })
  program <- ap_collect(s$dir, cases, not)
  for (id in names(cases)) {
    x <- cases[[id]]
    want <- ap_plain(x, s$adam)
    why <- character()
    for (way in c("program", "direct run")) {
      got <- ap_read(x, if (way == "program") program[[id]] else direct[[id]])
      if (!ap_same(got, want)) why <- c(why, sprintf("by its %s: %s\nplain R: %s", way, ap_say(got), ap_say(want)))
    }
    if (is.null(program[[id]]$error) && is.null(direct[[id]]$error)) {
      if (!identical(program[[id]]$rows, direct[[id]]$rows)) why <- c(why, "the program's RTF is not the direct run's")
      if (!identical(ap_ard(program[[id]]$ard), ap_ard(direct[[id]]$ard))) why <- c(why, "the program's ARD is not the direct run's")
    }
    if (length(x$warns) && !any(grepl(x$warns, ap_warned(s$dir, id), fixed = TRUE))) {
      why <- c(why, paste("the check gives no warning of the", x$warns))
    }
    if (is.null(x$open)) {
      expect(!length(why), paste0(id, " (", x$added, "): ", paste(why, collapse = "\n")))
    } else {
      expect(length(why) > 0L, sprintf("%s is right now: take its `open:` line (%s) out of cases.yml", id, x$open))
    }
  }
}

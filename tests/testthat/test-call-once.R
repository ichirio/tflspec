# A report's program and its resolved form: each report resolved, each
# series and template file read and hashed once in a call, whatever the
# number of reports (tflspec#1377, CONTRIBUTING's Performance rule).  The
# package's sample data (fictional) only.

co_skip <- function() {
  skip_on_cran()
  skip_if_not_installed("haven")
}

# A study of `m` template reports of the sample data, a t_summary and a
# t_event in turn
co_study <- function(m, env = parent.frame()) {
  # (the work kept across calls is dropped whole past its size, .pure_memo_max: after many
  # other test files in one session that came in the middle of a count here)
  rm(list = ls(.pure_memo, all.names = TRUE), envir = .pure_memo)
  d <- file.path(withr::local_tempdir(.local_envir = env), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adae")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)),
                     file.path(d, "adam", paste0(x, ".xpt")))
  }
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "CO-1"))
  copy_series_templates(d, series = "tflspec_v1")
  dir.create(file.path(d, "spec", "outputs"), showWarnings = FALSE)
  tpl <- list(
    c("  name: tflspec_v1/t_summary", "  population: SAF", "  by: [TRT01A]",
      "  continuous: [AGE]", "  categorical: [SEX]"),
    c("  name: tflspec_v1/t_event", "  by: [TRT01A]", "  from: ADAE",
      "  events:", "    - {id: ANYAE, label: Any TEAE}"))
  for (i in seq_len(m)) {
    id <- sprintf("T-%d", i)
    writeLines(c(paste0("id: ", id), "kind: table", "label: Subjects", "template:",
                 tpl[[(i - 1L) %% 2L + 1L]]),
               file.path(d, "spec", "outputs", paste0(id, ".yml")))
  }
  d
}

co_report <- function(o) {
  list(id = o$id, type = "table", program = paste0(o$id, ".R"), file = paste0(o$id, ".rtf"),
       output = o, ard_object = "ard")
}

# The calls to the slow steps while each report's program is made, one
# tfl_report_program() call a report: resolves (by report), series reads,
# files hashed
co_calls <- function(d) {
  ns <- asNamespace("tflspec")
  n <- list(resolve = 0L, series = 0L, md5 = 0L)
  by_id <- character()
  hashed <- character()
  resolve <- ns$.resolve_output
  series <- ns$.series_read_at_now
  md5 <- ns$.file_md5_now
  local_mocked_bindings(
    .resolve_output = function(output, ...) {
      n$resolve <<- n$resolve + 1L
      by_id <<- c(by_id, output$id)
      resolve(output, ...)
    },
    .series_read_at_now = function(...) {
      n$series <<- n$series + 1L
      series(...)
    },
    .file_md5_now = function(file) {
      n$md5 <<- n$md5 + 1L
      hashed <<- c(hashed, file)
      md5(file)
    })
  # (the md5 memo of the session: empty, so that the count starts here)
  rm(list = ls(ns$.file_md5_memo, all.names = TRUE), envir = ns$.file_md5_memo)
  st <- tfl_read_study_spec(d)
  outs <- tfl_read_outputs(d)
  progs <- lapply(outs, function(o) {
    suppressWarnings(suppressMessages(tfl_report_program(co_report(o), study = st,
                                                         shared = list(report_setup = TRUE))))
  })
  c(n, list(by_id = table(by_id), hashed = table(hashed), reports = length(outs), progs = progs))
}

test_that("guard: a report's program resolves the report once, whatever the number of reports (#1377)", {
  co_skip()
  skip_if_not_installed("rtfreporter")
  c2 <- co_calls(co_study(2L))
  c6 <- co_calls(co_study(6L))
  # (each report resolved once in its call, though its data, content and
  # page parts each ask for it)
  expect_true(all(c2$by_id == 1L))
  expect_true(all(c6$by_id == 1L))
  expect_identical(length(c6$by_id), 6L)
  # (a series read at most a few times a report, the same each report)
  expect_lte(c6$series, 3L * c2$series)
  # (each file hashed once in the session while it is as it was: as many
  # hashes for 6 reports as for 2)
  expect_true(all(c6$hashed == 1L))
  expect_identical(c6$md5, c2$md5)
})

test_that("a kept value is not used once the call is over: a template changed between calls is read again (#1377)", {
  co_skip()
  d <- co_study(1L)
  st <- tfl_read_study_spec(d)
  o <- tfl_read_outputs(d)[["T-1"]]
  r1 <- suppressWarnings(suppressMessages(tfl_resolve_output(o, st)))
  f <- file.path(d, "spec", "series", "tflspec_v1", "templates", "t_summary.yml")
  a1 <- tfl_arg_defs(template = "tflspec_v1/t_summary", study_dir = d)
  y <- readLines(f)
  at <- grep("^    default: ADSL$", y)[1L]
  expect_false(is.na(at))
  y[at] <- "    default: ADAE"
  writeLines(y, f)
  # (its definition, its arguments' table and the report as resolved: new)
  a2 <- tfl_arg_defs(template = "tflspec_v1/t_summary", study_dir = d)
  expect_identical(a2$default[[match("from", a2$name)]], "ADAE")
  expect_identical(a1$default[[match("from", a1$name)]], "ADSL")
  r2 <- suppressWarnings(suppressMessages(tfl_resolve_output(o, st)))
  expect_false(identical(r1, r2))
  # (the same call twice, the files as they are: the same report)
  r3 <- suppressWarnings(suppressMessages(tfl_resolve_output(o, st)))
  expect_identical(r2, r3)
})

test_that("guard: the sheets' cells are checked a value of a column at a time, not cell by cell (#1377)", {
  n <- 0L
  val <- tflspec:::.ard_spec_value
  local_mocked_bindings(.ard_spec_value = function(...) {
    n <<- n + 1L
    val(...)
  })
  sheet <- function(k) {
    data.frame(output_id = sprintf("T-%d", seq_len(k)), column = "c1",
               rel_width = rep(c("2", "3"), length.out = k), hide = "FALSE",
               stringsAsFactors = FALSE)
  }
  n <- 0L
  s10 <- tfl_table_spec(columns = sheet(10L))
  n10 <- n
  n <- 0L
  s100 <- tfl_table_spec(columns = sheet(100L))
  expect_identical(n, n10)
  expect_identical(s100$columns$rel_width[1:10], s10$columns$rel_width)
  # (a cell that is not what its column takes is still its own problem, by row)
  bad <- sheet(4L)
  bad$rel_width[c(2L, 4L)] <- "wide"
  bad$hide[4L] <- "maybe"
  p <- tflspec:::.table_spec_problems(list(columns = bad))$problems
  expect_identical(p$field, c("rel_width", "rel_width", "hide"))
  expect_identical(nrow(unique(p[c("output_id", "field")])), 3L)
})

test_that("guard: the bridge checks the table sheets once a call, not once a report (#1377)", {
  skip_on_cran()
  n <- 0L
  chk <- tflspec:::.table_spec_problems
  local_mocked_bindings(.table_spec_problems = function(...) {
    n <<- n + 1L
    chk(...)
  })
  # (the sample study's own-content table, written k times)
  conv <- function(k) {
    d <- file.path(withr::local_tempdir(), "study")
    file.copy(system.file("extdata", "spec-yaml", package = "tflspec"), dirname(d), recursive = TRUE)
    file.rename(file.path(dirname(d), "spec-yaml"), d)
    f <- file.path(d, "outputs", "T-14-1-1.yml")
    y <- readLines(f)
    for (i in seq_len(k - 1L)) {
      writeLines(sub("^id: T-14-1-1$", sprintf("id: T-%d", i), y), file.path(d, "outputs", sprintf("T-%d.yml", i)))
    }
    sh <- suppressWarnings(suppressMessages(tfl_sheets_from_yaml(d)))
    n <<- 0L
    suppressWarnings(suppressMessages(tfl_yaml_from_sheets(sh, file.path(d, "back"), overwrite = TRUE)))
    expect_length(list.files(file.path(d, "back"), "^T-.*[.]yml$", recursive = TRUE), k)
    n
  }
  n2 <- conv(2L)
  n6 <- conv(6L)
  expect_identical(n6, n2)
})

# ---- the cold path: work kept across calls by content or file stamp (#1392) ----

# The folds (.tr_resolve()) and report files read (tfl_read_output()) while
# `f()` runs
co_cold_counts <- function(f) {
  n <- list(fold = 0L, read = 0L, attach = 0L, attach_rows = 0L)
  fold <- tflspec:::.tr_resolve
  read <- tflspec:::tfl_read_output
  attach <- tflspec:::.item_attach_now
  local_mocked_bindings(
    .tr_resolve = function(...) {
      n$fold <<- n$fold + 1L
      fold(...)
    },
    tfl_read_output = function(...) {
      n$read <<- n$read + 1L
      read(...)
    },
    .item_attach_now = function(x, a) {
      n$attach <<- n$attach + 1L
      n$attach_rows <<- n$attach_rows + nrow(a)
      attach(x, a)
    })
  v <- f()
  c(n, list(value = v))
}

co_programs <- function(d) {
  st <- tfl_read_study_spec(d)
  outs <- tfl_read_outputs(d)
  lapply(outs, function(o) {
    suppressWarnings(suppressMessages(tfl_report_program(co_report(o), study = st,
                                                         shared = list(report_setup = TRUE))))
  })
}

test_that("guard: a report's fold and its file's read are kept across calls while the files are as they were (#1392)", {
  co_skip()
  skip_if_not_installed("rtfreporter")
  d <- co_study(4L)
  first <- co_cold_counts(function() co_programs(d))
  # (the same programs again, as a save after a status: no fold, no read)
  again <- co_cold_counts(function() co_programs(d))
  p1 <- first$value
  p2 <- again$value
  expect_gt(first$fold, 0L)
  expect_identical(again$fold, 0L)
  expect_identical(again$read, 0L)
  expect_identical(p2, p1)
  # (one report's file written again: that file read again and its fold made
  # again; the other reports' folds are kept)
  f <- file.path(d, "spec", "outputs", "T-1.yml")
  writeLines(sub("^label: Subjects$", "label: Subjects again", readLines(f)), f)
  edited <- co_cold_counts(function() co_programs(d))
  p3 <- edited$value
  expect_identical(edited$read, 1L)
  expect_gt(edited$fold, 0L)
  expect_lt(edited$fold, first$fold)
  expect_false(identical(p3[["T-1"]], p1[["T-1"]]))
  expect_identical(p3[["T-2"]], p1[["T-2"]])
  # (a file of the study's series copy written again: every fold made again)
  g <- list.files(file.path(d, "spec", "series"), "[.]yml$", recursive = TRUE, full.names = TRUE)[[1L]]
  cat("# a note\n", file = g, append = TRUE)
  expect_gte(co_cold_counts(function() co_programs(d))$fold, 4L)
})

test_that("guard: a report's sheets, its rows, its page and its header are read from one fold", {
  co_skip()
  d <- co_study(1L)
  st <- tfl_read_study_spec(d)
  o <- tfl_read_outputs(d)[["T-1"]]
  readers <- list(sheets = function() tfl_template_to_spec(o, st), rows = function() tfl_resolve_output(o, st),
                  page = function() tfl_page_origins(o, st), header = function() tfl_col_header_auto(o, study = st),
                  scoped = function() tfl_with_series_fns(o, tfl_template_to_spec(o, st), study = st))
  got <- co_cold_counts(function() lapply(readers, function(f) f()))
  expect_identical(got$fold, 1L)
  expect_identical(got$value$scoped, got$value$sheets)
  # (as each gives it with nothing kept; the header as from the plain list, which is not kept)
  alone <- lapply(readers, function(f) {
    rm(list = ls(.pure_memo, all.names = TRUE), envir = .pure_memo)
    f()
  })
  expect_identical(got$value, alone)
  expect_identical(got$value$header, tfl_col_header_auto(.output_to_list(o), study = .tr_study_of(st)))
  # `col_header: ~`, as a report written in full has it: no fold of its own either
  full <- o
  full$template$args["col_header"] <- list(NULL)
  got <- co_cold_counts(function() list(tfl_resolve_output(full, st), tfl_col_header_auto(full, study = st)))
  expect_identical(got$fold, 1L)
  expect_identical(got$value[[2L]], alone$header)
  # an edited header: the automatic one is still that of the report without it
  h <- o
  h$template$args$col_header <- .ch_cells(alone$header)
  h$template$args$col_header[[1L]]$text <- "Mine"
  expect_identical(tfl_col_header_auto(h, study = st), alone$header)
  expect_false(tfl_col_header_unedited(h, study = st))
  expect_true(tfl_col_header_unedited(o, study = st))
})

test_that("a company series with an analysis method of its own: its report's header asked first, then its sheets", {
  co_skip()
  d <- co_study(1L)
  root <- file.path(d, "spec", "series")
  unlink(root, recursive = TRUE)
  acme <- acme_series(root)
  # (the method is the copy's alone: tflspec's own methods have none of its name)
  m <- tfl_read_ard_methods(file.path(acme, "ard_methods.yml"))
  own <- m[m$method == "continuous", ]
  own$method <- "acme_summary"
  tfl_write_ard_methods(rbind(m, own), file.path(acme, "ard_methods.yml"))
  t <- file.path(acme, "templates", "t_summary.yml")
  l <- readLines(t, encoding = "UTF-8")
  expect_true(any(grepl("^ +method: continuous$", l)))
  writeLines(sub("^( +method: )continuous$", "\\1acme_summary", l), t, useBytes = TRUE)
  f <- file.path(d, "spec", "outputs", "T-1.yml")
  writeLines(sub("tflspec_v1/", "acme_v1/", readLines(f), fixed = TRUE), f)
  st <- tfl_read_study_spec(d)
  o <- tfl_read_outputs(d)[["T-1"]]
  readers <- list(header = function() tfl_col_header_auto(o, study = st), sheets = function() tfl_template_to_spec(o, st),
                  rows = function() tfl_resolve_output(o, st))
  clear <- function() rm(list = ls(.pure_memo, all.names = TRUE), envir = .pure_memo)
  clear()
  got <- co_cold_counts(function() lapply(readers, function(f) f()))
  expect_identical(got$fold, 1L)
  expect_true("acme_summary" %in% unlist(lapply(got$value$sheets$ard$analyses, `[[`, "method")))
  expect_identical(got$value, lapply(readers, function(f) {
    clear()
    f()
  }))
  expect_false("acme_summary" %in% tfl_ard_methods()$method)
})

test_that("a report's fold and the study's setup code read no report's file (tflplanner#1203)", {
  co_skip()
  skip_if_not_installed("rtfreporter")
  clear <- function() rm(list = ls(tflspec:::.pure_memo, all.names = TRUE), envir = tflspec:::.pure_memo)
  d <- co_study(3L)
  st <- tfl_read_study_spec(d)
  outs <- tfl_read_outputs(d)
  make <- function() {
    suppressWarnings(suppressMessages(list(
      folds = lapply(outs, function(o) tflspec:::.tr_resolve_of(o, st)),
      setup = tfl_report_setup_code(st))))
  }
  clear()
  with_files <- make()
  # (every report's file gone, nothing kept: the same folds, the same code --
  # so another report's change cannot leave a kept one out of date)
  unlink(file.path(d, "spec", "outputs"), recursive = TRUE)
  clear()
  expect_identical(make(), with_files)
})

test_that("guard: the folds of a report a call do not grow with the study's reports (#1392)", {
  co_skip()
  skip_if_not_installed("rtfreporter")
  # (a new session's first pass: nothing kept)
  clear <- function() rm(list = ls(tflspec:::.pure_memo, all.names = TRUE), envir = tflspec:::.pure_memo)
  clear()
  c2 <- co_cold_counts(function() co_programs(co_study(2L)))
  clear()
  c6 <- co_cold_counts(function() co_programs(co_study(6L)))
  # (each report folded a few times, as many times a report for 6 as for 2;
  # each report file read once)
  expect_identical(c6$fold / 6, c2$fold / 2)
  expect_identical(c6$read, 6L)
  expect_identical(c2$read, 2L)
})

test_that("guard: the ARD programs attach the study's item rows once, not once a report (#1392)", {
  co_skip()
  ard_progs <- function(d) {
    st <- tfl_read_study_spec(d)
    sp <- suppressWarnings(suppressMessages(tflspec:::.ard_spec_of_study(st)))
    ids <- unique(stats::na.omit(sp$spec$analyses$output_id))
    co_cold_counts(function() {
      for (id in ids) {
        suppressWarnings(suppressMessages(tfl_ard_program(sp$spec, id, dir = d, codelists = sp$codelists)))
      }
    })
  }
  rm(list = ls(tflspec:::.pure_memo, all.names = TRUE), envir = tflspec:::.pure_memo)
  a2 <- ard_progs(co_study(2L))
  rm(list = ls(tflspec:::.pure_memo, all.names = TRUE), envir = tflspec:::.pure_memo)
  a6 <- ard_progs(co_study(6L))
  # (the rows attached grow with the reports, not with their square: the
  # study's rows once, then each report's own)
  expect_gt(a2$attach_rows, 0L)
  expect_lte(a6$attach_rows, 3L * a2$attach_rows)
})

test_that(".item_rows_of(): each item's rows, as the sheet's own filter finds them (#1392)", {
  d <- data.frame(output_id = c("T-1", "T-2", NA, "T-1", "NA"),
                  analysis_id = c("A", "A", "A", "A", "A"), row = 1:5, stringsAsFactors = FALSE)
  o <- c("T-1", "T-2", NA, "T-3", "NA")
  a <- rep("A", 5L)
  got <- tflspec:::.item_rows_of(d, o, a)
  want <- lapply(seq_along(o), function(i) which(d$output_id %in% o[i] & d$analysis_id %in% a[i]))
  expect_identical(got, want)
})

test_that("a kept value gives its warnings again, and a call that stops is not kept (#1392)", {
  k <- 0L
  f <- function() {
    k <<- k + 1L
    warning("said once")
    "value"
  }
  key <- list("a test key", Sys.time())
  expect_warning(v1 <- tflspec:::.keep_pure("test", key, f), "said once")
  expect_warning(v2 <- tflspec:::.keep_pure("test", key, f), "said once")
  expect_identical(c(v1, v2), c("value", "value"))
  expect_identical(k, 1L)
  bad <- function() {
    k <<- k + 1L
    stop("no")
  }
  expect_error(tflspec:::.keep_pure("test_stop", key, bad), "no")
  expect_error(tflspec:::.keep_pure("test_stop", key, bad), "no")
  expect_identical(k, 3L)
})

test_that("guard: a file written again in the same second at the same size is read again (#1392)", {
  co_skip()
  skip_if_not_installed("rtfreporter")
  d <- co_study(2L)
  f <- file.path(d, "spec", "outputs", "T-1.yml")
  # (a whole second: Windows does not put a fraction back exactly)
  Sys.setFileTime(f, trunc(file.mtime(f)))
  t0 <- file.mtime(f)
  first <- co_programs(d)
  # (one letter changed: the same size; the old modification time put back)
  x <- readLines(f)
  i <- grep("^label: Subjects$", x)
  expect_length(i, 1L)
  x[i] <- "label: Subjecte"
  writeLines(x, f)
  Sys.setFileTime(f, t0)
  expect_identical(file.mtime(f), t0)
  edited <- co_cold_counts(function() co_programs(d))
  expect_identical(edited$read, 1L)
  expect_false(identical(edited$value[["T-1"]], first[["T-1"]]))
  expect_identical(edited$value[["T-2"]], first[["T-2"]])
})

test_that("a kept value raises its key problems again: a reader that gathers them gets them every call (#1392)", {
  p <- tflspec:::.spec_keys_rows(file = "study.yml", key = "titel", kind = "typo", text = "not a key")
  k <- 0L
  f <- function() {
    k <<- k + 1L
    tflspec:::.spec_keys_raise(p)
    "value"
  }
  key <- list("a key-problems test key", Sys.time())
  r1 <- tflspec:::.spec_keys_collect(tflspec:::.keep_pure("test_keys", key, f))
  r2 <- tflspec:::.spec_keys_collect(tflspec:::.keep_pure("test_keys", key, f))
  expect_identical(k, 1L)
  expect_identical(nrow(r1$problems), 1L)
  expect_identical(r2, r1)
  # (and, not gathered, they stop as the first time did)
  expect_error(tflspec:::.keep_pure("test_keys", key, f), "titel")
})

test_that("a method's keys are kept once a pass: by the catalog's option, not a study's own function", {
  ak <- tflspec:::.analysis_item_keys
  # outside a pass: made each time
  expect_identical(ak("continuous"), tflspec:::.analysis_item_keys_now("continuous"))
  expect_true(tflspec::.call_once_open())
  on.exit(tflspec::.call_once_close(), add = TRUE)
  keep <- get("keep", envir = tflspec:::.call_once)
  a <- ak("continuous")
  expect_identical(a, tflspec:::.analysis_item_keys_now("continuous"))
  expect_false(is.null(keep[["analysis_item_keys\rcontinuous"]]))
  expect_identical(ak("continuous"), a)
  # (another catalog in the option: made again, from that catalog)
  km <- tflspec::tfl_ard_methods()
  km$call[km$method == "continuous"] <- "base::paste"
  withr::local_options(tflspec.ard_methods = km)
  b <- ak("continuous")
  expect_identical(b$fn, "base::paste")
  expect_identical(b, tflspec:::.analysis_item_keys_now("continuous"))
  # (a study's own function, which the schema does not know: not kept)
  assign("co_own_method", function(x, y) NULL, envir = globalenv())
  on.exit(rm("co_own_method", envir = globalenv()), add = TRUE)
  expect_true("y" %in% ak("co_own_method")$keys)
  expect_null(keep[["analysis_item_keys\rco_own_method"]])
})

test_that("a table given as its file says it and with its tokens is resolved once for its program (tflplanner#749)", {
  co_skip()
  skip_if_not_installed("rtfreporter")
  d <- co_study(2L)
  st <- tfl_read_study_spec(d)
  outs <- tfl_read_outputs(d)
  n <- 0L
  resolve <- .resolve_output
  local_mocked_bindings(.resolve_output = function(...) {
    n <<- n + 1L
    resolve(...)
  })
  for (o in outs) {
    prog <- function(spec_output = NULL) {
      n <<- 0L
      suppressWarnings(suppressMessages(tfl_report_program(c(co_report(with_tokens), list(spec_output = spec_output)),
                                                           study = st, shared = list(report_setup = TRUE))))
    }
    # (as the app gives it: `output` with the report's tokens, `spec_output`
    # without)
    with_tokens <- o
    with_tokens$tokens <- list(STATUS = "DRAFT")
    one <- prog()
    both <- prog(o)
    expect_identical(n, 1L, label = paste(o$id, "resolves"))
    expect_identical(both, one)
  }
})

test_that("a file hashed for a template's definition and for a run's record: both ways, in either order", {
  # (the two memos had one name: the second to read a path found the other's entry and stopped with
  # "$ operator is invalid for atomic vectors")
  f <- withr::local_tempfile(lines = "one", fileext = ".yml")
  g <- withr::local_tempfile(lines = "two", fileext = ".yml")
  md5 <- function(x) unname(tools::md5sum(x))
  f <- normalizePath(f, "/")
  g <- normalizePath(g, "/")
  expect_identical(.file_md5(f), md5(f))
  expect_identical(.fp_file_md5_kept(f), md5(f))
  expect_identical(.fp_file_md5_kept(g), md5(g))
  expect_identical(.file_md5(g), md5(g))
})

test_that("in a pass the files of a template's folder are looked at once, however often its definition is asked for", {
  co_skip()
  d <- co_study(1L)
  n <- 0L
  key <- .tpl_def_key
  local_mocked_bindings(.tpl_def_key = function(...) {
    n <<- n + 1L
    key(...)
  })
  each <- lapply(1:3, function(i) .tpl_def("tflspec_v1/t_summary", d))
  expect_identical(n, 3L)
  .call_once_open()
  withr::defer(.call_once_close())
  once <- lapply(1:3, function(i) .tpl_def("tflspec_v1/t_summary", d))
  expect_identical(n, 4L)
  expect_identical(once, each)
})

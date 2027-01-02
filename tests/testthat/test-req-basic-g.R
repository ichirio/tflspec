# Basic normal-path tests of chapter 6 requirements (functional spec, tfl_dev
# spec/tflspec/06-program.md), named by their IDs.  One check of each
# requirement only; the edges and errors come after the spec settles.  The
# requirements an older test already asserts are mapped to it in
# inst/validation/traceability_matrix.csv.  Fictional data only.

# ---- what the tests share

# the frozen sample study of the programs fixtures: the values tflplanner
# gives the program makers, its folders as the fixtures keep them
rbg_fx <- function(...) test_path("fixtures", "programs-family", ...)

rbg_inputs <- function() {
  x <- fx_inputs(rbg_fx("in", "sample.rds"))
  if (!is.null(x$study) && isTRUE(x$study_dir)) x$study$dir <- rbg_fx("study", "sample")
  if (isTRUE(x$ard$dir)) x$ard$dir <- rbg_fx("study", "sample")
  x
}

rbg_std <- function(x) x$standards[intersect(c("ard_statistics", "ard_methods"), names(x$standards))]

# the study's setup program, one report's program, one ARD program
rbg_setup <- function(x) {
  tfl_setup_program("study_setup", meta = x$study$study[c("study_id", "title")], study = x$study,
                    ard = x$ard$spec, standards = rbg_std(x),
                    attached = x$attached, layout = x$layout, date = x$date, generator = "tflspec 0.0.0")
}

rbg_report <- function(x, id) {
  tfl_report_program(x$reports[[id]], study = x$study, shared = x$shared, standards = x$standards,
                     attached = x$attached, study_code = x$study_code, layout = x$layout,
                     date = x$date, generator = "tflspec 0.0.0", todo = FALSE)
}

rbg_ard <- function(x, id) {
  tfl_ard_program(x$ard$spec, id, standards = rbg_std(x), codelists = x$ard$codelists,
                  attached = x$attached, dir = x$ard$dir, study_code = x$study_code,
                  layout = x$layout, date = x$date, generator = "tflspec 0.0.0")
}

# the names a program's mutate() / transform() calls give columns
rbg_made_names <- function(code) {
  out <- character()
  walk <- function(e) {
    if (!is.call(e)) return(invisible())
    f <- e[[1L]]
    fn <- if (is.name(f)) as.character(f) else if (is.call(f) && length(f) == 3L) as.character(f[[3L]])
    if (length(fn) == 1L && fn %in% c("mutate", "transform")) {
      nm <- names(e)
      out <<- c(out, nm[nzchar(nm)])
    }
    for (i in seq_along(e)) if (!identical(e[[i]], quote(expr = ))) walk(e[[i]])
  }
  for (e in parse(text = code, keep.source = FALSE)) walk(e)
  out
}

# a table's ARD (cards), the plan on it and the table spec of that plan
rbg_ard_data <- function() {
  adsl <- cards::ADSL
  adsl$SEX <- as.character(adsl$SEX)
  adsl$TRT <- as.character(adsl$ARM)
  suppressMessages(normalize_ard(cards::ard_stack(
    adsl, .by = TRT,
    cards::ard_continuous(variables = AGE,
                          statistic = ~ cards::continuous_summary_fns(c("N", "mean"))),
    cards::ard_categorical(variables = SEX, statistic = ~ c("n", "p")),
    .total_n = TRUE)))
}

# one table's definition (T1): sex and age by arm; the study's rounding when asked
rbg_table_spec <- function(rounding = FALSE) {
  df <- function(...) data.frame(..., stringsAsFactors = FALSE)
  tfl_table_spec(
    tables = df(output_id = "T1", cols = "TRT", rows = "group = variable"),
    cells = df(output_id = "T1", variable = c("continuous", "continuous", "categorical"),
               row = c("n", "Mean", NA), template = c("{N:d}", "{mean}", "{n:d} ({p:.1f%})")),
    study = if (rounding) c(rounding = "sas"))
}

# a small study (30 subjects of the sample ADSL) with one table report
# T-1: sex by arm, from an ARD analysis
rbg_study <- function(env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(d, "adam"))
  haven::write_xpt(tflspec:::.ai_chr(tflspec::adsl)[seq_len(30L), ], file.path(d, "adam", "adsl.xpt"))
  invisible(.test_study_init(d, adam = "adam", study_id = "RBG"))
  copy_series_templates(d, series = "tflspec_v1")
  o <- tfl_set_report_set(spec_output(
    "table", "T-1", label = "Sex",
    ard = list(
      analysis_data = list(list(id = "adsl_sub", from = "ADSL", population = "SAF")),
      analyses = list(list(id = "SEX", method = "categorical", data = "adsl_sub", by = "TRT01A",
                           variables = "SEX"))),
    content = list(tfl_item("table_plan", list(cols = "TRT01A", rows = list(group = "variable"))),
                   tfl_item("plan_cells", list(default = "{n:.0f} ({p:.1f%})", na = "-")))), "SAF")
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-1.yml"))
  d
}

# ---- 6-1 the study setup and the helper functions

test_that("SR0443 tfl_report_setup_code() gives the setup lines a report's program needs", {
  code <- suppressMessages(tfl_report_setup_code(rbg_table_spec(rounding = TRUE)))
  expect_true(any(grepl("rtfreporter.rounding = \"sas\"", code, fixed = TRUE)))
  # nothing set, nothing written
  expect_identical(tfl_report_setup_code(tfl_table_spec()), character())
})

test_that("SR0444 the setup has one fmt_default table; a call writes only what differs from it", {
  x <- rbg_inputs()
  setup <- rbg_setup(x)
  expect_identical(sum(grepl("^fmt_default <- list\\(", setup)), 1L)
  prog <- rbg_ard(x, "T-14-1-1")
  fmt <- grep("fmt_fun = ", prog, value = TRUE)
  expect_true(length(fmt) > 0L)
  expect_true(all(grepl("fmt_default", fmt, fixed = TRUE)))
  expect_false(any(grepl("fmt_fun = .*list\\(", fmt)))
})

test_that("SR0447 tfl_helpers_code() writes the helper functions the programs call", {
  code <- tfl_helpers_code()
  expect_type(code, "character")
  e <- new.env()
  eval(parse(text = code), envir = e)
  expect_true(all(c("save_ard", "collect_ard", "set_levels", "tag_ard") %in% ls(e)))
})

# ---- 6-2 the report's program

test_that("SR0454 a generated program does not need tflspec: it carries the functions it calls", {
  skip_if_not_installed("cards")
  x <- rbg_inputs()
  progs <- c(rbg_ard(x, "T-14-1-1"), rbg_report(x, "T-14-1-1"), rbg_setup(x))
  code <- progs[!grepl("^\\s*#", progs)]
  expect_false(any(grepl("tflspec::|library\\(tflspec\\)|require\\(tflspec\\)", code)))
  # the helper functions are in the text, as a program runs without the package
  adam <- exact_data()
  dir <- exact_dir(adam)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  sp <- exact_spec(list(method = "categorical", population_id = "SAF", by = "TRTA", variables = "SEX"))
  whole <- tfl_ard_code(sp, output_id = "T", dir = dir)
  expect_true(any(grepl("^set_levels <- function", whole)))
  expect_true(any(grepl("^save_ard <- function", whole)))
  expect_false(any(grepl("tflspec::|library\\(tflspec\\)", whole[!grepl("^\\s*#", whole)])))
})

test_that("SR0881 the setup program loads every package the programs run with", {
  x <- rbg_inputs()
  # the setup as a program runs it: the company's code, then study_setup.R
  setup <- c(tfl_setup_program("company_setup", meta = x$study$study["study_id"], layout = x$layout,
                               date = x$date), rbg_setup(x))
  lib <- sub("^library\\((.*)\\)$", "\\1", grep("^library\\(", setup, value = TRUE))
  called <- all.names(parse(text = c(rbg_ard(x, "T-14-1-1"), rbg_report(x, "T-14-1-1")),
                            keep.source = FALSE))
  # a call of each package's own is in the programs, and the package is loaded
  expect_true("ard_summary" %in% called)
  expect_true("table_plan" %in% called)
  expect_true("mutate" %in% called)
  expect_true(all(c("cards", "dplyr", "rtfreporter") %in% lib))
})

test_that("SR0456 a program has no code for a step it does not use", {
  x <- rbg_inputs()
  for (id in x$ard$ids) {
    prog <- rbg_ard(x, id)
    expect_false(any(grepl("^\\s*(if|else)\\b", prog)), label = id)
  }
  # no where, no derive: no filter() or transform() on the analysis data
  adam <- exact_data()
  dir <- exact_dir(adam)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  sp <- exact_spec(list(method = "categorical", population_id = "SAF", by = "TRTA", variables = "SEX"))
  body <- tfl_ard_code(sp, output_id = "T", dir = dir, part = "body")
  expect_false(any(grepl("transform(", body, fixed = TRUE)))
  expect_identical(sum(grepl("filter(", body, fixed = TRUE)), 1L)  # the population's only
})

test_that("SR0457 a column the SPEC does not write is not made in the code", {
  adam <- exact_data()
  dir <- exact_dir(adam)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  r <- list(method = "categorical", population_id = "SAF", by = "TRTA", variables = "SEX")
  none <- tfl_ard_code(exact_spec(r), output_id = "T", dir = dir, part = "body")
  expect_identical(rbg_made_names(none), character())
  one <- tfl_ard_code(exact_spec(r, pop_derive = "AGE2 = AGE * 2"), output_id = "T", dir = dir,
                      part = "body")
  expect_identical(rbg_made_names(one), "AGE2")
})

test_that("SR0458 the template's content is written as function calls, in the order of its cards", {
  d <- system.file("extdata", "spec-yaml", package = "tflspec")
  out <- tfl_resolve_output(tfl_read_outputs(d)[[1L]], tfl_read_study_spec(d))
  code <- tfl_content_code(out, pipe = "|>")
  fns <- unique(vapply(out$content, `[[`, "", "fn"))
  at <- vapply(fns, function(f) {
    i <- grep(paste0("^(plan <- )?\\s*", f, "\\("), code)
    if (length(i)) i[1L] else NA_integer_
  }, 1L)
  expect_true(all(c("table_plan", "plan_cells", "plan_style") %in% names(at)[!is.na(at)]))
  at <- at[!is.na(at)]
  expect_false(is.unsorted(at))
})

test_that("SR0459 a column the generated code makes that ADaM has not is named in snake case", {
  # (the series' forest plot: the code of its subgroups' hazard ratios)
  o <- tfl_template_resolve(list(id = "F-1", kind = "figure", template = list(
    name = "tflspec_v1/f_forest_hr", param = "OS", by = "TRT01A", ref_group = "Control", compare = "Drug X", subgroup_vars = "SEX")),
    study = list(settings = list()))
  code <- unlist(lapply(o$ard$analyses, function(a) as.character(unlist(a))))
  made <- unique(unlist(lapply(code, function(t) tryCatch(rbg_made_names(t), error = function(e) character()))))
  expect_true(length(made) > 0L)
  expect_true(all(grepl("^[a-z][a-z0-9]*(_[a-z0-9]+)*$", made)))
})

test_that("SR0460 a call's note of where its value came from is written from the record of origin", {
  d <- system.file("extdata", "spec-yaml", package = "tflspec")
  out <- tfl_resolve_output(tfl_read_outputs(d)[[1L]], tfl_read_study_spec(d))
  code <- tfl_content_code(out, pipe = "|>")
  # a card that came from the study's defaults says so
  from <- vapply(out$content, function(it) it$from %||% "own", "")
  expect_true("defaults" %in% from)
  expect_true(any(grepl("# (study default)", code, fixed = TRUE)))
})

# ---- 6-3 the ARD program

test_that("SR0465 tfl_ard_code() writes the code that makes the ARD the definition says", {
  skip_if_not_installed("cards")
  adam <- exact_data()
  dir <- exact_dir(adam)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  sp <- exact_spec(list(method = "categorical", population_id = "SAF", by = "TRTA", variables = "SEX"))
  setup <- tfl_ard_code(sp, part = "setup")
  code <- tfl_ard_code(sp, output_id = "T", save = FALSE, part = "body", dir = dir)
  expect_true("ard <- .ard_a" %in% code)
  e <- new.env(parent = globalenv())
  got <- withr::with_dir(dir, withr::with_package("cards", withr::with_package("dplyr", {
    utils::capture.output({
      eval(parse(text = tfl_helpers_code()), envir = e)
      eval(parse(text = setup), envir = e)
      eval(parse(text = code), envir = e)
    })
    e$ard
  }, quietly = TRUE), quietly = TRUE))
  built <- suppressMessages(tfl_build_ard(sp, dir = dir, save = FALSE))
  expect_identical(as.data.frame(got)[c("output_id", "analysis_id", "variable", "stat_name")],
                   as.data.frame(built)[c("output_id", "analysis_id", "variable", "stat_name")])
})

# ---- 6-4 the code of each step

test_that("SR0466 tfl_data_code() writes the code that makes what the content reads", {
  d <- rbg_study()
  st <- tfl_read_study_spec(d)
  o <- tfl_read_output(file.path(d, "spec", "outputs", "T-1.yml"))
  # from the ARD: its own file is read
  expect_identical(tfl_data_code(o, st)$ard[2L], "ard <- read_ard(\"T-1\")")
  # from a dataset: the dataset is read
  o$data <- list(source = "dataset", dataset = "ADSL", population = "SAF")
  got <- tfl_data_code(o, st)
  expect_true("data" %in% names(got))
  expect_true(any(grepl("read_xpt(\"adam/adsl.xpt\")", unlist(got), fixed = TRUE)))
})

test_that("SR0467 tfl_table_code() writes the plan of the table", {
  code <- suppressMessages(tfl_table_code(rbg_table_spec(), data = "data", pipe = "|>", normalize = FALSE))
  expect_true(any(grepl("^plan <- table_plan\\(data, cols = \"TRT\"", code)))
  expect_true(any(grepl("plan_cells(", code, fixed = TRUE)))
  expect_silent(parse(text = code))
})

test_that("SR0468 tfl_normalize_code() writes the one line that normalizes the ARD", {
  expect_identical(suppressMessages(tfl_normalize_code(rbg_table_spec())), "data <- normalize_ard(ard)")
})

test_that("SR0469 tfl_content_code() writes the content of the report", {
  d <- system.file("extdata", "spec-yaml", package = "tflspec")
  out <- tfl_resolve_output(tfl_read_outputs(d)[[1L]], tfl_read_study_spec(d))
  code <- tfl_content_code(out, pipe = "|>")
  expect_true(any(grepl("^plan <- ard [|]>$", code)))
  expect_true(any(grepl("^  table_plan[(]cols = \"TRT01A\"", code)))
  expect_error(tfl_content_code(list()), "tfl_output")
})

test_that("SR0470 tfl_listing_code() writes the code of the listing", {
  sp <- tfl_listing_spec(data.frame(output_id = "L-1", dataset = "ADSL", sort = "USUBJID"),
                         data.frame(output_id = "L-1", vars = "USUBJID | AGE"))
  datasets <- data.frame(dataset = "ADSL", path = "data/adsl.rds", derive = NA)
  code <- tfl_listing_code(sp, "L-1", datasets = datasets)
  expect_true("adsl <- readRDS(\"data/adsl.rds\")" %in% code)
  expect_true(any(grepl("dplyr::arrange(USUBJID)", code, fixed = TRUE)))
  expect_true(any(grepl("listing_col(c(\"USUBJID\", \"AGE\"))", code, fixed = TRUE)))
})

test_that("SR0471 tfl_report_code() writes the code of the report's document", {
  sp <- tfl_table_spec(study = c(output_path = "out", program_dir = "C:\\tfl"),
                       header = data.frame(output_id = "T1", line = 1, left = "SPONSOR"),
                       titles = data.frame(output_id = "T1", line = 1, center = "Table 1"))
  sp <- suppressMessages(tflspec:::.ard_spec_scope(sp, "T1"))
  code <- tfl_report_code(sp, content = "pages")
  expect_match(code[1L], "^doc <- rtf_document\\(")
  expect_true(any(grepl("rtf_tables(pages)", code, fixed = TRUE)))
  expect_true(any(grepl("rtf_titles(", code, fixed = TRUE)))
})

test_that("SR0473 tfl_table_plan() gives the plan of the table on the ARD", {
  skip_if_not_installed("cards")
  plan <- suppressMessages(tfl_table_plan(rbg_ard_data(), rbg_table_spec()))
  expect_s3_class(plan, "table_plan")
  expect_gt(length(suppressMessages(plan_apply(plan, "pages"))), 0L)
})

test_that("SR0474 tfl_content_run() runs the content on the data without writing code", {
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  d <- rbg_study()
  st <- tfl_read_study_spec(d)
  ro <- tfl_resolve_output(tfl_read_output(file.path(d, "spec", "outputs", "T-1.yml")), st)
  ard <- suppressMessages(tfl_build_ard(st, dir = d, output_id = "T-1", save = FALSE))
  plan <- suppressMessages(suppressWarnings(tfl_content_run(ro, ard, study = st)))
  expect_s3_class(plan, "table_plan")
})

test_that("SR0475 tfl_read_data_code() reads each dataset with the function of its file's format", {
  datasets <- data.frame(dataset = c("ADSL", "ADAE", "ADLB"),
                         path = c("data/adsl.rds", "data/adae.xpt", "data/adlb.sas7bdat"),
                         derive = NA)
  expect_true("adsl <- readRDS(\"data/adsl.rds\")" %in% tfl_read_data_code(datasets, "ADSL"))
  expect_true("adae <- haven::read_xpt(\"data/adae.xpt\")" %in% tfl_read_data_code(datasets, "ADAE"))
  expect_true("adlb <- haven::read_sas(\"data/adlb.sas7bdat\")" %in%
                tfl_read_data_code(datasets, "ADLB"))
})

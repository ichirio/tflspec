# A series' own R functions, called by a template's cards (tflspec#1096):
# read from R/ (parsed, never run) or an installed package's Rd, keyed by
# package and function, in scope for their own series' reports only,
# loaded by study_setup.R.  Fictional series and data only.

fns_src <- function() test_path("fixtures", "series-fns")

# a copy of a fixture series (and more) in a folder of series of its own
fns_series_dir <- function(series = "demo_v1", env = parent.frame(), r_dir = TRUE) {
  d <- withr::local_tempdir(.local_envir = env)
  for (s in series) file.copy(file.path(fns_src(), s), d, recursive = TRUE)
  if (!r_dir) for (s in series) unlink(file.path(d, s, "R"), recursive = TRUE)
  d
}

# a fictional study whose copy of demo_v1 has R/ (or not), with one report
# of demo_v1/demo_fig
fns_study <- function(r_dir = TRUE, env = parent.frame(), report = character()) {
  root <- withr::local_tempdir(.local_envir = env)
  d <- as_study(root)
  sd <- file.path(d, "spec", "series")
  dir.create(sd, recursive = TRUE, showWarnings = FALSE)
  file.copy(file.path(fns_src(), "demo_v1"), sd, recursive = TRUE)
  if (!r_dir) unlink(file.path(sd, "demo_v1", "R"), recursive = TRUE)
  # (a closed series, one a study (#1083): demo_v1 holds the styles its
  # template extends, copies of tflspec_v1's, and is the study's one series)
  for (f in c("page_standard.yml", "standard_figure.yml")) {
    file.copy(file.path(tfl_series_dir("tflspec_v1"), "templates", f), file.path(sd, "demo_v1", "templates"))
  }
  # (and, as a study's copy does, the part SPEC files, tflspec_v1's: SR0422)
  for (f in c("options.yml", "ard_methods.yml", "ard_statistics.yml", "code_templates.yml", "setup_code.yml")) {
    if (!file.exists(file.path(sd, "demo_v1", f))) file.copy(file.path(tfl_series_dir("tflspec_v1"), f), file.path(sd, "demo_v1"))
  }
  unlink(file.path(sd, "tflspec_v1"), recursive = TRUE)
  writeLines(c("id: F-DEMO", "label: a fictional figure", "kind: figure", "template:",
               "  name: demo_v1/demo_fig", report),
             file.path(d, "spec", "outputs", "F-DEMO.yml"))
  d
}

fns_write <- function(d, rel, lines) {
  f <- file.path(d, rel)
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  writeLines(lines, f)
  f
}

test_that("SR0546 SR0547 SR0548 tfl_series_read() gives the package and the entry: types from the section, the rest from the formals and @param", {
  s <- tfl_series_read("demo_v1", dir = fns_series_dir())
  expect_identical(s$package, "demoseries")
  expect_identical(names(s$functions), "demoseries::demo_curves")
  e <- s$functions[["demoseries::demo_curves"]]
  expect_identical(e$package, "demoseries")
  expect_identical(e$stage, "mapping")
  expect_identical(e$args$strata$type, "column")
  expect_identical(e$args$risktable$type, "logical")
  # (names and defaults: the formals; descriptions: @param)
  expect_identical(e$formals, c("strata", "risktable", "linewidth"))
  expect_identical(e$required, "strata")
  expect_identical(e$formal_defaults, list(risktable = TRUE, linewidth = 0.5))
  expect_identical(e$args$risktable$description, "Whether the risk table is shown under the curves.")
  expect_identical(e$args$linewidth$description, "The curves' line width.")
  expect_identical(e$data_args, "data")
  # (tflspec_v1 brings samples of series functions, package tflspecv1)
  expect_identical(tfl_series_read("tflspec_v1")$package, "tflspecv1")
  expect_true("tflspecv1::sample_dm_table" %in% names(tfl_series_read("tflspec_v1")$functions))
})

test_that("the file is parsed, never run", {
  d <- fns_series_dir()
  fns_write(d, "demo_v1/R/demo_curves.R",
            c("#' @section tflspec:", "#' ```yaml", "#' stage: mapping", "#' ```",
              "demo_curves <- function(data, n = stop(\"never run\")) stop(\"never run\")"))
  e <- tfl_series_read("demo_v1", dir = d)$functions[["demoseries::demo_curves"]]
  expect_identical(e$formals, "n")
})

# a wrong file's words, by its name (#1618: its stop does not end the read)
fns_wrong <- function(d, nm = "demo_curves") attr(tfl_series_read("demo_v1", dir = d)$functions, "wrong")[[nm]]

test_that("each read stop names what to write", {
  d <- fns_series_dir()
  # R/ with no package:
  writeLines(c("name: demo_v1"), file.path(d, "demo_v1", "series.yml"))
  expect_error(tfl_series_read("demo_v1", dir = d), "gives no `package:`")
  # a DESCRIPTION that says another package
  d <- fns_series_dir()
  writeLines(c("Package: elsewhere", "Version: 0.0.1"), file.path(d, "demo_v1", "DESCRIPTION"))
  expect_error(tfl_series_read("demo_v1", dir = d), "says Package: elsewhere")
  # two functions in one file; other code at the top level
  d <- fns_series_dir()
  fns_write(d, "demo_v1/R/demo_curves.R", c("demo_curves <- function(data) data",
                                            "other <- function(data) data"))
  expect_match(fns_wrong(d), "defines 2 functions")
  fns_write(d, "demo_v1/R/demo_curves.R", c("library(ggplot2)", "demo_curves <- function(data) data"))
  expect_match(fns_wrong(d), "other code at its top level")
  # a file named otherwise than its function
  fns_write(d, "demo_v1/R/demo_curves.R", "curves <- function(data) data")
  expect_match(fns_wrong(d), "named after its function")
  # a name of tflspec's dictionary or exports
  d <- fns_series_dir()
  fns_write(d, "demo_v1/R/plan_cells.R", "plan_cells <- function(x) x")
  expect_error(tfl_series_read("demo_v1", dir = d), "`plan_cells\\(\\)` has the name of one of tflspec's functions; rename it")
  # an argument the formals do not have; a type that is no type
  d <- fns_series_dir()
  fns_write(d, "demo_v1/R/demo_curves.R",
            c("#' @section tflspec:", "#' ```yaml", "#' args:", "#'   strat: {type: column}", "#' ```",
              "demo_curves <- function(data, strata) data"))
  expect_match(fns_wrong(d), "`strat` is not an argument of demo_curves\\(\\)")
  fns_write(d, "demo_v1/R/demo_curves.R",
            c("#' @section tflspec:", "#' ```yaml", "#' lable: x", "#' ```",
              "demo_curves <- function(data, strata) data"))
  expect_match(fns_wrong(d), "a key a function's entry does not take: `lable`")
})

test_that("a template's analysis row that writes a key tflspec reads, a formal of its series method, stops in the ARD code; args: gives it (#1103)", {
  d <- fns_study()
  fns_write(d, "spec/series/demo_v1/R/demo_ard.R",
            c("#' @section tflspec:", "#' ```yaml", "#' stage: mapping", "#' ```",
              "demo_ard <- function(data, variables, conditions = NULL, statistics = c(\"n\", \"N\")) data"))
  file.copy(file.path(tfl_series_dir("tflspec_v1"), "templates", "style_table.yml"),
            file.path(d, "spec", "series", "demo_v1", "templates"))
  # (the value the table look reads from its series)
  sy <- file.path(d, "spec", "series", "demo_v1", "series.yml")
  writeLines(sub("^values:$", "values:\n  count_cell: \"{n} ({p:.1f%})\"", readLines(sy)), sy)
  tpl <- function(row) {
    fns_write(d, "spec/series/demo_v1/templates/demo_ard.yml",
              c("name: demo_ard", "label: Demo ARD", "extends: [page_standard, style_table]",
                "data:", "  - id: adsl_sub", "    from: ADSL",
                "analysis:", "  - id: A1", "    method: demo_ard", "    data: adsl_sub",
                "    variables: [AGE]", row))
    writeLines(c("id: T-DEMO", "label: a fictional table", "kind: table", "template:",
                 "  name: demo_v1/demo_ard"), file.path(d, "spec", "outputs", "T-DEMO.yml"))
    tfl_ard_code(tfl_read_study_spec(d), output_id = "T-DEMO", save = FALSE, part = "body")
  }
  # (a key at the row's top level, meant for the function)
  expect_error(tpl("    statistics: [n]"),
               "T-DEMO: analysis row A1: `statistics` is read by tflspec itself [(]it keeps the statistics of the result[)] and never reaches demo_ard[(][)]; to give it to demo_ard[(][)], write it under `args:`[.]")
  # (the same under args: reaches the function's call)
  code <- paste(tpl("    args: !r statistics = c(\"n\")"), collapse = "
")
  expect_match(code, "statistics = c(\"n\")", fixed = TRUE)
  # (the formals the row does not write at its top level: no stop)
  expect_no_error(tpl("    label: L"))
})

test_that(".ard_row_keys_own: the row keys the writer reads itself, not the ones it passes to the call", {
  expect_true(all(c("conditions", "post", "missing_row", "missing_label", "statistics") %in%
                    .ard_row_keys_own))
  expect_false(any(.ard_row_keys_passed %in% .ard_row_keys_own))
  expect_true(all(.ard_row_keys_own %in% .yaml_known_keys$analysis))
  # the writer's call: its arguments are the passed keys and the row's args, never an own key
  r <- .normalize_ard_sheet(data.frame(
    output_id = "T1", analysis_id = "a1", method = "mypkg::my_fn", by = "TRTA",
    variables = "AGE", strata = "SEX", denominator = "N", statistics = "n", post = "x()",
    overall = "true", missing_row = "true", missing_label = "Missing", formats = "n=1",
    args = "extra = 1"), "analyses")
  node <- .analysis_node(r, tfl_ard_methods(), "USUBJID", function(arg) arg %in% "extra",
                         den = "den")
  expect_true(all(c("by", "variables", "strata", "denominator") %in% names(node$args)))
  expect_false(any(names(node$args) %in% .ard_row_keys_own))
})

test_that("a function with no tflspec section is no entry, and a card that calls it stops", {
  d <- fns_series_dir()
  fns_write(d, "demo_v1/R/demo_curves.R", c("#' Curves", "demo_curves <- function(data) data"))
  fns <- tfl_series_read("demo_v1", dir = d)$functions
  expect_length(fns, 0L)
  expect_identical(attr(fns, "undefined"), "demo_curves")
  expect_error(tflspec:::.with_series_fns_value(fns, tfl_schema("demo_curves")),
               "has no function definition")
})

test_that("SR0285 its own series' reports see the function; others do not", {
  d <- fns_study()
  st <- tfl_read_study_spec(d)
  o <- tfl_read_output(file.path(d, "spec", "outputs", "F-DEMO.yml"))
  r <- tfl_resolve_output(o, st)
  expect_true(inherits(r, "tfl_output"))
  # (out of a report's scope, and in another series' report's, no such function)
  expect_null(tfl_schema("demo_curves"))
  tl <- tfl_output("T-1", "table", template = list(name = "tflspec_v1/t_summary"))
  expect_null(tflspec:::.with_series_fns(tl, tfl_schema("demo_curves"), study_dir = d))
  expect_identical(tflspec:::.with_series_fns(r, tfl_schema("demo_curves"))$package, "demoseries")
  # a card's argument of the wrong type: the normal check
  bad <- tflspec:::.with_series_fns(r, tfl_schema_check(
    tfl_item("demo_curves", list(strata = "TRT01A", risktable = "maybe"))))
  expect_true(any(bad$arg == "risktable" & bad$level == "error"))
})

test_that("SR0504 tfl_with_series_fns(): a report's series functions in tfl_arg_defs() and tfl_schema()", {
  d <- fns_study()
  o <- tfl_read_output(file.path(d, "spec", "outputs", "F-DEMO.yml"))
  a <- tfl_with_series_fns(o, tfl_arg_defs(fn = "demo_curves"), study = d)
  expect_true(all(c("strata", "risktable") %in% a$name))
  expect_true("demo_curves" %in% names(tfl_with_series_fns(o, tfl_schema(), study = d)))
  expect_false("demo_curves" %in% names(tfl_schema()))
  # (the study as read, too; its value is the code's)
  expect_identical(tfl_with_series_fns(o, 1 + 1, study = tfl_read_study_spec(d)), 2)
})

test_that("SR0297 tfl_series_read() gives r_dir, the R/ folder read, or NA", {
  s <- tfl_series_read("demo_v1", dir = fns_series_dir())
  expect_identical(basename(s$r_dir), "R")
  expect_true(dir.exists(s$r_dir))
  expect_identical(basename(tfl_series_read("tflspec_v1")$r_dir), "R")
  expect_identical(tfl_series_read("demo_v1", dir = fns_series_dir(r_dir = FALSE))$r_dir, NA_character_)
})

test_that("a figure function's @param text is not replaced by ggplot2's help", {
  d <- fns_study()
  o <- tfl_read_output(file.path(d, "spec", "outputs", "F-DEMO.yml"))
  e <- tfl_with_series_fns(o, tfl_schema("demo_curves"), study = d)
  expect_identical(e$args$linewidth$description, "The curves' line width.")
  expect_identical(e$args$risktable$description, "Whether the risk table is shown under the curves.")
})

test_that("SR0293 SR0294 SR0297 the program calls it bare; study_setup.R sources the copy's R/, or attaches the package", {
  d <- fns_study()
  st <- tfl_read_study_spec(d)
  o <- tfl_read_output(file.path(d, "spec", "outputs", "F-DEMO.yml"))
  code <- paste(tfl_content_code(tfl_resolve_output(o, st), study = st), collapse = "\n")
  expect_match(code, "content <- demo_curves(", fixed = TRUE)
  expect_false(grepl("demoseries::", code, fixed = TRUE))
  setup <- tfl_setup_program("study_setup", study = st)
  loop <- "for (.tfl_f in sort(list.files(file.path(path_spec, \"series\", \"demo_v1\", \"R\"), \"[.][Rr]$\", full.names = TRUE))) {"
  expect_true(loop %in% setup)
  # (the fingerprint has the R files)
  rr <- paste(setup, collapse = "\n")
  expect_match(rr, "\"programs/study_user.R\",\n      sort(list.files(file.path(path_spec, \"series\", \"demo_v1\", \"R\")",
               fixed = TRUE)
  # a copy with no R/: the installed package
  d2 <- fns_study(r_dir = FALSE)
  setup2 <- tfl_setup_program("study_setup", study = tfl_read_study_spec(d2))
  expect_true("library(demoseries)" %in% setup2)
  expect_false(any(grepl("series\", \"demo_v1\", \"R\"", setup2, fixed = TRUE)))
  # (none asked for: as before)
  none <- tfl_setup_program("study_setup", study = st, series_fns = character())
  expect_false(any(grepl("the series' own functions|path_spec, \"series\"", none)))
})

test_that("a copy with no R/ whose source has R/ stops with the recopy hint, not library()", {
  d <- fns_study(r_dir = FALSE)
  st <- tfl_read_study_spec(d)
  # (demo_v1's source found, its R/ there: the copy is older than the series)
  withr::local_options(tflspec.series_dir = fns_series_dir())
  expect_error(tfl_setup_program("study_setup", study = st),
               "copy of series demo_v1 has no R/ folder.*tfl_copy_templates[(].*series = \"demo_v1\"[)]")
  # (a source with no R/ either, as an installed package's series: library())
  withr::local_options(tflspec.series_dir = fns_series_dir(r_dir = FALSE))
  expect_true("library(demoseries)" %in% tfl_setup_program("study_setup", study = st))
})

test_that("SR0871 tfl_content_run() runs a report's content with its series' functions in scope", {
  skip_if_not_installed("ggplot2")
  d <- fns_study()
  st <- tfl_read_study_spec(d)
  o <- tfl_resolve_output(tfl_read_output(file.path(d, "spec", "outputs", "F-DEMO.yml")), st)
  # (the function as study_setup.R makes it: sourced where the program runs)
  source(file.path(d, "spec", "series", "demo_v1", "R", "demo_curves.R"), local = globalenv())
  withr::defer(rm("demo_curves", envir = globalenv()))
  # (adtte_sub, the records joined to the analysis set, given as made: the
  # fictional study has no ADaM files for its subjects)
  p <- suppressMessages(suppressWarnings(tfl_content_run(o, list(adtte = adtte, adtte_sub = adtte),
                                                         study = st)))
  expect_s3_class(p, "ggplot")
  expect_true(any(vapply(p$layers, function(l) inherits(l$stat, "StatEcdf"), NA)))
})

test_that("two series a study loads with one function name stop, naming both packages", {
  d <- fns_study()
  file.copy(file.path(fns_src(), "other_v1"), file.path(d, "spec", "series"), recursive = TRUE)
  expect_error(tfl_setup_program("study_setup", study = tfl_read_study_spec(d)),
               "Two series define `demo_curves\\(\\)`: package demoseries and package otherseries")
})

test_that("the installed route: an Rd's tflspec section and arguments", {
  rd_txt <- c(
    "\\name{demo_curves}", "\\alias{demo_curves}", "\\title{Curves}",
    "\\usage{demo_curves(data, strata, risktable = TRUE)}",
    "\\arguments{", "\\item{data}{The rows.}", "\\item{strata}{The grouping variable.}",
    "\\item{risktable}{Whether the risk table\nis shown.}", "}",
    "\\description{Curves.}",
    "\\section{tflspec}{",
    "\\if{html}{\\out{<div class=\"sourceCode yaml\">}}\\preformatted{stage: mapping",
    "figure: plot",
    "args:",
    "  strata: {type: column}",
    "}\\if{html}{\\out{</div>}}",
    "}")
  f <- withr::local_tempfile(fileext = ".Rd")
  writeLines(rd_txt, f)
  rd <- tools::parse_Rd(f)
  ns <- new.env()
  assign("demo_curves", function(data, strata, risktable = TRUE) NULL, envir = ns)
  one <- tflspec:::.series_fn_from_rd(rd, "demoseries", ns, "test")
  expect_identical(one$name, "demo_curves")
  expect_identical(one$entry$args$strata$type, "column")
  expect_identical(one$entry$args$risktable$description, "Whether the risk table is shown.")
  expect_identical(one$entry$formals, c("strata", "risktable"))
  expect_identical(one$entry$package, "demoseries")
})

test_that("a series' R file with a `pkg::fn()` call at top level stops with the written message", {
  d <- withr::local_tempdir()
  f <- file.path(d, "km_curves.R")
  writeLines(c("km_curves <- function(x) x", "utils::globalVariables(\"x\")"), f)
  e <- tryCatch(tflspec:::.series_fn_file(f, "demoseries", "demo_v1", "tfl_x()"), error = identity)
  expect_s3_class(e, "error")
  expect_match(conditionMessage(e), "a series' R file holds one function", fixed = TRUE)
  expect_match(conditionMessage(e), "it has other code at its top level", fixed = TRUE)
  # (`=` is a definition too)
  writeLines("km_curves = function(x) x", f)
  expect_identical(tflspec:::.series_fn_file(f, "demoseries", "demo_v1", "tfl_x()")$name, "km_curves")
})

# a series copy with three files, the second with two functions (#1618)
fns_three <- function(d) {
  desc <- function(nm) c("#' @section tflspec:", "#' ```yaml", "#' label: {en: Fictional}", "#' ```",
                         sprintf("%s <- function(data) data", nm))
  fns_write(d, "demo_v1/R/alpha_fn.R", desc("alpha_fn"))
  fns_write(d, "demo_v1/R/beta_fn.R", c(desc("beta_fn"), "beta_two <- function(x) x"))
  fns_write(d, "demo_v1/R/gamma_fn.R", desc("gamma_fn"))
}

test_that("SR1555 #1618 a wrong file does not end the read: the other files' functions stay known, its words come when asked", {
  d <- fns_series_dir()
  fns_three(d)
  fns <- tfl_series_read("demo_v1", dir = d)$functions
  expect_true(all(c("demoseries::alpha_fn", "demoseries::gamma_fn", "demoseries::demo_curves") %in% names(fns)))
  expect_false("demoseries::beta_fn" %in% names(fns))
  expect_identical(names(attr(fns, "wrong")), "beta_fn")
  expect_match(attr(fns, "wrong")[["beta_fn"]], "defines 2 functions")
  expect_true("beta_fn" %in% attr(fns, "undefined"))
  # (the right ones work as cards; the wrong one stops with its own words)
  expect_error(tflspec:::.with_series_fns_value(fns, tflspec:::.series_fn_entry_in_context("beta_fn")),
               "defines 2 functions")
  expect_false(is.null(tflspec:::.with_series_fns_value(fns, tflspec:::.series_fn_entry_in_context("gamma_fn"))))
  # (a file that does not read as R; a name that is not the file's)
  fns_write(d, "demo_v1/R/gamma_fn.R", "gamma_fn <- function(")
  fns_write(d, "demo_v1/R/alpha_fn.R", "other <- function(x) x")
  fns <- tfl_series_read("demo_v1", dir = d)$functions
  expect_setequal(names(attr(fns, "wrong")), c("alpha_fn", "beta_fn", "gamma_fn"))
  expect_match(attr(fns, "wrong")[["gamma_fn"]], "does not read as R")
  expect_match(attr(fns, "wrong")[["alpha_fn"]], "named after its function")
})

test_that("SR1555 #1618 tfl_check_spec() gives one error row a wrong file, also when no report uses it", {
  d <- fns_study()
  fns_three(file.path(d, "spec", "series"))
  r <- tfl_check_spec(d, adam = FALSE)
  k <- r[grepl("^series/demo_v1/R/", r$item), , drop = FALSE]
  expect_identical(k$item, "series/demo_v1/R/beta_fn.R")
  expect_identical(k$level, "error")
  expect_identical(k$part, "file")
  expect_match(k$message, "defines 2 functions")
  # (a right series: no such row)
  d2 <- fns_study()
  expect_false(any(grepl("^series/demo_v1/R/", tfl_check_spec(d2, adam = FALSE)$item)))
})

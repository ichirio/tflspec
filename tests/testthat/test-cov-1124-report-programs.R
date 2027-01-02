# Branches of R/report_programs.R (tfl_report_program(), tfl_ard_program(),
# G5-1c) that no other test reaches: values given as functions, the paths
# and the attached packages, a table of records, a template listing, a
# report's own code next to a design, the TODOs, the arguments.  The
# reports are the golden fixtures' (fixtures/programs-family/), changed
# here and there.  Fictional data only.

rpc_fx <- function(...) test_path("fixtures", "programs-family", ...)

# a fixture study's values, its spec reading from the fixture's study folder
rpc_inputs <- function(study) {
  x <- fx_inputs(rpc_fx("in", paste0(study, ".rds")))
  if (!is.null(x$study) && isTRUE(x$study_dir)) x$study$dir <- rpc_fx("study", study)
  x
}

# one report's program (or its data part) with the study's values
rpc_program <- function(x, r, part = "program", standards = x$standards, shared = x$shared, ...) {
  tfl_report_program(r, study = x$study, shared = shared, standards = standards,
                     attached = x$attached, layout = x$layout, date = x$date,
                     generator = "tflspec 0.0.0", part = part, ...)
}

# the code templates of the company without one of them
rpc_without_template <- function(x, name) {
  s <- x$standards
  ct <- s$code_templates
  s$code_templates <- ct[ct$name != name, , drop = FALSE]
  s
}

# a report of the sample study whose records are its data (a table of
# records: `data: {source: dataset}`)
rpc_records_table <- function(x) {
  r <- x$reports[["T-14-1-1"]]
  r$spec_output$data <- list(source = "dataset", dataset = "ADSL", population = "SAF")
  r
}

# the sample study's listing, made from a template (planned like a table of
# records)
rpc_template_listing <- function(x) {
  r <- x$reports[["L-16-2-7"]]
  r$template_listing <- TRUE
  r
}

# ---- the values and the helpers ----------------------------------------------

test_that("a shared value given as a function is called when the program needs it", {
  x <- rpc_inputs("sheets")
  id <- names(x$reports)[vapply(x$reports, function(v) identical(v$type, "table"), NA)][1L]
  want <- rpc_program(x, x$reports[[id]])
  called <- 0L
  sh <- x$shared
  sh$sheets <- function() {
    called <<- called + 1L
    x$shared$sheets
  }
  expect_identical(rpc_program(x, x$reports[[id]], shared = sh), want)
  expect_gt(called, 0L)
  # (a value as it is, and the error making it gave)
  expect_identical(.rp_value(2L), 2L)
  expect_error(.rp_value(simpleError("the sheets do not hold")), "the sheets do not hold")
})

test_that("a path under none of the folders' variables is written as it is", {
  withr::local_options(tflspec.paths = c(path_adam = "data/adam"))
  expect_identical(.rp_path_lit("elsewhere/adsl.rds"), "\"elsewhere/adsl.rds\"")
  expect_identical(.rp_path_lit("data/adam/adsl.rds"), "file.path(path_adam, \"adsl.rds\")")
})

test_that("code that does not parse keeps its pkg:: prefixes", {
  withr::local_options(tflspec.attached = "dplyr")
  bad <- "dplyr::filter(adsl, (("
  expect_identical(.rp_drop_attached(bad), bad)
  expect_identical(.rp_drop_attached("x <- dplyr::filter(adsl)"), "x <- filter(adsl)")
})

test_that("an RTF not named after the report is written by its own path", {
  expect_identical(.rp_report_path_code("output/tfl/other.rtf", "T-1"), "\"output/tfl/other.rtf\"")
  expect_identical(.rp_report_path_code("output/tfl/T-1.rtf", "T-1"),
                   "file.path(\"output/tfl\", paste0(report_id, \".rtf\"))")
})

test_that("a figure's size in words: fit to the body, or its own size on one side", {
  fit <- list(width_in = 9, height_in = 5, mode = c(width = "fit", height = "fit"))
  mixed <- list(width_in = 9, height_in = 5, mode = c(width = "fit", height = "native"))
  expect_identical(.rp_fig_size_words(fit), "9 x 5 in (the page's body)")
  expect_identical(.rp_fig_size_words(mixed), "9 x 5 in")
})

test_that("a listing's normalization is not a table's built-in one", {
  ctx <- list(report = list(type = "listing", steps = list(data = NA, content = NA)))
  expect_false(.rp_table_norm_builtin(ctx))
})

# ---- a table --------------------------------------------------------------------

test_that("a table with no table_data template gets a TODO that stops", {
  x <- rpc_inputs("sample")
  code <- rpc_program(x, x$reports[["T-14-1-1"]], part = "data",
                      standards = rpc_without_template(x, "table_data"))
  expect_true(any(code == "# TODO: build the ARD, e.g."))
  expect_true(any(grepl("ard_stack(adsl", code, fixed = TRUE)))
  expect_true(any(grepl("data part of T-14-1-1.R is still to be written", code, fixed = TRUE)))
  # (todo = FALSE: nothing)
  expect_null(rpc_program(x, x$reports[["T-14-1-1"]], part = "data", todo = FALSE,
                          standards = rpc_without_template(x, "table_data")))
})

test_that("a table nobody has defined yet stops as not defined, and names no ARD program (tflplanner#1634)", {
  x <- rpc_inputs("sample")
  r <- x$reports[["T-14-1-1"]]
  has <- paste(rpc_program(x, r, part = "data"), collapse = "\n")
  expect_match(has, "run programs/ard/T-14-1-1.R first", fixed = TRUE)
  # the same report with no analyses in the study's ARD definition
  none <- x$shared
  none$ard$analyses <- none$ard$analyses[!none$ard$analyses$output_id %in% r$id, , drop = FALSE]
  r$output$ard <- r$spec_output$ard <- NULL
  code <- paste(rpc_program(x, r, part = "data", shared = none), collapse = "\n")
  expect_match(code, "the data part of T-14-1-1.R is still to be written", fixed = TRUE)
  expect_no_match(code, "programs/ard", fixed = TRUE)
  # a table of records reads its records, and no ARD that is not there
  recs <- rpc_records_table(x)
  recs$spec_output$ard <- recs$output$ard <- NULL
  both <- paste(rpc_program(x, recs, part = "data", shared = none), collapse = "\n")
  expect_match(both, "# the report's records", fixed = TRUE)
  expect_no_match(both, "report/T-14-1-1.rds", fixed = TRUE)
  # a template that makes its ARD another way is code enough
  s <- x$standards
  s$code_templates$code[s$code_templates$name == "table_data"] <- "ard <- my_ard(\"{OUTPUT_ID}\")"
  own <- paste(rpc_program(x, r, part = "data", shared = none, standards = s), collapse = "\n")
  expect_match(own, "my_ard(\"T-14-1-1\")", fixed = TRUE)
  expect_no_match(own, "still to be written", fixed = TRUE)
})

test_that("a report's ARD of its own name replaces `ard` in the table_data template", {
  x <- rpc_inputs("sample")
  r <- x$reports[["T-14-1-1"]]
  r$ard_object <- "ard_t1"
  code <- rpc_program(x, r, part = "data")
  expect_true(any(grepl("(^|\\n)ard_t1 <- readRDS", code)))
  expect_false(any(grepl("(^|\\n)ard <- readRDS", code)))
})

test_that("a table_data template that makes `data` is not normalized in the plan", {
  x <- rpc_inputs("sample")
  s <- x$standards
  s$code_templates$code[s$code_templates$name == "table_data"] <- "data <- readRDS(\"{ARD}\")"
  code <- rpc_program(x, x$reports[["T-14-1-1"]], standards = s)
  expect_true(any(grepl("this report's normalized ARD", code, fixed = TRUE)))
  expect_false(.rp_table_norm_builtin(list(report = x$reports[["T-14-1-1"]], standards = s,
                                           shared = x$shared, layout = x$layout)))
})

test_that("a Rework that leaves no `data` makes the report part a stop()", {
  x <- rpc_inputs("sample")
  r <- x$reports[["T-14-1-1"]]
  r$process <- "x <- 1"
  code <- rpc_program(x, r)
  expect_true(any(grepl("the data.steps leave no `data`", code, fixed = TRUE)))
})

test_that("a Rework that keeps `data` writes no bare TRUE line (tflplanner#876)", {
  x <- rpc_inputs("sample")
  r <- x$reports[["T-14-1-1"]]
  r$process <- "data <- data"
  code <- paste(rpc_program(x, r), collapse = "\n")
  expect_false(grepl("(^|\\n)[[:space:]]*(TRUE|FALSE)[[:space:]]*(\\n|$)", code))
  expect_false(grepl("leave no `data`", code, fixed = TRUE))
})

test_that("a Rework with no table sheets is normalized with normalize_ard()'s defaults", {
  x <- rpc_inputs("edited")
  id <- "T-14-0-1"
  sh <- x$shared
  sh$table_sheets <- NULL
  sh$ard_spec <- NULL
  code <- rpc_program(x, x$reports[[id]], part = "data", shared = sh)
  expect_true(any(code == "data <- ard |> normalize_ard()"))
})

test_that("a Rework's normalization on the sheets: one short step on one line, more on several", {
  x <- rpc_inputs("edited")
  ctx <- list(report = x$reports[["T-14-0-1"]], shared = x$shared)
  local_mocked_bindings(tfl_table_code = function(...) {
    c("plan <- ard |>", "  normalize_ard(stat_labels = FALSE) |>", "  table_plan(x)")
  })
  expect_identical(.rp_rework_normalize_sheets(ctx),
                   "data <- ard |> normalize_ard(stat_labels = FALSE)")
  local_mocked_bindings(tfl_table_code = function(...) {
    c("plan <- ard |>", "  normalize_ard() |>", "  relevel_ard(TRT01A = c(\"A\", \"B\")) |>",
      "  table_plan(x)")
  })
  expect_identical(.rp_rework_normalize_sheets(ctx),
                   c("data <- ard |>", "  normalize_ard() |>",
                     "  relevel_ard(TRT01A = c(\"A\", \"B\"))"))
})

test_that("a table of records: its records as `data`, then its ARD", {
  x <- rpc_inputs("sample")
  r <- rpc_records_table(x)
  data <- rpc_program(x, r, part = "data")
  expect_true(any(data == "# the report's records"))
  expect_true(any(data == "# its ARD (the parts' rows)"))
  expect_true(any(grepl("^data <- adsl_sub", data)))
  code <- rpc_program(x, r)
  expect_true(any(startsWith(code, "# ---- data: this report's records and ARD")))
})

test_that("a table whose content is its own code: the ARD made, then the code", {
  x <- rpc_inputs("sample")
  r <- x$reports[["T-14-1-1"]]
  r$steps$content <- "content <- report_content(1)"
  code <- rpc_program(x, r)
  expect_true(any(startsWith(code, "# ---- data: this report's normalized ARD")))
  expect_true(any(startsWith(code, "# ---- content: your code")))
  expect_true(any(grepl("(^|\\n)ard <- readRDS", code)))
})

test_that("a table of records whose content is its own code: records, then the ARD", {
  x <- rpc_inputs("sample")
  r <- rpc_records_table(x)
  r$steps$content <- "content <- report_content(1)"
  code <- rpc_program(x, r)
  at <- function(p) which(startsWith(code, p))[1L]
  expect_lt(at("# ---- data: this report's records"), at("# ---- data: this report's normalized ARD"))
  expect_lt(at("# ---- data: this report's normalized ARD"), at("# ---- content: your code"))
})

test_that("a table with no table_data template and its own content code: the ARD is a TODO", {
  x <- rpc_inputs("sample")
  r <- x$reports[["T-14-1-1"]]
  r$steps$content <- "content <- report_content(1)"
  code <- rpc_program(x, r, standards = rpc_without_template(x, "table_data"))
  expect_true(any(grepl("the ARD of T-14-1-1.R is still to be written", code, fixed = TRUE)))
})

# ---- a listing ------------------------------------------------------------------

test_that("a listing of the listing sheets takes its Rework", {
  x <- rpc_inputs("sample")
  r <- x$reports[["L-16-2-7"]]
  r$process <- "data <- head(data, 5)"
  code <- rpc_program(x, r, part = "data")
  expect_true(any(grepl("head(data, 5)", code, fixed = TRUE)))
})

test_that("a template listing: its records as `data`, its Rework after them, its plan", {
  x <- rpc_inputs("sample")
  r <- rpc_template_listing(x)
  r$process <- "data <- head(data, 5)"
  data <- rpc_program(x, r, part = "data")
  expect_true(any(data == "# the listing's records"))
  expect_true(any(data == "# its rework"))
  code <- rpc_program(x, r)
  expect_true(any(startsWith(code, "# ---- data: the listing's records")))
  # (a listing of the listing sheets: its pages)
  expect_true(any(startsWith(rpc_program(x, x$reports[["L-16-2-7"]]), "# ---- data: the listing's pages")))
  expect_true(any(startsWith(code, "# the listing, as spec/outputs/L-16-2-7.yml defines it")))
})

test_that("a template listing with no Rework: its records only", {
  x <- rpc_inputs("sample")
  data <- rpc_program(x, rpc_template_listing(x), part = "data")
  expect_true(any(data == "# the listing's records"))
  expect_false(any(data == "# its rework"))
})

test_that("a template listing whose definition does not hold: the data part says so", {
  x <- rpc_inputs("sample")
  r <- rpc_template_listing(x)
  r$spec_output$template <- list(name = "no_such_template")
  data <- rpc_program(x, r, part = "data")
  expect_true(any(data == "# the listing's definition does not hold: see the report part"))
})

test_that("a listing whose content is its own code: its data from the listing sheets", {
  x <- rpc_inputs("sample")
  r <- x$reports[["L-16-2-7"]]
  r$steps$content <- "content <- as_rtftables(data)"
  code <- rpc_program(x, r)
  expect_true(any(startsWith(code, "# ---- data: the listing's data")))
  expect_true(any(startsWith(code, "# ---- content: your code")))
})

test_that("a listing of no listing rows whose content is its own code: its datasets read", {
  x <- rpc_inputs("sample")
  r <- x$reports[["L-16-2-7"]]
  r$steps$content <- "content <- as_rtftables(adae)"
  r$listing <- NULL
  r$datasets <- "ADAE"
  code <- rpc_program(x, r)
  expect_true(any(code == "# the report's data: ADAE (data catalog)"))
})

# ---- a figure -------------------------------------------------------------------

test_that("a figure with no design and no figure_plot template: a TODO plot", {
  x <- rpc_inputs("edited")
  code <- rpc_program(x, x$reports[["F-94"]], part = "data",
                      standards = rpc_without_template(x, "figure_plot"))
  expect_true(any(code == "# TODO: the plot, e.g."))
  expect_true(any(grepl("the plot of F-94.R is still to be written", code, fixed = TRUE)))
  # (with the company's figure_plot: its lines, no TODO of tflspec's)
  code <- rpc_program(x, x$reports[["F-94"]], part = "data")
  expect_false(any(code == "# TODO: the plot, e.g."))
})

test_that("a figure's key with no ARD source writes no ARD lines", {
  x <- rpc_inputs("edited")
  r <- x$reports[["F-9"]]
  r$ard_source <- list(kind = "none")
  code <- rpc_program(x, r)
  expect_false(any(grepl("ard_fingerprint(", code, fixed = TRUE)))
  expect_true(any(grepl("record_report(report_id)", code, fixed = TRUE)))
})

# ---- the program, its arguments ---------------------------------------------------

test_that("a description that is not one string is left out of the banner", {
  x <- rpc_inputs("sample")
  r <- x$reports[["T-14-1-1"]]
  r$description <- c("one", "two")
  expect_false(any(grepl("Description:", rpc_program(x, r), fixed = TRUE)))
  r$description <- NA_character_
  expect_false(any(grepl("Description:", rpc_program(x, r), fixed = TRUE)))
})

test_that("the report part's content is the plan for a table, `content` for a listing, when not given", {
  x <- rpc_inputs("sample")
  r <- x$reports[["T-14-1-1"]]
  ctx <- list(report = utils::modifyList(r, list(ard_source = list(kind = "none"))),
              study = x$study, shared = x$shared, standards = x$standards, layout = x$layout)
  code <- .with_code_context(.rp_report_code_lines(ctx, TRUE),
                             .rp_context(x$attached, TRUE, NULL, x$layout))
  expect_identical(code, .with_code_context(.rp_report_code_lines(ctx, TRUE, "plan"),
                                            .rp_context(x$attached, TRUE, NULL, x$layout)))
  ctx$report <- x$reports[["L-16-2-7"]]
  code <- .with_code_context(.rp_report_code_lines(ctx, FALSE),
                             .rp_context(x$attached, TRUE, NULL, x$layout))
  expect_true(any(grepl("content", code, fixed = TRUE)))
})

test_that("SR0878 the template series' folders reach the code context", {
  d <- withr_tempdir()
  expect_identical(.rp_context(character(), FALSE, d, tfl_study_layout()), list(series_dir = d))
  x <- rpc_inputs("sample")
  code <- rpc_program(x, x$reports[["T-14-1-1"]], series_dir = d)
  expect_true(any(startsWith(code, "#  Program    :")))
})

test_that("`shared` that is not a list stops", {
  expect_error(tfl_report_program(list(id = "T-1", type = "table", program = "T-1.R"),
                                  shared = "x"),
               "`shared` is a list of the study's values")
})

test_that("an ARD program's banner names the report's own ARD file; the study key `output` stops", {
  x <- list(
    datasets = data.frame(dataset = "ADSL", path = "data/adam/adsl.rds"),
    populations = data.frame(population_id = "SAF", dataset = "ADSL", where = "SAFFL == \"Y\""),
    analyses = data.frame(output_id = "T 1", analysis_id = "AGE", method = "continuous",
                          population_id = "SAF", by = "TRT01A", variables = "AGE"))
  sp <- tfl_ard_spec(x)
  code <- tfl_ard_program(sp, "T 1", date = as.Date("2026-01-01"))
  expect_true(any(grepl("T 1 -> output/ard/report/T_1.rds", code, fixed = TRUE)))
  # (blank: not written)
  x$study <- data.frame(key = "output", value = NA_character_)
  expect_s3_class(tfl_ard_spec(x), "tfl_ard_spec")
  x$study <- data.frame(key = "output", value = "out/study_ard.rds")
  expect_error(tfl_ard_spec(x), "the study key `output` is retired: the place of the ARD is fixed",
               fixed = TRUE)
})

# ---- the programs of a study: what each is, where it reads and writes --------

rpc_text <- function(code) paste(code, collapse = "\n")

test_that("SR0449 one function for each kind of program; part = \"data\" gives only the data part of the report's", {
  x <- rpc_inputs("sample")
  r <- x$reports[["T-14-1-1"]]
  whole <- rpc_text(rpc_program(x, r))
  data <- rpc_text(rpc_program(x, r, part = "data"))
  expect_true(nzchar(data))
  expect_lt(nchar(data), nchar(whole))
  expect_true(grepl(data, whole, fixed = TRUE))
  # the report's program, the study ARD program and the setup are three functions
  expect_match(whole, "Program    : programs/tfl/T-14-1-1.R", fixed = TRUE)
  ard <- rpc_text(tfl_ard_program(x$ard$spec, "T-14-1-1", date = x$date))
  expect_match(ard, "Program    : programs/ard/T-14-1-1.R", fixed = TRUE)
  expect_false(identical(ard, whole))
  expect_true(is.function(tfl_setup_program))
  expect_error(tfl_setup_program("batch"), "`file` is one of study_setup")
})

test_that("SR0880 SR0450 SR0452 the study ARD program writes the report's ARD under its id, the report's program reads that file", {
  x <- rpc_inputs("sample")
  id <- "T-14-1-1"
  expect_true(id %in% x$ard$ids)
  file <- file.path(tfl_study_layout()[["ard"]], "report", paste0(id, ".rds"))
  ard <- rpc_text(tfl_ard_program(x$ard$spec, id, date = x$date))
  expect_match(ard, paste0("Output     : ", id, " -> ", file), fixed = TRUE)
  prog <- rpc_text(rpc_program(x, x$reports[[id]]))
  # the report's program reads the file the ARD program makes, and says which program made it
  expect_match(prog, sprintf("readRDS(file.path(path_ard, \"report/%s.rds\"))", id), fixed = TRUE)
  expect_match(prog, sprintf("(made by programs/ard/%s.R)", id), fixed = TRUE)
  # the RTF: under the report's id, in the layout's folder
  expect_match(prog, sprintf("file = \"%s\"", file.path(tfl_study_layout()[["tfl"]], paste0(id, ".rtf"))), fixed = TRUE)
})

test_that("SR0452 SR0450 a layout given changes the folders of the programs and the taken-in ARD", {
  x <- rpc_inputs("edited")
  lay <- tfl_study_layout()
  lay[["programs_tfl"]] <- "code/tfl"
  lay[["programs_ard"]] <- "code/ard"
  lay[["ard_import"]] <- "in/ards"
  imp <- Filter(function(v) !is.null(v$ard_import), x$reports)
  expect_gt(length(imp), 0L)
  r <- imp[[1L]]
  base <- rpc_text(rpc_program(x, r))
  # the ARD given: read from the layout's ard_import folder
  expect_match(base, sprintf("taken in (%s/%s)", tfl_study_layout()[["ard_import"]], r$ard_import), fixed = TRUE)
  expect_match(base, sprintf("file.path(path_ard_import, \"%s\")", r$ard_import), fixed = TRUE)
  changed <- rpc_text(tfl_report_program(r, study = x$study, shared = x$shared, standards = x$standards,
                                       attached = x$attached, layout = lay, date = x$date, generator = "tflspec 0.0.0"))
  expect_match(changed, sprintf("taken in (in/ards/%s)", r$ard_import), fixed = TRUE)
  expect_match(changed, paste0("Program    : code/tfl/", r$program), fixed = TRUE)
  # the study ARD program too
  y <- rpc_inputs("sample")
  a <- rpc_text(tfl_ard_program(y$ard$spec, "T-14-1-1", date = y$date, layout = lay))
  expect_match(a, "Program    : code/ard/T-14-1-1.R", fixed = TRUE)
})

test_that("SR0453 a program is run from the study folder and its paths are relative to it", {
  x <- rpc_inputs("sample")
  id <- "T-14-1-1"
  ard <- tfl_ard_program(x$ard$spec, id, date = x$date)
  # the ARD program stops outside the study folder
  expect_true(any(grepl("run it from the study folder", ard, fixed = TRUE)))
  prog <- rpc_program(x, x$reports[[id]])
  for (code in list(ard, prog)) {
    quoted <- unlist(regmatches(code, gregexpr("\"[^\"]*[./][^\"]*\"", code)))
    paths <- quoted[grepl("^\"(programs|output|data|input|spec)/", quoted)]
    expect_gt(length(paths), 0L)
    expect_false(any(grepl("^\"(/|[A-Za-z]:)", quoted)))
  }
  # (the sample's setup is sourced by its relative path)
  expect_true(any(grepl("source(\"programs/study_setup.R\")", prog, fixed = TRUE)))
})

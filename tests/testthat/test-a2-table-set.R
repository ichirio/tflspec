# A2-T T1 (design note a2-2-table-population-2026-11-26, section 6): a
# table's analysis set is its data's -- the set its subjects rows carry, a
# template report's set argument -- read by one reader (.report_set(),
# tfl_report_set()) and written by one writer (tfl_set_report_set()), never
# in `common:` (an old form that stops, spec 9-3).  Fictional data only.

# A study folder: ADSL, ADAE, ADPC; the sets SAF and ENR (ADSL) and PKS
# (ADPC); the reports `outs`; removed when the calling test ends
ts_dir <- function(outs) {
  d <- withr::local_tempdir(.local_envir = parent.frame())
  dir.create(file.path(d, "spec", "outputs"), recursive = TRUE)
  writeLines(c("datasets:", "  - dataset: ADSL", "    path: data/adsl.rds",
               "  - dataset: ADAE", "    path: data/adae.rds",
               "  - dataset: ADPC", "    path: data/adpc.rds",
               "populations:",
               "  - id: SAF", "    dataset: ADSL", "    where: !r SAFFL == \"Y\"",
               "    label: Safety Analysis Set",
               "  - id: ENR", "    dataset: ADSL", "    where: !r ENRLFL == \"Y\"",
               "    label: Enrolled Analysis Set",
               "  - id: PKS", "    dataset: ADPC", "    where: !r PKFL == \"Y\"",
               "    label: PK Analysis Set"),
             file.path(d, "spec", "data.yml"))
  # (the built-in header says {COMPANY}, {STATUS}, {STUDY_ID}: a token with no value stops)
  write_study_yml(d, c("study_id: TS-1", "tokens: {COMPANY: Acme, STATUS: DRAFT}"))
  for (o in outs) tfl_write_output(o, file.path(d, "spec", "outputs", paste0(o$id, ".yml")))
  copy_series_templates(d, series = "tflspec_v1")
  d
}

ts_content <- list(tfl_item("table_plan", list(cols = "TRT01A")))
ts_bign <- function(data) list(id = "BIGN", method = "categorical", data = data, variables = list("TRT01A"))

# The tables: the set on the rows that make the subjects
ts_tables <- function() {
  row <- function(id, from, pop, ...) list(id = id, from = from, population = pop, ...)
  list(
    # one subjects row and the records of its subjects
    spec_output("table", "T-A", label = "AE", content = ts_content, ard = list(
      analysis_data = list(row("adsl_saf", "ADSL", "SAF"),
                           list(id = "adae_saf", from = "ADAE", subjects_in = "adsl_saf")),
      analyses = list(ts_bign("adsl_saf"),
                      list(id = "AE", method = "categorical", data = "adae_saf",
                           by = list("TRT01A"), variables = list("AEDECOD"))))),
    # T-14-1-5's form: two subjects rows of the one set
    spec_output("table", "T-B", label = "Demographics", content = ts_content, ard = list(
      analysis_data = list(row("adsl_enr", "ADSL", "ENR"), row("adsl_enr_1", "ADSL", "ENR")),
      analyses = list(ts_bign("adsl_enr"),
                      list(id = "SEX", method = "categorical", data = "adsl_enr_1",
                           by = list("TRT01A"), variables = list("SEX"))))),
    # a set defined on ADPC (.pop_from()): its subjects row reads ADPC
    spec_output("table", "T-C", label = "PK", content = ts_content, ard = list(
      analysis_data = list(row("adpc_pks", "ADPC", "PKS")),
      analyses = list(ts_bign("adpc_pks")))))
}

test_that(".report_set() / tfl_report_set(): a table's set is the set its subjects rows carry", {
  tt <- stats::setNames(ts_tables(), c("A", "B", "C"))
  expect_identical(tfl_report_set(tt$A), "SAF")
  # T-14-1-5's two ENR rows: ENR
  expect_identical(tfl_report_set(tt$B), "ENR")
  # a set on a dataset that is not ADSL
  expect_identical(tfl_report_set(tt$C), "PKS")
  # no set (T-14-0-1): none
  expect_true(is.na(tfl_report_set(spec_output("table", "T-0", content = ts_content))))
  # a figure's map, a listing's records row: unchanged (A2-1; spec 9-3)
  f <- spec_output("figure", "F-1", content = tfl_r("df <- adsl"))
  f$data <- list(source = "code", population = "SAF")
  expect_identical(tfl_report_set(f), "SAF")
  l <- spec_output("listing", "L-1")
  l$data <- list(source = "dataset", data = "adae_sub")
  l$ard <- list(analysis_data = list(list(id = "adae_sub", from = "ADAE", population = "ENR")))
  expect_identical(tfl_report_set(l), "ENR")
})

test_that("two sets on the subjects rows: BIGN's row's; no BIGN, none and an error (Q3, #997)", {
  ad <- list(list(id = "adsl_saf", from = "ADSL", population = "SAF"),
             list(id = "adsl_enr", from = "ADSL", population = "ENR"))
  an <- list(list(id = "N", method = "categorical", data = "adsl_enr", variables = list("TRT01A")))
  o <- spec_output("table", "T-2", content = ts_content, ard = list(analysis_data = ad, analyses = an))
  expect_true(is.na(tfl_report_set(o)))
  p <- .check_static_rows(o, "T-2")
  w <- p[p$item == "data$population", ]
  expect_identical(w$level, "error")
  expect_match(w$message, "table T-2: its data rows carry several analysis sets (SAF, ENR) and no BIGN analysis",
               fixed = TRUE)
  # (the heading's set names the heading, not the data's: still an error)
  o$tokens <- list(OUTPUT_POPULATION = "Safety Analysis Set")
  expect_identical(.check_static_rows(o, "T-2")[.check_static_rows(o, "T-2")$item == "data$population", ]$level,
                   "error")
  o$tokens <- NULL
  # BIGN of the ENR row: ENR, no warning
  o$ard$analyses <- c(list(ts_bign("adsl_enr")), an)
  expect_identical(tfl_report_set(o), "ENR")
  expect_false(any(.check_static_rows(o, "T-2")$item == "data$population"))
  # BIGN of a row made from it (its set is the nearest above)
  o$ard$analysis_data <- c(ad, list(list(id = "adsl_saf65", from = "adsl_saf", where = tfl_r("AGE >= 65"))))
  o$ard$analyses <- list(ts_bign("adsl_saf65"))
  expect_identical(tfl_report_set(o), "SAF")
})

test_that("a template report's set: its set argument, found from the template, not by a name", {
  # (a template file: the parameter its subjects row's `population: "{...}"` names)
  expect_identical(.tpl_set_param("tflspec_v1/t_summary"), "population")
  expect_identical(.tpl_set_param("tflspec_v1/l_records"), "population")
  # (a registered template: the shown parameter of `choices = "populations"`)
  expect_identical(.tpl_set_param("hierarchical"), "population")
  expect_identical(.tpl_set_param("demog"), "population")
  expect_identical(.tpl_set_param("km"), "population")
  expect_true(is.na(.tpl_set_param("no_such_template")))
  s <- tfl_output("T-S", "table", template = list(name = "tflspec_v1/t_summary",
                                                  population = "ENR", by = "TRT01A"))
  expect_identical(tfl_report_set(s), "ENR")
  d <- tfl_output("T-D", "table", template = list(name = "demog", population = "SAF", by = "TRT01A", continuous = "AGE", categorical = "SEX"))
  expect_identical(tfl_report_set(d), "SAF")
  # (its own row adds to the template's: not its set; none given: the template's default)
  d$template$args$population <- NULL
  d$ard <- list(analysis_data = list(list(id = "adsl_itt", from = "ADSL", population = "ITT")))
  expect_identical(tfl_report_set(d), "SAF")
})

test_that("a template's own default set is the report's set: the reader, the page, the TOC check, the planner (M1)", {
  st <- tfl_read_study_spec(ts_dir(list()))
  dm_args <- list(by = "TRT01A", continuous = "AGE", categorical = "SEX")
  d <- tfl_output("T-9", "table", label = "Demographics", template = c(list(name = "demog"), dm_args))
  # (canon 11-15 (1): the template holds the default, DM's SAF; orr's ITT)
  expect_identical(tfl_report_set(d), "SAF")
  expect_identical(tfl_report_set(d, st), "SAF")
  expect_identical(tfl_report_set(tfl_output("T-O", "table", template = list(name = "orr"))), "ITT")
  expect_identical(tfl_report_set(tfl_output("T-S", "table", template = list(
    name = "tflspec_v1/t_hierarchy", by = "TRT01A"))), "SAF")
  # the page's heading, as the report program reads it (resolved)
  ro <- tfl_resolve_output(d, st)
  expect_identical(.report_set(ro, st$dir), "SAF")
  expect_identical(.page_own_tokens(ro, st)$OUTPUT_POPULATION, "Safety Analysis Set")
  # a TOC line of another set: said
  st2 <- st
  st2$toc <- list(outputs = list(list(id = "T-9", kind = "table", population = "ENR")))
  p <- .check_set_rows(d, "T-9", st2)
  expect_true(any(p$item == "toc$population" & grepl("the TOC says analysis set ENR and the report's data SAF",
                                                     p$message, fixed = TRUE)))
  # the planner's column: the template's set, not the TOC's
  expect_identical(.planner_set(d, "ENR", .tpl_spec_of(d)), "SAF")
  # its own row over the template's subjects row: that row's set (as the ARD reads it)
  ids <- .tpl_set_row_ids("demog", "population", dm_args)
  expect_length(ids, 1L)
  d2 <- d
  d2$ard <- list(analysis_data = list(list(id = ids, from = "ADSL", population = "ENR")))
  expect_identical(tfl_report_set(d2), "ENR")
  # ... and the writer writes the argument and takes the row's set off: once (S2)
  d3 <- tfl_set_report_set(d2, "SAF")
  expect_identical(d3$template$args$population, "SAF")
  expect_null(d3$ard$analysis_data[[1L]]$population)
  expect_identical(tfl_report_set(d3), "SAF")
})

test_that("tfl_set_report_set(): writes where the reader reads, once, never in common:", {
  # 3. a code SPEC's table: every subjects row of no set or the report's
  o <- ts_tables()[[2L]]
  b <- tfl_set_report_set(o, "SAF")
  expect_identical(vapply(b$ard$analysis_data, function(a) a$population, ""), c("SAF", "SAF"))
  expect_identical(tfl_report_set(b), "SAF")
  expect_identical(tfl_set_report_set(b, "SAF"), b)
  b2 <- tfl_set_report_set(o, "ENR")
  expect_null(b2$common$population)
  expect_identical(vapply(b2$ard$analysis_data, function(a) a$population, ""), c("ENR", "ENR"))
  # (a row of another set, a denominator, keeps its own; a records row is no subjects row)
  t1 <- ts_tables()[[1L]]
  t1$ard$analysis_data <- c(t1$ard$analysis_data, list(list(id = "adsl_itt", from = "ADSL", population = "ITT")))
  b3 <- tfl_set_report_set(t1, "ENR")
  pops <- vapply(b3$ard$analysis_data, function(a) a$population %||% NA_character_, "")
  expect_identical(unname(pops), c("ENR", NA, "ITT"))
  # NA takes it away
  b4 <- tfl_set_report_set(b, NA)
  expect_true(all(vapply(b4$ard$analysis_data, function(a) is.null(a$population), NA)))
  expect_true(is.na(tfl_report_set(b4)))
  # a set on ADPC: the study's sets say the row (.pop_from())
  st <- tfl_read_study_spec(ts_dir(list()))
  pk <- tfl_set_report_set(ts_tables()[[3L]], "PKS", st)
  expect_identical(pk$ard$analysis_data[[1L]]$population, "PKS")
  # no subject-level row: it stops, a classed error that names the report and
  # the set (#1156, 12-15); taking the set away still works
  e <- expect_error(tfl_set_report_set(spec_output("table", "T-0"), "SAF"),
                    class = "tflspec_no_subject_row")
  expect_match(conditionMessage(e), "T-0 has no subject-level row", fixed = TRUE)
  expect_match(conditionMessage(e), "add a subject-level row with `population`", fixed = TRUE)
  expect_identical(c(e$output_id, e$population), c("T-0", "SAF"))
  expect_no_error(tfl_set_report_set(spec_output("table", "T-0"), NA))
  # (a template whose data has no subject-level row stops the same way)
  d0 <- ts_dir(list())
  writeLines(c("name: t_ae_records", "label: AE records", "extends: [page_standard, style_table]",
               "data:", "  - {id: rec_ae, from: ADAE}",
               "analysis:", "  - {id: AE, method: categorical, data: rec_ae, by: [TRT01A], variables: [AEDECOD]}",
               "content:", "  - table_plan: {cols: TRT01A}"),
             file.path(d0, "spec", "series", "tflspec_v1", "templates", "t_ae_records.yml"))
  expect_error(tfl_set_report_set(tfl_output("T-NS", "table", template = list(name = "tflspec_v1/t_ae_records")),
                                  "SAF", tfl_read_study_spec(d0)),
               class = "tflspec_no_subject_row")
  # 1. a figure's map: its key; a listing's records row (spec 9-3): its key
  l <- spec_output("listing", "L-1")
  l$data <- list(source = "dataset", data = "adae_sub")
  l$ard <- list(analysis_data = list(list(id = "adae_sub", from = "ADAE", population = "SAF")))
  l2 <- tfl_set_report_set(l, "ENR")
  expect_identical(l2$ard$analysis_data[[1L]]$population, "ENR")
  expect_identical(l2$data, l$data)
  expect_null(l2$common$population)
  expect_identical(tfl_set_report_set(l2, "ENR"), l2)
  # (the writer's rows are the reader's: a row of the set on ADPC, with no
  # study; a subjects row of its own code -- S1)
  pk2 <- suppressWarnings(tfl_set_report_set(ts_tables()[[3L]], "SAF"))
  expect_identical(pk2$ard$analysis_data[[1L]]$population, "SAF")
  cd <- spec_output("table", "T-K", ard = list(analysis_data = list(
    list(id = "adsl_k", code = tfl_r("adsl |> dplyr::filter(SAFFL == \"Y\")"), population = "SAF"))))
  expect_identical(tfl_set_report_set(cd, "ENR")$ard$analysis_data[[1L]]$population, "ENR")
  # (two sets and no BIGN to say the report's: both rows are the report's,
  # the set replaces theirs -- one set a report, #997)
  two <- spec_output("table", "T-2", ard = list(analysis_data = list(
    list(id = "adsl_saf", from = "ADSL", population = "SAF"), list(id = "adsl_enr", from = "ADSL", population = "ENR"))))
  two2 <- tfl_set_report_set(two, "FAS")
  expect_identical(vapply(two2$ard$analysis_data, `[[`, "", "population"), c("FAS", "FAS"))
  expect_identical(tfl_report_set(two2), "FAS")
  # (a set the study does not register: stops, canon 11-15 (2) -- S3)
  expect_error(tfl_set_report_set(b, "SAFFL", st), "'SAFFL' is not an analysis set of spec/data.yml", fixed = TRUE)
  # (a figure whose subjects row carries the set and whose map names none: the row)
  f <- spec_output("figure", "F-2", content = tfl_r("df <- adsl_saf"))
  f$data <- list(source = "code")
  f$ard <- list(analysis_data = list(list(id = "adsl_saf", from = "ADSL", population = "SAF")))
  f2 <- tfl_set_report_set(f, "ENR")
  expect_null(f2$data$population)
  expect_identical(f2$ard$analysis_data[[1L]]$population, "ENR")
  # 2. a template report: its set argument
  d <- tfl_set_report_set(tfl_output("T-D", "table", template = list(name = "demog", by = "TRT01A", continuous = "AGE", categorical = "SEX")), "SAF")
  d2 <- tfl_set_report_set(d, "ENR")
  expect_identical(d2$template$args$population, "ENR")
  expect_null(d2$common$population)
  expect_identical(tfl_report_set(d2), "ENR")
  expect_identical(tfl_set_report_set(d2, "ENR"), d2)
  expect_null(tfl_set_report_set(d2, NA)$template$args$population)
  # (km: its set is the argument `population`)
  k <- tfl_output("F-K", "figure", template = c(list(name = "km"), km_survival_args(by = "TRT01A")))
  k2 <- tfl_set_report_set(k, "SAF")
  expect_identical(k2$template$args$population, "SAF")
})

test_that("a template argument is read and written where it sits: flat in `template:` (one rule)", {
  # (t_hierarchy: its population keeps the default SAF; t_summary's is required)
  nm <- "tflspec_v1/t_hierarchy"
  # (the arguments are flat in `template:`, the one form: no step sections)
  flat <- tfl_output("T-F", "table", template = list(name = nm, population = "ENR", by = "TRT01A"))
  expect_identical(.tpl_spec_of(flat)$args[c("population", "by")], list(population = "ENR", by = "TRT01A"))
  expect_identical(tfl_report_set(flat), "ENR")
  expect_identical(.tpl_set_given(flat), "ENR")
  # the writer: where it sits, never a second copy
  f2 <- tfl_set_report_set(flat, "FAS")
  expect_identical(f2$template$args$population, "FAS")
  expect_identical(f2$template$args$by, "TRT01A")
  expect_identical(tfl_report_set(f2), "FAS")
  expect_identical(tfl_set_report_set(f2, "FAS"), f2)
  # (NA takes it away: the template's default is the set)
  f3 <- tfl_set_report_set(flat, NA)
  expect_null(f3$template$args$population)
  expect_identical(tfl_report_set(f3), "SAF")
  # one with no argument yet but the source dataset (SR1286): the new
  # argument goes in the same list
  n <- tfl_set_report_set(tfl_output("T-N", "table", template = list(name = nm)), "ENR")
  expect_identical(n$template$args, list(from = "ADAE", subject_from = "ADSL", population = "ENR"))
  expect_identical(tfl_set_report_set(f3, "ENR")$template$args$population, "ENR")
  # a registered template: the same list
  dm <- tfl_output("T-D", "table", template = list(name = "demog", by = "TRT01A",
                                                   population = "ENR"))
  expect_identical(tfl_report_set(dm), "ENR")
  dm2 <- tfl_set_report_set(dm, "FAS")
  expect_identical(dm2$template$args$population, "FAS")
  # the reader of a YAML file reads the same
  f <- withr::local_tempfile(fileext = ".yml")
  tfl_write_output(flat, f)
  expect_identical(tfl_report_set(tfl_read_output(f)), "ENR")
  # the resolver reads the same rule (.tr_given())
  given <- .tr_given(flat$template, c("from", "subject_from", "population", "by"), nm, "t")
  expect_identical(given[c("population", "by")], list(population = "ENR", by = "TRT01A"))
})

test_that("a template report its template cannot expand yet (a required argument empty) reads and writes its set", {
  # (tflplanner's Add and a card's edit: demog with no variables, km with its
  # `by` emptied -- the sheets read the set of every report, .tpl_set_given())
  d <- tfl_output("T-D", "table", template = list(name = "demog", by = "TRT01A"))
  ids <- .tpl_set_row_ids("demog", "population", list(by = "TRT01A"))
  expect_identical(as.vector(ids), character())
  expect_false(is.null(attr(ids, "reason")))
  expect_true(is.na(.tpl_set_given(d)))
  expect_identical(tfl_report_set(d), "SAF")
  expect_identical(tfl_set_report_set(d, "ENR")$template$args$population, "ENR")
  k <- tfl_output("F-K", "figure", template = list(name = "km", param = "OS"))
  expect_true(is.na(.tpl_set_given(k)))
  expect_true(is.na(tfl_report_set(k)))
})

test_that("sheets and back: a table keeps its set on its rows, a template table its argument, no common:", {
  skip_if_not_installed("openxlsx")
  tt <- ts_tables()
  d <- tfl_output("T-D", "table", label = "Demographics", template = list(name = "demog", population = "ENR", by = "TRT01A", continuous = "AGE", categorical = "SEX"))
  # (a template table whose set tfl_set_report_set() wrote as its argument)
  dold <- tfl_set_report_set(tfl_output("T-E", "table", label = "Demographics",
                     template = list(name = "demog", by = "TRT01A", continuous = "AGE", categorical = "SEX")), "SAF")
  dir <- ts_dir(c(tt, list(d, dold)))
  copy_series_templates(dir, series = "tflspec_v1")
  b <- suppressWarnings(tfl_sheets_from_yaml(dir))
  pl <- b$planner
  expect_identical(pl$population[match(c("T-A", "T-B", "T-C", "T-D", "T-E"), pl$output_id)],
                   c("SAF", "ENR", "PKS", "ENR", "SAF"))
  to <- file.path(dir, "back")
  copy_series_templates(to, series = "tflspec_v1")
  invisible(suppressWarnings(tfl_yaml_from_sheets(b, to)))
  back <- tfl_read_outputs(to)
  for (id in c("T-A", "T-B", "T-C")) {
    expect_null(back[[id]]$common$population, info = id)
    o <- Filter(function(x) identical(x$id, id), tt)[[1L]]
    sets <- function(x) vapply(x$ard$analysis_data, function(a) a$population %||% NA_character_, "")
    expect_identical(sets(back[[id]]), sets(o), info = id)
  }
  expect_identical(back[["T-D"]]$template$args$population, "ENR")
  expect_identical(back[["T-E"]]$template$args$population, "SAF")
  expect_null(back[["T-D"]]$common$population)
  expect_null(back[["T-E"]]$common$population)
})

test_that("sheets and back: the TOC line carries the report's set by one rule, a table's and a figure's alike", {
  skip_if_not_installed("openxlsx")
  # (canon 11-15 (1): the TOC line names the analysis set for every kind;
  # a table's set on its subjects rows, a figure's on its data map)
  ta <- ts_tables()[[1L]]
  fm <- spec_output("figure", "F-M", label = "Map", content = tfl_r("p <- NULL"))
  fm$data <- list(source = "code", population = "SAF")
  dir <- ts_dir(list(ta, fm))
  # (TOC lines that name no set: the set comes from the reports' data)
  writeLines(c("outputs:", "  - id: T-A", "    kind: table", "  - id: F-M", "    kind: figure"),
             file.path(dir, "spec", "toc.yml"))
  copy_series_templates(dir, series = "tflspec_v1")
  b <- suppressWarnings(tfl_sheets_from_yaml(dir))
  to <- file.path(dir, "back")
  copy_series_templates(to, series = "tflspec_v1")
  invisible(suppressWarnings(tfl_yaml_from_sheets(b, to)))
  toc <- yaml::read_yaml(file.path(to, "spec", "toc.yml"))$outputs
  pops <- vapply(toc, function(e) as.character(e$population %||% NA_character_), "")
  names(pops) <- vapply(toc, function(e) as.character(e$id), "")
  expect_identical(pops[c("T-A", "F-M")], c(`T-A` = "SAF", `F-M` = "SAF"))
  # (and each report's set is where its data says it: one place)
  back <- tfl_read_outputs(to)
  expect_identical(back[["F-M"]]$data$population, "SAF")
  expect_identical(tfl_report_set(back[["F-M"]]), tfl_report_set(back[["T-A"]]))
  expect_null(back[["F-M"]]$common$population)
})

test_that("the sheets' planner set a table's rows do not carry: on rows of no set, else said (Q7)", {
  skip_if_not_installed("openxlsx")
  # a subjects row that names no set: the planner's set is written on it
  o <- spec_output("table", "T-N", content = ts_content, ard = list(
    analysis_data = list(list(id = "adsl_sub", from = "ADSL")),
    analyses = list(ts_bign("adsl_sub"))))
  dir <- ts_dir(list(o))
  copy_series_templates(dir, series = "tflspec_v1")
  b <- suppressWarnings(tfl_sheets_from_yaml(dir))
  b$planner$population[b$planner$output_id == "T-N"] <- "SAF"
  to <- file.path(dir, "back")
  copy_series_templates(to, series = "tflspec_v1")
  r <- suppressMessages(suppressWarnings(tfl_yaml_from_sheets(b, to)))
  back <- tfl_read_output(file.path(to, "spec", "outputs", "T-N.yml"))
  expect_identical(back$ard$analysis_data[[1L]]$population, "SAF")
  expect_null(back$common$population)
  # another set on its rows: the rows' kept, the planner's said
  b$ard$analysis_data$population_id[b$ard$analysis_data$output_id == "T-N"] <- "ENR"
  to2 <- file.path(dir, "back2")
  copy_series_templates(to2, series = "tflspec_v1")
  r2 <- suppressMessages(suppressWarnings(tfl_yaml_from_sheets(b, to2)))
  back2 <- tfl_read_output(file.path(to2, "spec", "outputs", "T-N.yml"))
  expect_identical(back2$ard$analysis_data[[1L]]$population, "ENR")
  nc <- r2$not_converted
  expect_true(any(grepl("the planner's analysis set SAF is not the set its subjects rows carry (ENR)",
                        nc$reason, fixed = TRUE)))
})

test_that("tfl_template_to_spec(): the code SPEC's subjects row has the set, no common:", {
  dir <- ts_dir(list())
  copy_series_templates(dir, series = "tflspec_v1")
  st <- tfl_read_study_spec(dir)
  for (o in list(
    tfl_output("T-D", "table", template = list(name = "demog", population = "ENR", by = "TRT01A", continuous = "AGE", categorical = "SEX")),
    tfl_set_report_set(tfl_output("T-D", "table", template = list(name = "demog", by = "TRT01A", continuous = "AGE", categorical = "SEX")), "ENR"))) {
    b <- tfl_template_to_spec(o, st)
    expect_null(b$common$population)
    # (B names the style A folds on, canon 11-10 :394)
    expect_identical(b$template, list(name = "tflspec_v1/page_standard+style_table"))
    expect_identical(tfl_report_set(b), "ENR")
  }
})

test_that("the impact gate: a table's ARD and report programs and the page's set line, its set on its rows or as its argument", {
  new <- ts_dir(ts_tables())
  copy_series_templates(new, series = "tflspec_v1")
  sn <- tfl_read_study_spec(new)
  for (id in c("T-A", "T-B", "T-C")) {
    on <- tfl_read_output(file.path(new, "spec", "outputs", paste0(id, ".yml")))
    expect_type(tfl_ard_code(sn, id, save = TRUE), "character")
    expect_type(tfl_report_code(on, study = sn), "character")
    # the page heading's set, as the report program reads it: the set's label
    lab <- c("T-A" = "Safety Analysis Set", "T-B" = "Enrolled Analysis Set", "T-C" = "PK Analysis Set")[[id]]
    expect_identical(.page_own_tokens(tfl_resolve_output(on, sn), sn)$OUTPUT_POPULATION, lab, info = id)
  }
  # a demog table: the set written by tfl_set_report_set() and its argument give the same ARD program
  dold <- ts_dir(list(tfl_set_report_set(tfl_output("T-D", "table", template = list(
    name = "demog", by = "TRT01A", continuous = "AGE", categorical = "SEX")), "SAF")))
  dnew <- ts_dir(list(tfl_output("T-D", "table", template = list(
    name = "demog", population = "SAF", by = "TRT01A", continuous = "AGE", categorical = "SEX"))))
  # (and the template's default, no set written: the same)
  ddef <- ts_dir(list(tfl_output("T-D", "table", template = list(
    name = "demog", by = "TRT01A", continuous = "AGE", categorical = "SEX"))))
  sts <- lapply(list(old = dold, new = dnew, default = ddef), tfl_read_study_spec)
  ard <- lapply(sts, function(s) tfl_ard_code(s, "T-D", save = TRUE))
  expect_identical(ard$new, ard$old)
  expect_identical(ard$default, ard$old)
  rep <- lapply(sts, function(s) tfl_report_code(s$outputs[["T-D"]] %||%
                                                   tfl_read_output(file.path(s$dir, "spec", "outputs", "T-D.yml")),
                                                 study = s))
  expect_identical(rep$new, rep$old)
  expect_identical(rep$default, rep$old)
  for (s in sts) {
    o <- tfl_read_output(file.path(s$dir, "spec", "outputs", "T-D.yml"))
    expect_identical(.page_own_tokens(tfl_resolve_output(o, s), s)$OUTPUT_POPULATION, "Safety Analysis Set")
  }
})

test_that("the sheets add no set to a table whose data names none: the TOC's line is said, the ARD program unchanged (M2)", {
  skip_if_not_installed("openxlsx")
  o <- spec_output("table", "T-N", label = "All subjects", content = ts_content, ard = list(
    analysis_data = list(list(id = "adsl_all", from = "ADSL")),
    analyses = list(ts_bign("adsl_all"))))
  dir <- ts_dir(list(o))
  writeLines(c("outputs:", "  - id: T-N", "    kind: table", "    population: SAF"),
             file.path(dir, "spec", "toc.yml"))
  copy_series_templates(dir, series = "tflspec_v1")
  st <- tfl_read_study_spec(dir)
  # (tfl_check_spec() says it before)
  p <- .check_set_rows(o, "T-N", st)
  expect_true(any(p$item == "toc$population" &
                    grepl("the TOC says analysis set SAF and the report's data names none", p$message, fixed = TRUE)))
  w <- character()
  b <- withCallingHandlers(tfl_sheets_from_yaml(dir), warning = function(c) {
    w <<- c(w, conditionMessage(c))
    invokeRestart("muffleWarning")
  })
  expect_true(any(grepl("T-N: the TOC's analysis set SAF is not kept", w, fixed = TRUE)))
  expect_true(all(is.na(b$planner$population[b$planner$output_id == "T-N"])))
  to <- file.path(dir, "back")
  copy_series_templates(to, series = "tflspec_v1")
  invisible(suppressWarnings(tfl_yaml_from_sheets(b, to)))
  back <- tfl_read_output(file.path(to, "spec", "outputs", "T-N.yml"))
  expect_null(back$ard$analysis_data[[1L]]$population)
  expect_null(back$common$population)
  # the ARD program: the same (all subjects, as written)
  file.copy(file.path(dir, "spec", "data.yml"), file.path(to, "spec", "data.yml"), overwrite = TRUE)
  expect_identical(suppressWarnings(tfl_ard_code(tfl_read_study_spec(to), "T-N", save = TRUE)),
                   suppressWarnings(tfl_ard_code(st, "T-N", save = TRUE)))
})

test_that("a report of its own rows set to another set has one set, not two (#997)", {
  # (the issue's steps, a fictional study: T-14-1-1 written by hand, no
  # template and no data map, its subjects row of SAF and its toc line SAF)
  saf <- list(id = "adsl_saf", from = "ADSL", population = "SAF")
  an <- list(list(id = "AGE", method = "continuous", data = "adsl_saf", variables = list("AGE")))
  o <- spec_output("table", "T-14-1-1", content = ts_content, ard = list(analysis_data = list(saf), analyses = an))
  expect_identical(tfl_report_set(o), "SAF")
  # the set written: the subjects row's set is replaced, no second row
  w <- tfl_set_report_set(o, "ITT")
  expect_length(w$ard$analysis_data, 1L)
  expect_identical(w$ard$analysis_data[[1L]]$population, "ITT")
  expect_identical(tfl_report_set(w), "ITT")
  expect_false(any(.check_static_rows(w, "T-14-1-1")$level == "error"))
  # the planner's view synced its rows first: a subjects row of SAF and one
  # of ITT, the analyses on the ITT row, no BIGN analysis
  two <- o
  two$ard$analysis_data <- list(saf, list(id = "adsl_itt", from = "ADSL", population = "ITT"))
  two$ard$analyses[[1L]]$data <- "adsl_itt"
  # (the check: an error naming the report and both sets)
  p <- .check_static_rows(two, "T-14-1-1")
  e <- p[p$item == "data$population", ]
  expect_identical(e$level, "error")
  expect_match(e$message, "table T-14-1-1: its data rows carry several analysis sets (SAF, ITT)", fixed = TRUE)
  # (the writer: it no longer stops; every subjects row takes the set)
  w2 <- tfl_set_report_set(two, "ITT")
  expect_identical(vapply(w2$ard$analysis_data, `[[`, "", "population"), c("ITT", "ITT"))
  expect_identical(tfl_report_set(w2), "ITT")
  expect_false(any(.check_static_rows(w2, "T-14-1-1")$item == "data$population"))
  expect_identical(tfl_set_report_set(w2, "ITT"), w2)
  # (the same in a flat `data:` of rows)
  f <- spec_output("table", "T-14-1-1", content = ts_content)
  f$data <- list(saf, list(id = "adsl_itt", from = "ADSL", population = "ITT"),
                 list(id = "adae_sub", from = "ADAE", subjects_in = "adsl_itt"))
  f2 <- tfl_set_report_set(f, "ITT")
  expect_identical(vapply(f2$data[1:2], `[[`, "", "population"), c("ITT", "ITT"))
  expect_null(f2$data[[3L]]$population)
  # (with a BIGN analysis the other set is a denominator's: it keeps its own)
  b <- two
  b$ard$analyses <- c(list(ts_bign("adsl_itt")), two$ard$analyses)
  b2 <- tfl_set_report_set(b, "FAS")
  expect_identical(vapply(b2$ard$analysis_data, `[[`, "", "population"), c("SAF", "FAS"))
  expect_false(any(.check_static_rows(b, "T-14-1-1")$item == "data$population"))
})

# YAML -> sheets -> YAML keeps a table's and a listing's keys (#689, the
# issue's first table, "Tables and listings").  Each case: the report read
# back has the same content (its items and their arguments) and data, and
# the program it makes is the same text -- in memory and through the
# workbooks.  The keys are kept because the sheets are read back and
# compared (.sheets_said()), not because of a list of their names.  Then
# every table and listing template, expanded with its example arguments.

rt_study <- function(outputs, env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(d, "spec", "outputs"), recursive = TRUE)
  write_study_yml(d, c("study_id: RT-689", "title: rt689", "settings:",
                       "  output_path: output/tfl", "  program_dir: programs/tfl",
                       "  file: '{output_id}.rtf'", "keys:", "  id: USUBJID"))
  writeLines(c("datasets:", "  - dataset: ADSL", "    level: ADaM", "    path: adam/adsl.xpt",
               "populations:", "  - id: SAF", "    dataset: ADSL",
               "    where: !r SAFFL == \"Y\"", "    label: Safety Population"),
             file.path(d, "spec", "data.yml"))
  # (the study's rounding: spec/options.yml, canon 12-01)
  writeLines("rounding: sas", file.path(d, "spec", "options.yml"))
  for (o in outputs) tfl_write_output(o, file.path(d, "spec", "outputs", paste0(o$id, ".yml")))
  # (the study's copy of its series, which its reports name)
  copy_series_templates(d, series = "tflspec_v1")
  d
}

rt_table <- function(content, steps = NULL) {
  data <- list(source = "ard", object = "ard")
  if (!is.null(steps)) data$steps <- steps
  tfl_output("T-1", "table", label = "One", common = list(population = "SAF"),
             data = data, content = content, template = list(name = c("tflspec_v1/standard_letter", "tflspec_v1/standard_table_style")))
}

# (a listing's records: its data rows, the last printed, spec 9-3; R steps
# that are no one pipe: a row of their code after the records row, as the
# converter writes them)
rt_listing_code <- function(steps) {
  tfl_r(paste(c("data <- adsl_base", vapply(steps, as.character, ""), "data"), collapse = "\n"))
}
rt_listing <- function(steps) {
  o <- tfl_output("L-1", "listing", label = "Subjects", common = list(population = "SAF"),
                  data = list(source = "dataset", data = "adsl_sub"),
                  content = list(tfl_item("plan_listing", list(cols = list(
                    tfl_call("listing_col", list(vars = "USUBJID")),
                    tfl_call("listing_col", list(vars = "AGE")))))),
                  template = list(name = "tflspec_v1/standard_letter"))
  o$ard <- list(analysis_data = list(list(id = "adsl_base", from = "ADSL", population = "SAF"),
                                     list(id = "adsl_sub", from = "adsl_base", code = rt_listing_code(steps))))
  o
}

rt_head <- tfl_item("table_plan", list(cols = "TRT01A", rows = list(group = "variable")))
rt_nz <- tfl_item("normalize_ard", list())

# the sheets through the workbooks: the table spec's and the listing spec's
# (the planner sheet, tflplanner's, as it is)
rt_book <- function(sh, env = parent.frame()) {
  f <- withr::local_tempfile(fileext = ".xlsx", .local_envir = env)
  keep <- intersect(names(sh$table), c("study", names(tflspec:::.ard_spec_schema())))
  tfl_write_table_spec(tfl_table_spec(sh$table[keep]), f)
  wb <- unclass(tfl_read_table_spec(f))
  sh$table[intersect(names(wb), keep)] <- wb[intersect(names(wb), keep)]
  if (nrow(sh$listing$listings)) {
    g <- withr::local_tempfile(fileext = ".xlsx", .local_envir = env)
    tfl_write_listing_spec(tfl_listing_spec(sh$listing$listings, sh$listing$listing_cols), g)
    lf <- tfl_read_listing_spec(g)
    sh$listing$listings <- lf$listings
    sh$listing$listing_cols <- lf$listing_cols
  }
  sh
}

rt_trip <- function(d, route = "memory", sh = NULL, env = parent.frame()) {
  # (nothing said aloud: a warning is a key that does not come back)
  sh <- sh %||% expect_no_warning(suppressMessages(tfl_sheets_from_yaml(d)))
  if (identical(route, "workbook")) sh <- rt_book(sh, env)
  to <- withr::local_tempdir(.local_envir = env)
  # (a convert writes no series copy: the study keeps the copy it had)
  copy_series_templates(to, series = "tflspec_v1")
  copy_series_from(d, to)
  suppressMessages(tfl_yaml_from_sheets(sh, to, overwrite = TRUE))
  list(sh = sh, to = to)
}

# an item as a key: its verb and its arguments as written to YAML, in their
# order; R text as R reads it (a guard's '0' and "0" are one guard)
rt_canon <- function(x) {
  if (inherits(x, "tfl_r")) {
    return(paste(unlist(lapply(parse(text = as.character(x), keep.source = FALSE), deparse)),
                 collapse = " "))
  }
  if (is.list(x)) {
    a <- attributes(x)
    x <- lapply(unclass(x), rt_canon)
    if (!is.null(a$names)) names(x) <- a$names
  }
  x
}
rt_key <- function(items, sorted = FALSE) {
  vapply(items, function(it) {
    a <- rt_canon(it$args)
    # (sorted: the named arguments by name, as the sheets may give them back)
    if (sorted && length(a)) {
      nm <- names(a) %||% rep("", length(a))
      a <- a[order(nzchar(nm), nm)]
    }
    paste(it$fn, paste(deparse(a), collapse = " "))
  }, "")
}

rt_report <- function(d, id) suppressMessages(tfl_read_outputs(d))[[id]]

# a report's data as the sheets give it back: a listing's analysis set is its
# data's own, else `common: population` (the planner row's population
# column, read back into data)
rt_data <- function(o) {
  d <- o$data
  # (a listing that prints a data row: its set is the row's, spec 9-3)
  if (identical(o$kind, "listing") && is.list(d) && is.null(d$population) && is.null(d[["data"]]) &&
      !is.null(o$common$population)) {
    at <- match("dataset", names(d), nomatch = length(d))
    d <- append(d, list(population = o$common$population), after = at)
  }
  d
}

# a program with each call's named arguments in one order, and its
# statements too: the sheets give a call's named arguments back in their own
# order, which is the same call (and plan_levels()' code lists, at the head,
# follow its arguments)
rt_sorted <- function(code) {
  srt <- function(e) {
    if (!is.call(e)) return(e)
    a <- as.list(e)
    args <- lapply(a[-1L], function(x) if (missing(x)) x else srt(x))
    nm <- names(args) %||% rep("", length(args))
    o <- order(nzchar(nm), nm)
    as.call(c(list(srt(a[[1L]])), args[o]))
  }
  ex <- parse(text = code, keep.source = FALSE)
  sort(vapply(ex, function(e) paste(deparse(srt(e)), collapse = "\n"), ""))
}

rt_code <- function(d, id) {
  out <- tfl_resolve_output(rt_report(d, id), tfl_read_study_spec(d))
  suppressMessages(tfl_content_code(out, pipe = "|>"))
}

# the report read back is the report: its items (as a set: the reader puts
# normalize_ard() first), its data, and its program as text
rt_same <- function(d, to, id, info) {
  a <- rt_report(d, id)
  b <- rt_report(to, id)
  expect_setequal(rt_key(b$content), rt_key(a$content))
  expect_identical(length(b$content), length(a$content), info = info)
  expect_identical(rt_canon(b$data), rt_canon(rt_data(a)), info = info)
  expect_identical(rt_code(to, id), rt_code(d, id), info = info)
}

rt_cases <- list(
  columns = rt_table(list(rt_nz, rt_head, tfl_item("plan_columns", list(
    column_widths_twips = list(3000L, 1500L, 1500L), cell_format = tfl_r("function(x) toupper(x)"))))),
  columns_with_widths = rt_table(list(rt_nz, rt_head, tfl_item("plan_columns", list(
    widths = list(row_label = 3, .values = 2), column_widths_twips = list(3000L, 1500L, 1500L),
    cell_format = tfl_r("function(x) toupper(x)"))))),
  col_header = rt_table(list(rt_nz, rt_head, tfl_item("plan_col_header", list(
    span = "TRT01A", header_sep = " / ")))),
  normalize_ard = rt_table(list(tfl_item("normalize_ard", list(
    keys = list("TRT01A"), hierarchy = list("AEBODSYS", "AEDECOD", "AESEV"),
    drop_contexts = list("attributes"), drop_key_variables = TRUE)), rt_head)),
  normalize_ard_empty = rt_table(list(rt_nz, rt_head)),
  table_steps = rt_table(list(rt_nz, rt_head),
                         steps = list(tfl_r("data <- data[data$variable != \"AGE\", ]"),
                                      tfl_r("data <- data[order(data$variable), ]"))),
  paginate_cols = rt_table(list(rt_nz, rt_head, tfl_item("plan_paginate_cols", list(
    every = 3L, col_header = tfl_r("rtfreporter::rtf_col_header(c(\"A\", \"B\", \"C\"))"))))),
  # (plan_labels() in one card: a code SPEC writes a verb that does not
  # stack once; its two forms)
  labels_named = rt_table(list(rt_nz, rt_head, tfl_item("plan_labels", list(AGE = "Age, years", SEX = "Sex")))),
  labels_variable = rt_table(list(rt_nz, rt_head,
                                  tfl_item("plan_labels", list(variable = list(AGE = "Age (y)", SEX = "Sex"))))),
  listing_step = rt_listing(list(tfl_r("data <- data[data$AGE >= 18, ]"))),
  listing_steps = rt_listing(list(tfl_r("data <- data[data$AGE >= 18, ]"),
                                  tfl_r("data <- data[order(data$AGE), ]"))))

test_that("each key of the issue's first table comes back, and the program is the same text", {
  skip_if_not_installed("openxlsx")
  skip_if_not_installed("readxl")
  for (nm in names(rt_cases)) {
    o <- rt_cases[[nm]]
    d <- rt_study(list(o))
    for (route in c("memory", "workbook")) {
      r <- rt_trip(d, route)
      rt_same(d, r$to, o$id, info = paste(nm, route))
      # (kept, so nothing is said lost)
      expect_false(any(r$sh$not_converted$output %in% o$id), info = paste(nm, route))
    }
  }
})

test_that("what the sheets cannot say is in content_more, what they can is on them", {
  d <- rt_study(list(rt_cases$columns_with_widths))
  sh <- suppressMessages(tfl_sheets_from_yaml(d))
  tb <- sh$table$tables
  cm <- tb$content_more[tb$output_id %in% "T-1"]
  expect_match(cm, "column_widths_twips", fixed = TRUE)
  expect_match(cm, "cell_format", fixed = TRUE)
  expect_false(grepl("widths:\n", cm, fixed = TRUE))
  cl <- sh$table$columns
  expect_identical(cl$rel_width[cl$output_id %in% "T-1"], c("3", "2"))
  # (a normalize_ard() with arguments no column says: in content_more)
  sh <- suppressMessages(tfl_sheets_from_yaml(rt_study(list(rt_cases$normalize_ard))))
  tb <- sh$table$tables
  expect_match(tb$content_more[tb$output_id %in% "T-1"], "drop_key_variables: true", fixed = TRUE)
  # (a listing's two R steps: its data row of code, on the analysis data
  # sheet as R; nothing on the planner row, spec 9-3)
  sh <- suppressMessages(tfl_sheets_from_yaml(rt_study(list(rt_cases$listing_steps))))
  expect_true(is.na(sh$planner$process_code[sh$planner$output_id %in% "L-1"]))
  ad <- sh$ard$analysis_data
  pc <- ad$code[ad$output_id %in% "L-1" & ad$data_id %in% "adsl_sub"]
  expect_identical(pc, paste("data <- adsl_base", "data <- data[data$AGE >= 18, ]",
                             "data <- data[order(data$AGE), ]", "data", sep = "\n"))
  expect_length(parse(text = pc), 4L)
  expect_identical(sh$listing$listings$data[sh$listing$listings$output_id %in% "L-1"], "adsl_sub")
})

test_that("a cell edited after writing still takes effect next to content_more", {
  d <- rt_study(list(rt_cases$columns_with_widths))
  sh <- suppressMessages(tfl_sheets_from_yaml(d))
  cl <- sh$table$columns
  cl$rel_width[cl$output_id %in% "T-1" & cl$column %in% "row_label"] <- "4"
  sh$table$columns <- cl
  r <- rt_trip(d, sh = sh)
  pc <- Filter(function(it) identical(it$fn, "plan_columns"), rt_report(r$to, "T-1")$content)
  expect_length(pc, 1L)
  expect_equal(pc[[1L]]$args$widths$row_label, 4)
  expect_identical(names(pc[[1L]]$args), c("widths", "column_widths_twips", "cell_format"))
})

# ---- every table and listing template ----------------------------------------
# Expanded with its example arguments, written to YAML and read back (the
# form a study keeps it in), then through the sheets.  The program is the
# same but for the order of a call's named arguments (the shift tables'
# plan_levels() come back in the sheets' order).  Two differences
# belong to the issue's other tables and are left out of the program's
# comparison: a records table's data (pk_conc, "Data of a table") and a
# report's own `style:` (stf_t02_demog, "Shared files").
rt_open <- c(pk_conc = "data of a records table (#689, Data of a table)",
             stf_t02_demog = "a report's style: (#689, Shared files)")

test_that("every table and listing template comes back as it was expanded", {
  skip_if_not_installed("openxlsx")
  s <- tfl_read_study_spec(system.file("extdata", "spec-yaml", package = "tflspec"))
  tt <- tfl_templates()
  tt <- tt[tt$kind %in% c("table", "listing"), , drop = FALSE]
  # (the walk is not empty: tables and listings both)
  expect_true(all(c("table", "listing") %in% tt$kind))
  for (i in seq_len(nrow(tt))) {
    nm <- tt$name[i]
    ex <- tflspec:::.tpl_get(nm, "test")$example %||% tflspec:::.tpl_examples[[nm]] %||% list()
    pop <- ex$population %||% "SAF"
    ex$population <- NULL
    o <- tfl_output("X-1", tt$kind[i], label = nm, common = list(population = pop),
                    template = list(name = nm, args = ex))
    e <- suppressMessages(suppressWarnings(tfl_template_to_spec(o, s)))
    f <- withr::local_tempfile(fileext = ".yml")
    tfl_write_output(e, f)
    e <- suppressMessages(tfl_read_output(f))
    # (each template makes content; the sheets say nothing aloud)
    expect_gt(length(e$content), 0L)
    sh <- expect_no_warning(suppressMessages(tfl_sheets_from_spec(s, list(`X-1` = e))), message = nm)
    to <- withr::local_tempdir()
    # (a convert writes no series copy: the study keeps the copy it had)
    copy_series_templates(to, series = "tflspec_v1")
    copy_series_from(system.file("extdata", "spec-yaml", package = "tflspec"), to)
    suppressMessages(suppressWarnings(tfl_yaml_from_sheets(sh, to, overwrite = TRUE)))
    b <- suppressMessages(suppressWarnings(tfl_read_outputs(to)))[["X-1"]]
    expect_setequal(rt_key(b$content, sorted = TRUE), rt_key(e$content, sorted = TRUE))
    expect_identical(length(b$content), length(e$content), info = nm)
    expect_false(any(grepl("does not come back|the sheets give it", sh$not_converted$reason)), info = nm)
    if (nm %in% names(rt_open)) next
    expect_identical(rt_canon(b$data), rt_canon(rt_data(e)), info = nm)
    code <- function(x, st) suppressMessages(tfl_content_code(tfl_resolve_output(x, st), pipe = "|>"))
    expect_identical(rt_sorted(code(b, tfl_read_study_spec(to))), rt_sorted(code(e, s)), info = nm)
  }
})

test_that("what does not come back even as YAML is said, by report and verb", {
  # (a bridge that writes an item the report does not have: the check reads
  # it back and says so, it is not taken silently)
  extra <- function(items, id) {
    tflspec:::.plan_sheets_from_content(c(items, list(tfl_item("plan_total", list(label = "All")))), id)
  }
  r <- tflspec:::.sheets_said(list(rt_head), list(), "T-1", extra)
  expect_match(r$unkept, "plan_total(): the sheets give it", fixed = TRUE)
  expect_true(all(r$unkept %in% r$notes))
  # (the package's bridge: nothing to say for a plain table)
  r <- tflspec:::.sheets_said(list(rt_head), list(), "T-1", tflspec:::.plan_sheets_from_content)
  expect_length(r$unkept, 0L)
})

# ---- the forms the bridge writes, read back as written (review M1) -----------
# Header `lines` are written as header rows and plan_labels(AGE = ) as the
# variables sheet's labels: they stay in the grids, content_more marks the
# form (`lines: !sheet`), and an edit in the grid is the value.

rt_sample <- function(env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  file.copy(list.files(system.file("extdata", "spec-yaml", package = "tflspec"), full.names = TRUE),
            d, recursive = TRUE)
  d
}
# (NA: the study's default cards, its copied series' standard_table_style)
rt_items <- function(d, id, fn) {
  x <- if (is.na(id)) {
    tflspec:::.series_style_below(suppressMessages(tfl_read_study_spec(d)), "tflspec_v1/standard_letter+standard_table_style",
                                  "table")$content
  } else {
    rt_report(d, id)$content
  }
  Filter(function(it) identical(it$fn, fn), x)
}

test_that("the sample's labels stay in the grids, and the program is the same text", {
  # (the sheets hold reports only: the sample's default header is its copied
  # series' standard_table_style, a series edit, not rows with no output_id; #1078)
  d <- rt_sample()
  sh <- expect_no_warning(suppressMessages(tfl_sheets_from_yaml(d)))
  h <- sh$table$col_header
  expect_false(any(is.na(h$output_id)))
  v <- sh$table$variables
  expect_identical(v$label[v$output_id %in% "T-14-1-1"],
                   c("Age (years)", "Age group, n (%)", "Sex, n (%)", "Race, n (%)", "Baseline ECOG, n (%)"))
  tb <- sh$table$tables
  cm <- tb$content_more[tb$output_id %in% "T-14-1-1"]
  expect_match(cm, "AGE: !sheet", fixed = TRUE)
  expect_false(grepl("Age (years)", cm, fixed = TRUE))
  expect_identical(nrow(sh$not_converted[!sh$not_converted$part %in% c("codelists", "adam_meta"), ]), 0L)
  for (route in c("memory", "workbook")) {
    r <- rt_trip(d, route)
    # (as a set: the sheets give the items in the plan's order)
    expect_setequal(rt_key(rt_report(r$to, "T-14-1-1")$content), rt_key(rt_report(d, "T-14-1-1")$content))
    # (the default cards are the series copy's, which the round trip keeps)
    expect_identical(rt_key(rt_items(r$to, NA, "plan_col_header")), rt_key(rt_items(d, NA, "plan_col_header")))
  }
  # the program: the sample's label form in a table of its own, the same text
  # after the round trip
  d2 <- rt_study(list(rt_table(list(rt_nz, rt_head, tfl_item("plan_labels", list(
    AGE = "Age (years)", SEX = "Sex, n (%)"))))))
  for (route in c("memory", "workbook")) rt_same(d2, rt_trip(d2, route)$to, "T-1", info = route)
})

test_that("a grid edit of a label takes effect: one form", {
  # (a header row's edit, the report's own: test-table-sheet-rest.R)
  d <- rt_sample()
  sh <- suppressMessages(tfl_sheets_from_yaml(d))
  v <- sh$table$variables
  v$label[v$output_id %in% "T-14-1-1" & v$variable %in% "AGE"] <- "Age, years"
  # (a row added in the grid: a heading of `variable`)
  v[nrow(v) + 1L, ] <- NA
  v$output_id[nrow(v)] <- "T-14-1-1"
  v$variable[nrow(v)] <- "BMIBL"
  v$label[nrow(v)] <- "BMI"
  sh$table$variables <- v
  for (route in c("memory", "workbook")) {
    r <- rt_trip(d, route, sh = sh)
    lb <- rt_items(r$to, "T-14-1-1", "plan_labels")
    expect_length(lb, 1L)
    expect_identical(lb[[1L]]$args$AGE, "Age, years")
    expect_identical(lb[[1L]]$args$SEX, "Sex, n (%)")
    expect_identical(lb[[1L]]$args$variable$BMIBL, "BMI")
    expect_false("AGE" %in% names(lb[[1L]]$args$variable))
    # (the report as the plan reads it: its header in one form)
    out <- tfl_resolve_output(rt_report(r$to, "T-14-1-1"), tfl_read_study_spec(r$to))
    ch <- Filter(function(it) identical(it$fn, "plan_col_header"), out$content)
    expect_false(any(vapply(ch, function(it) all(c("header", "lines") %in% names(it$args)), NA)))
  }
})

test_that("an integer header line, and labels in both forms, come back as written", {
  hd <- tfl_item("plan_col_header", list(header = list(list(line = 1L, cols = "row_label", text = "Parameter"),
                                                       list(line = 1L, cols = ".values", text = "{col}"))))
  lb <- tfl_item("plan_labels", list(variable = list(SEX = "Sex"), AGE = "Age"))
  d <- rt_study(list(rt_table(list(rt_nz, rt_head, lb, hd))))
  r <- rt_trip(d)
  expect_identical(rt_items(r$to, "T-1", "plan_col_header")[[1L]]$args$header[[1L]]$line, 1L)
  rt_same(d, r$to, "T-1", info = "header line, labels")
  # (both headings on the variables sheet: only AGE's form is marked)
  v <- r$sh$table$variables
  expect_identical(v$label[v$output_id %in% "T-1"], c("Sex", "Age"))
  cm <- r$sh$table$tables$content_more[r$sh$table$tables$output_id %in% "T-1"]
  expect_identical(cm, paste0("- normalize_ard: {}\n- plan_labels:\n    AGE: !sheet ''\n",
                              "- plan_col_header:\n    header: !sheet ''"))
})

# ---- data steps: process_code stays R (review M2) ------------------------------

test_that("several R steps are R in process_code, a separator line between them", {
  st <- list(tfl_r("data <- data[data$AGE >= 18, ]"), tfl_r("data <- data[order(data$AGE), ]"))
  expect_identical(tflspec:::.steps_cell(st), paste(
    "data <- data[data$AGE >= 18, ]", "# ---- step ----", "data <- data[order(data$AGE), ]", sep = "\n"))
  expect_identical(lapply(tflspec:::.steps_from_cell(tflspec:::.steps_cell(st)), as.character),
                   lapply(st, as.character))
  # (one step: as it was; a bare tfl_r is one step too)
  expect_identical(tflspec:::.steps_cell(st[1L]), "data <- data[data$AGE >= 18, ]")
  expect_identical(tflspec:::.steps_cell(st[[1L]]), "data <- data[data$AGE >= 18, ]")
  expect_identical(tflspec:::.steps_from_cell("x <- 1\r\ny <- 2"), list(tfl_r("x <- 1\ny <- 2")))
  # (an edit adding a step, as R: three steps)
  cell <- paste(tflspec:::.steps_cell(st), "# ---- step ----", "data$X <- 1", sep = "\n")
  expect_length(tflspec:::.steps_from_cell(cell), 3L)
  # the table's: R in the cell, the same steps after the trip; the
  # listing's: R in its data row of code (spec 9-3), the same after the trip
  for (nm in c("table_steps", "listing_steps")) {
    o <- rt_cases[[nm]]
    d <- rt_study(list(o))
    r <- rt_trip(d)
    pc <- r$sh$planner$process_code[r$sh$planner$output_id %in% o$id]
    if (identical(o$kind, "listing")) {
      ad <- r$sh$ard$analysis_data
      pc <- ad$code[ad$output_id %in% o$id & ad$data_id %in% "adsl_sub"]
      expect_length(parse(text = pc), 4L)
    } else {
      expect_length(parse(text = pc), 2L)
    }
    rt_same(d, r$to, o$id, info = nm)
  }
})

# a listing's rework steps on the sheets (the planner row's process_code):
# one R pipe on its records, its data row's `then`; other R, a row of its
# code after its records row -- the records, the steps, then the order, as
# the listing's program had them: the same data (spec 9-3)
test_that("a listing's R steps that are no one pipe: a row of their code after its records row, the same data", {
  skip_if_not_installed("haven")
  d <- rt_study(list(rt_cases$listing_step))
  dir.create(file.path(d, "adam"))
  a <- tflspec::adsl
  a$AGEX <- NULL
  haven::write_xpt(a, file.path(d, "adam", "adsl.xpt"))
  sh <- suppressMessages(tfl_sheets_from_yaml(d))
  # the sheets as a listing's were written: its dataset, its order, its
  # steps in process_code (the second reads what the first made, the order
  # what the steps made)
  ls <- sh$listing$listings
  at <- ls$output_id %in% "L-1"
  ls$data[at] <- NA
  ls$dataset[at] <- "ADSL"
  ls$population_id[at] <- "SAF"
  ls$sort[at] <- "AGEX | USUBJID"
  sh$listing$listings <- ls
  ad <- sh$ard$analysis_data
  sh$ard$analysis_data <- ad[!ad$output_id %in% "L-1", , drop = FALSE]
  pl <- sh$planner
  steps <- c("data <- data[data$AGE >= 18, ]", "data$AGEX <- 100 - data$AGE")
  pl$process_code[pl$output_id %in% "L-1"] <- paste(steps, collapse = "\n# ---- step ----\n")
  sh$planner <- pl
  r <- rt_trip(d, sh = sh)
  b <- rt_report(r$to, "L-1")
  expect_identical(b$data, list(source = "dataset", data = "adsl_sub"))
  rows <- b$ard$analysis_data
  expect_identical(vapply(rows, function(x) x$id, ""), c("adsl_base", "adsl_sub"))
  expect_identical(rows[[2L]]$from, "adsl_base")
  expect_identical(rows[[1L]][c("from", "population")], list(from = "ADSL", population = "SAF"))
  expect_null(rows[[1L]]$arrange)
  expect_identical(as.character(rows[[2L]]$code),
                   paste(c("data <- adsl_base", steps, "data |>\n  dplyr::arrange(AGEX, USUBJID)"),
                         collapse = "\n"))
  # the data it prints: the records of the set, the steps, then the order
  st <- tfl_read_study_spec(r$to)
  # (its data read where the study keeps it)
  got <- tflspec:::.listing_data_of(b, st, dir = d)
  want <- a[a$SAFFL %in% "Y" & a$AGE >= 18, , drop = FALSE]
  want$AGEX <- 100 - want$AGE
  want <- want[order(want$AGEX, want$USUBJID), , drop = FALSE]
  # (as values: the file read keeps its labels)
  expect_identical(as.vector(got$USUBJID), as.vector(want$USUBJID))
  expect_identical(as.numeric(got$AGEX), as.numeric(want$AGEX))
  # a step that is not R: no data row says it, the convert stops
  ls$content_more[at] <- tflspec:::.sheet_more_out(
    list(tfl_item("rework", list(steps = list(list(op = "filter", where = "AGE > 18"))))), items = TRUE)
  sh$listing$listings <- ls
  pl$process_code[pl$output_id %in% "L-1"] <- NA
  sh$planner <- pl
  expect_error(rt_trip(d, sh = sh), "its rework steps are not R: write them as R on its data rows",
               fixed = TRUE)
})

test_that("a step that is not R: process_code blank, the steps whole in content_more, said", {
  st <- list(tfl_r("data <- data[data$AGE >= 18, ]"), list(op = "filter", where = "AGE > 18"))
  # (a table's; a listing's records are data rows, whose steps are R: a step
  # that is not R stops its convert, the test above -- spec 9-3)
  for (o in list(rt_table(list(rt_nz, rt_head), steps = st))) {
    d <- rt_study(list(o))
    r <- rt_trip(d)
    expect_true(is.na(r$sh$planner$process_code[r$sh$planner$output_id %in% o$id]), info = o$kind)
    cm <- if (o$kind == "listing") r$sh$listing$listings$content_more else
      r$sh$table$tables$content_more[r$sh$table$tables$output_id %in% o$id]
    expect_match(cm, "- rework:", fixed = TRUE)
    expect_match(r$sh$not_converted$reason[r$sh$not_converted$output %in% o$id], "a step that is not R",
                 fixed = TRUE)
    expect_identical(rt_canon(rt_report(r$to, o$id)$data), rt_canon(rt_data(rt_report(d, o$id))), info = o$kind)
    expect_identical(rt_key(rt_report(r$to, o$id)$content), rt_key(rt_report(d, o$id)$content), info = o$kind)
  }
})

# ---- the study's rounding: its one reader, both ways (canon 1.33) -----------------
# (the study's rounding is what .study_rounding() reads: spec/options.yml
# `rounding:`, which rt_study() writes.  The round trip keeps no rounding of
# its own: the study sheet's key `rounding` is the study's, and the converter
# writes it back to options.yml.)

rt_rounding <- function(d) tflspec:::.study_rounding(suppressMessages(tfl_read_study_spec(d)))

test_that("the study's rounding goes to the study sheet and back, for a table and a listing", {
  for (o in list(rt_table(list(rt_nz, rt_head)), rt_listing(list(tfl_r("data <- data[data$AGE >= 18, ]"))))) {
    d <- rt_study(list(o))
    expect_identical(rt_rounding(d), "sas", info = o$kind)
    for (route in c("memory", "workbook")) {
      r <- rt_trip(d, route)
      st <- r$sh$table$study
      expect_identical(st$value[st$key %in% "rounding"], "sas", info = paste(o$kind, route))
      expect_identical(rt_rounding(r$to), "sas", info = paste(o$kind, route))
      # (no card of the defaults or of the report holds it: options.yml does)
      expect_length(rt_items(r$to, NA, "plan_digits"), 0L)
      expect_length(rt_items(r$to, o$id, "plan_digits"), 0L)
      expect_true("rounding: sas" %in% readLines(file.path(r$to, "spec", "options.yml")))
      expect_identical(nrow(r$sh$not_converted), 0L, info = paste(o$kind, route))
      rt_same(d, r$to, o$id, info = paste(o$kind, route))
    }
  }
})

test_that("an old study.yml `settings: rounding` stops the round trip, naming options.yml", {
  for (o in list(rt_table(list(rt_nz, rt_head)), rt_listing(list(tfl_r("data <- data[data$AGE >= 18, ]"))))) {
    d <- rt_study(list(o))
    y <- readLines(file.path(d, "study.yml"))
    writeLines(append(y, "  rounding: sas", after = match("settings:", y)), file.path(d, "study.yml"))
    # (the keys v2 stop, #1028: its family is the old forms' too)
    err <- expect_error(suppressMessages(tfl_sheets_from_yaml(d)), class = "tflspec_spec_form")
    expect_match(conditionMessage(err), "spec/options.yml `rounding: sas`", fixed = TRUE)
  }
})

test_that("a rounding edited on the study sheet is the study's, for a table and a listing", {
  for (o in list(rt_table(list(rt_nz, rt_head)), rt_listing(list(tfl_r("data <- data[data$AGE >= 18, ]"))))) {
    d <- rt_study(list(o))
    sh <- suppressMessages(tfl_sheets_from_yaml(d))
    st <- sh$table$study
    st$value[st$key %in% "rounding"] <- "r"
    sh$table$study <- st
    for (route in c("memory", "workbook")) {
      r <- rt_trip(d, route, sh = sh)
      expect_identical(rt_rounding(r$to), "r", info = paste(o$kind, route))
      # (and back to the sheets: the study sheet says it again)
      st2 <- suppressMessages(tfl_sheets_from_yaml(r$to))$table$study
      expect_identical(st2$value[st2$key %in% "rounding"], "r", info = paste(o$kind, route))
      expect_length(rt_items(r$to, o$id, "plan_digits"), 0L)
    }
  }
})

# ---- an argument on both sides, a reader error, holding (review S1-S3) --------

test_that("an argument on both sides is one: the grid's edit wins, and that is said", {
  d <- rt_study(list(rt_table(list(rt_nz, rt_head, tfl_item("plan_columns", list(
    widths = list(row_label = 3), sep = " / "))))))
  sh <- suppressMessages(tfl_sheets_from_yaml(d))
  tb <- sh$table$tables
  i <- which(tb$output_id %in% "T-1")
  expect_match(tb$content_more[i], "sep: ' / '", fixed = TRUE)
  expect_true(is.na(tb$sep[i]))
  rt_same(d, rt_trip(d, sh = sh)$to, "T-1", info = "sep kept")
  tb$sep[i] <- "|"
  sh$table$tables <- tb
  r <- rt_trip(d, sh = sh)
  pc <- rt_items(r$to, "T-1", "plan_columns")
  expect_length(pc, 1L)
  expect_identical(pc[[1L]]$args$sep, "|")
  nc <- readLines(file.path(r$to, "spec", "_not_converted.yml"))
  expect_true(any(grepl("plan_columns(sep): on the sheets and in content_more", nc, fixed = TRUE)))
})

test_that("a reader error is said, and only the items it comes from are kept whole", {
  bad <- function(items, id) {
    sp <- tflspec:::.plan_sheets_from_content(items, id)
    if (any(vapply(items, function(it) identical(it$fn, "plan_total"), NA))) sp$tables$total_position <- "nowhere"
    sp
  }
  items <- list(rt_head, tfl_item("plan_total", list(label = "All")),
                tfl_item("plan_columns", list(widths = list(row_label = 3))))
  r <- tflspec:::.sheets_said(items, list(), "T-1", bad)
  expect_identical(vapply(r$more, function(it) it$fn, ""), "plan_total")
  expect_match(r$notes, "could not be read back from the sheets (`tables$total_position`", fixed = TRUE)
  expect_length(r$unkept, 0L)
  expect_identical(r$sp$columns$rel_width, "3")
})

test_that("only the arguments that differ are held; two unwritable values are not one", {
  said <- function(items) tflspec:::.sheets_said(items, list(), "T-1", tflspec:::.plan_sheets_from_content)
  r <- said(list(rt_head, tfl_item("plan_columns", list(widths = list(row_label = 3), sep = " / ",
                                                        decimal = ".values"))))
  expect_identical(lapply(r$more, function(it) names(it$args)), list("sep"))
  expect_identical(r$sp$columns$rel_width[r$sp$columns$column %in% "row_label"], "3")
  # (the argument missing from what is read back first: `AGE`, a text a cell
  # does not keep, is held; `variable` then comes back and stays on the sheet)
  r <- said(list(rt_head, tfl_item("plan_labels", list(variable = list(SEX = "Sex"), AGE = "Age "))))
  expect_identical(lapply(r$more, function(it) it$args), list(list(AGE = "Age ")))
  expect_identical(r$sp$variables$label, "Sex")
  # (two values the program cannot write, with the same error: not the same)
  code <- tflspec:::.sheets_code
  expect_match(code("plan_labels", list(AGE = quote(nofn(1)))), "^<unwritable>")
  expect_false(identical(code("plan_labels", list(AGE = quote(nofn(1)))),
                         code("plan_labels", list(AGE = quote(nofn(2))))))
  expect_identical(code("plan_labels", list(AGE = quote(nofn(1)))), code("plan_labels", list(AGE = quote(nofn(1)))))
})

test_that("normalize_ard(stack_sep = ) with no stack: no stack cell (no partial match)", {
  o <- rt_table(list(tfl_item("normalize_ard", list(stack_sep = " - ")), rt_head))
  d <- rt_study(list(o))
  r <- rt_trip(d)
  tb <- r$sh$table$tables
  expect_true(is.null(tb$stack) || is.na(tb$stack[tb$output_id %in% "T-1"]))
  expect_match(tb$content_more[tb$output_id %in% "T-1"], "stack_sep: ' - '", fixed = TRUE)
  rt_same(d, r$to, "T-1", info = "stack_sep")
})

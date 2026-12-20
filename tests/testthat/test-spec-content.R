# A spec's content -- items, one a function call -- to code (tfl_content_code()),
# the schema it is checked against (tfl_schema(), tfl_schema_check()), and the
# bridge between it and the sheets of a table workbook, both ways.

ext_spec <- function(name) system.file("extdata", "ard-spec", name, package = "tflspec")

test_that("a table workbook, through its content and back, writes the same code", {
  for (f in c("AE.xlsx", "DM.xlsx", "LB.xlsx", "ORR.xlsx", "PK.xlsx")) {
    sp <- tfl_read_table_spec(ext_spec(f))
    for (id in unique(stats::na.omit(sp$tables$output_id))) {
      items <- tflspec:::.plan_content_from_sheets(sp, id)
      expect_true(all(vapply(items, inherits, NA, "tfl_item")))
      expect_identical(items[[1L]]$fn, "table_plan")
      back <- tflspec:::.plan_sheets_from_content(items, id)
      expect_length(attr(back, "not_converted"), 0L)
      expect_identical(tfl_table_code(back, id), tfl_table_code(sp, id))
    }
  }
})

test_that("the bridge's items hold the spec's forms, not R's", {
  sp <- tfl_read_table_spec(ext_spec("AE.xlsx"))
  items <- tflspec:::.plan_content_from_sheets(sp, "AE")
  by <- stats::setNames(items, vapply(items, `[[`, "", "fn"))
  # plan_sort's keys under `keys`, no unnamed argument
  expect_identical(by$plan_sort$args$keys[1:2], c(".overall", "group1"))
  # a named vector as a map
  expect_true(is.list(by$plan_columns$args$widths))
  # the header's data frame as rows of fields
  expect_true(is.list(by$plan_col_header$args$header))
  expect_identical(by$plan_col_header$args$header[[1L]]$line, "1")
})

test_that("tfl_content_code(): a resolved spec file's table, its inherited items marked", {
  d <- system.file("extdata", "spec-yaml", package = "tflspec")
  st <- tfl_read_study_spec(d)
  out <- tfl_resolve_output(tfl_read_outputs(d)[[1L]], st)
  code <- tfl_content_code(out, pipe = "|>")
  # (BIGN's lines first: its rows out of the table's data, its n for the header)
  expect_match(code[1L], "^# BIGN", perl = TRUE)
  # (a table's making card first, canon 12-01: the ARD normalized, then the plan)
  expect_true(any(grepl("^plan <- ard [|]>$", code, perl = TRUE)))
  expect_true(any(grepl("^  normalize_ard[(][)] [|]>$", code, perl = TRUE)))
  expect_true(any(grepl("^  table_plan[(]cols = \"TRT01A\"", code, perl = TRUE)))
  expect_true(any(grepl("# (study default)", code, fixed = TRUE)))
  expect_true(any(grepl("plan_cell_style(where = ~ p > 0.5, bold = TRUE)", code, fixed = TRUE)))
  expect_true(any(grepl("border_header = rtf_border(top = TRUE, bottom = TRUE)", code, fixed = TRUE)))
  # a statistic named N (or n) is not YAML's false
  expect_false(any(grepl("\"FALSE\"", code, fixed = TRUE)))
  expect_true(any(grepl("N = 0", code, fixed = TRUE)))
  # an !unset left over is an error, not a silent NULL
  bad <- out
  bad$content[[2L]]$args$x <- tfl_unset()
  expect_error(tfl_content_code(bad), "!unset")
  expect_error(tfl_content_code(list()), "tfl_output")
})

test_that("tfl_content_code(): the content runs as the plan the code writes", {
  skip_if_not_installed("cards")
  ard <- cards::ard_stack(cards::ADSL, .by = ARM, cards::ard_tabulate(variables = SEX))
  data <- rtfreporter::normalize_ard(ard)
  out <- spec_output("table", "T-1", content = list(
    tfl_item("table_plan", list(cols = "ARM", rows = list(group = "variable"))),
    tfl_item("plan_cells", list(categorical = "{n} ({p:.1f%})")),
    tfl_item("plan_sort", list(keys = "-n"))))
  code <- tfl_content_code(out, pipe = "|>")
  env <- study_env()
  env$data <- data
  eval(parse(text = c("library(rtfreporter)", code)), env)
  expect_s3_class(env$plan, "table_plan")
})

test_that("tfl_schema(): the 13 functions of `...` have their grammar", {
  dots13 <- c("plan_cells", "plan_digits", "plan_levels", "plan_labels", "plan_nest",
              "plan_stat_groups", "plan_hide", "plan_sort", "plan_titles",
              "plan_footnotes", "plan_after", "plan_filter", "plan_compare")
  s <- tfl_schema()
  expect_true(all(dots13 %in% names(s)))
  for (f in dots13) expect_false(is.null(s[[f]]$dots), info = f)
  expect_identical(tfl_schema("rtfreporter::plan_sort")$dots$key, "keys")
  expect_null(tfl_schema("no_such_fn"))
  # every type parses
  for (f in names(s)) {
    for (a in c(list(s[[f]]$dots), s[[f]]$args)) {
      if (!is.null(a$type)) expect_type(tflspec:::.schema_type(a$type), "list")
    }
  }
})

test_that("tfl_schema_check(): a wrong argument or value is said, a right one passes", {
  ok <- tfl_schema_check(tfl_item("plan_sort", list(keys = c("-n", "SOC"), stat = "n")))
  expect_identical(nrow(ok), 0L)
  p <- tfl_schema_check(tfl_item("plan_sort", list(keys = "-n", sortt = 1)))
  expect_identical(p$arg, "sortt")
  expect_match(p$message, "no argument")
  p <- tfl_schema_check(tfl_item("plan_paginate_rows", list(max_rows = "many")))
  expect_identical(p$arg, "max_rows")
  expect_match(p$message, "integer")
  p <- tfl_schema_check(tfl_item("plan_cell_style", list(where = 5)))
  expect_match(p$message, "formula")
  expect_identical(nrow(tfl_schema_check(tfl_item("plan_cell_style",
    list(where = tfl_r("p > 0.5"), bold = TRUE)))), 0L)
  # named `...`: any key, the value's type checked
  expect_identical(nrow(tfl_schema_check(tfl_item("plan_labels", list(AGE = "Age")))), 0L)
  p <- tfl_schema_check(tfl_item("plan_labels", list(AGE = 1:3)))
  expect_identical(p$arg, "AGE")
  # a nested call of the right function
  expect_identical(nrow(tfl_schema_check(tfl_item("plan_style",
    list(border_header = tfl_call("rtf_border", list(top = TRUE)))))), 0L)
  p <- tfl_schema_check(tfl_item("no_such_fn", list()))
  expect_match(p$message, "neither the schema nor its package")
  # where the page names print (rtfreporter #672): one of three words
  expect_identical(nrow(tfl_schema_check(tfl_item("plan_paginate_group",
    list(heading_at = "section")))), 0L)
  expect_identical(tfl_schema_check(tfl_item("plan_paginate_rows",
    list(page_by = "arm", heading_at = "header")))$arg, "heading_at")
})

test_that("the sheets say what they cannot hold, and leave it out", {
  items <- list(
    tfl_item("table_plan", list(cols = "TRT", rows = list(group = "variable"))),
    tfl_item("plan_after", list(steps = tfl_r("function(x) x"))),
    tfl_item("plan_columns", list(widths = list(3, 2))))
  sp <- tflspec:::.plan_sheets_from_content(items, "T")
  nc <- attr(sp, "not_converted")
  expect_true(any(grepl("^plan_after:", nc)))
  expect_true(any(grepl("widths by position", nc, fixed = TRUE)))
  expect_identical(sp$tables$cols, "TRT")
})

test_that("versions: an unknown argument warns, a renamed one says its new name, a newer one warns", {
  old <- tflspec:::.schema_cache$all
  on.exit(assign("all", old, envir = tflspec:::.schema_cache), add = TRUE)
  s <- tfl_schema()
  s$plan_sort$args$sortkeys <- list(renamed_to = "keys", until = "rtfreporter 0.8.2.9040")
  s$plan_total$args$label$since <- "rtfreporter 99.0.0"
  assign("all", s, envir = tflspec:::.schema_cache)
  p <- tfl_schema_check(tfl_item("plan_sort", list(sortkeys = "-n")))
  expect_identical(p$level, "warning")
  expect_identical(p$message, "plan_sort(sortkeys = ) is now `keys` (since rtfreporter 0.8.2.9040).")
  expect_identical(tfl_schema_check(tfl_item("plan_sort", list(keys = "-n", sortt = 1)))$level, "warning")
  out <- spec_output("table", "T-1", content = list(
    tfl_item("table_plan", list(cols = "ARM")),
    tfl_item("plan_total", list(label = "Total"))))
  expect_warning(code <- tfl_content_code(out), "rtfreporter >= 99.0.0")
  expect_true(length(code) > 0L)                 # warned, not stopped
})

test_that("the bridge reads a workbook's defaults alone (NA), or a table's own rows (own = TRUE)", {
  sp <- tfl_read_table_spec(ext_spec("study.xlsx"))
  ids <- unique(stats::na.omit(sp$tables$output_id))
  d <- tflspec:::.plan_content_from_sheets(sp, NA)
  expect_false("table_plan" %in% vapply(d, `[[`, "", "fn"))
  o <- tflspec:::.plan_content_from_sheets(sp, ids[1L], own = TRUE)
  expect_identical(o[[1L]]$fn, "table_plan")
  a <- tflspec:::.plan_content_from_sheets(sp, ids[1L])
  expect_true(length(a) >= length(o))
})

test_that("a Rework comes after normalize_ard() and before the plan, as written, and runs the same", {
  skip_if_not_installed("cards")
  out <- spec_output("table", "T-1",
    data = list(source = "ard", object = "ard", steps = list(tfl_r(
      "data <- data[data$variable != \"RACE\", ]"))),
    content = list(
      tfl_item("normalize_ard", list()),
      tfl_item("table_plan", list(cols = "ARM", rows = list(group = "variable"))),
      tfl_item("plan_cells", list(categorical = "{n} ({p:.1f%})"))))
  code <- no_bign(tfl_content_code(out, pipe = "|>"))
  expect_identical(code[1:4], c("data <- ard |> normalize_ard()",
                                "data <- data[data$variable != \"RACE\", ]", "",
                                "plan <- table_plan(data, cols = \"ARM\", rows = c(group = \"variable\")) |>"))
  ard <- cards::ard_stack(cards::ADSL, .by = ARM,
                          cards::ard_tabulate(variables = c(SEX, RACE)))
  env <- study_env()
  env$ard <- ard
  eval(parse(text = c("library(rtfreporter)", code)), env)
  pages <- function(p) suppressMessages(rtfreporter::plan_apply(p, "table"))
  expect_identical(pages(env$plan), pages(spec_content_run(out, ard)))
  expect_false("RACE" %in% spec_content_run(out, ard)$data$variable)
  # the pipe operator follows `pipe`
  expect_identical(no_bign(tfl_content_code(out, pipe = "%>%"))[1L], "data <- ard %>% normalize_ard()")
  bad <- out
  bad$data$steps <- list(list(fn = "geom_point"))
  expect_error(tfl_content_code(bad), "are R")
})

test_that("a Rework does not normalize a second time: the defaults' normalization stays, the sheets' code", {
  # the study defaults' normalize_ard() and plan_cells(default =) layered
  # under a table with a Rework that relabels the normalized data
  defaults <- list(
    tfl_item("normalize_ard", list(), from = "defaults"),
    tfl_item("plan_cells", list(default = "{n} ({p:.1f%})"), from = "defaults"))
  own <- list(
    tfl_item("table_plan", list(cols = "ARM", rows = list(group = "variable"))),
    tfl_item("plan_cells", list(SEX = "{n}")),
    tfl_item("plan_labels", list(variable = list(SEX = "Sex"))))
  out <- spec_output("table", "T-1",
    data = list(source = "ard", object = "ard", steps = list(tfl_r(
      "data$.label[data$variable == \"SEX\"] <- \"Sex (n)\""))),
    content = tflspec:::.merge_content(defaults, own))
  code <- no_bign(tfl_content_code(out, pipe = "|>"))
  expect_identical(code[1:2], c("data <- ard |> normalize_ard()",
                                "data$.label[data$variable == \"SEX\"] <- \"Sex (n)\""))
  expect_identical(sum(grepl("normalize_ard", code, fixed = TRUE)), 1L)
  plan <- code[which(startsWith(code, "plan <-")):length(code)]
  plan <- plan[!grepl("# (study default)", plan, fixed = TRUE)]
  # the sheets path: the same content through the workbook's sheets
  # (the defaults' cells row first, as the sheets list it); its Rework is
  # the process_code, which the sheets keep as it is
  sp <- tflspec:::.plan_sheets_from_content(
    tflspec:::.content_drop_data_steps(out$content), "T-1")
  expect_identical(plan, no_bign(tfl_table_code(sp, "T-1", data = "data", pipe = "|>",
                                        normalize = FALSE)))
  skip_if_not_installed("cards")
  ard <- cards::ard_stack(cards::ADSL, .by = ARM, cards::ard_tabulate(variables = SEX))
  p <- suppressMessages(spec_content_run(out, ard))
  # the Rework's labels are there, on the normalized data
  expect_true("Sex (n)" %in% p$data$.label)
  expect_identical(p$data$.label[p$data$variable == "SEX"][1L], "Sex (n)")
})

test_that("a Rework keeps the content's normalize_ard() arguments; with none, `data <- ard`", {
  skip_if_not_installed("cards")
  ard <- cards::ard_stack(cards::ADSL, .by = ARM, cards::ard_tabulate(variables = c(SEX, RACE)))
  pages <- function(p) suppressMessages(rtfreporter::plan_apply(p, "table"))
  mk <- function(steps, norm = list(drop_key_variables = TRUE)) {
    content <- list(
      tfl_item("table_plan", list(cols = "ARM", rows = list(group = "variable"))),
      tfl_item("plan_cells", list(categorical = "{n} ({p:.1f%})")))
    if (!is.null(norm)) content <- c(list(tfl_item("normalize_ard", norm, from = "defaults")), content)
    spec_output("table", "T-1",
               data = list(source = "ard", object = "ard",
                           steps = if (!is.null(steps)) list(tfl_r(steps))),
               content = content)
  }
  run_code <- function(o) {
    env <- study_env()
    env$ard <- ard
    eval(parse(text = c("library(rtfreporter)", tfl_content_code(o, pipe = "|>"))), env)
    env$plan
  }
  # the arguments are written, and used: the Rework sees the data they made
  o <- mk("data <- data[data$variable != \"RACE\", ]")
  expect_identical(no_bign(tfl_content_code(o, pipe = "|>"))[1L], "data <- ard |> normalize_ard(drop_key_variables = TRUE)")
  plain <- mk("data <- data", norm = list())
  expect_identical(pages(spec_content_run(mk("data <- data"), ard)),
                   pages(spec_content_run(mk(NULL), ard)))
  expect_identical(spec_content_run(mk("data <- data"), ard)$data,
                   rtfreporter::normalize_ard(ard, drop_key_variables = TRUE))
  expect_false(identical(spec_content_run(plain, ard)$data,
                         rtfreporter::normalize_ard(ard, drop_key_variables = TRUE)))
  expect_identical(pages(run_code(o)), pages(spec_content_run(o, ard)))
  # no normalize_ard() item: the ARD as it is, a Rework that normalizes itself
  o <- mk("data <- normalize_ard(data)", norm = NULL)
  code <- no_bign(tfl_content_code(o, pipe = "|>"))
  expect_identical(code[1:2], c("data <- ard", "data <- normalize_ard(data)"))
  expect_identical(pages(run_code(o)), pages(spec_content_run(o, ard)))
  expect_identical(spec_content_run(o, ard)$data, spec_content_run(mk(NULL, norm = list()), ard)$data)
  expect_identical(spec_content_run(o, ard)$data, rtfreporter::normalize_ard(ard))
  # (a Rework that does not normalize it is rtfreporter's error, as in a program)
  o <- mk("data <- data[data$variable == \"SEX\", ]", norm = NULL)
  expect_identical(no_bign(tfl_content_code(o, pipe = "|>"))[1L], "data <- ard")
  expect_error(spec_content_run(o, ard), "NORMALIZED")
})

test_that("a Rework that never mentions `data` is an error, on both routes", {
  skip_if_not_installed("cards")
  ard <- cards::ard_stack(cards::ADSL, .by = ARM, cards::ard_tabulate(variables = SEX))
  out <- spec_output("table", "T-1",
    data = list(source = "ard", object = "ard", steps = list(tfl_r(
      "ard <- ard[ard$variable != \"RACE\", ]"))),
    content = list(
      tfl_item("normalize_ard", list()),
      tfl_item("table_plan", list(cols = "ARM", rows = list(group = "variable")))))
  expect_error(tfl_content_code(out), "the data.steps leave no `data`")
  expect_error(spec_content_run(out, ard), "the data.steps leave no `data`")
  # `data` anywhere in the steps is enough (a plain check)
  out$data$steps <- list(tfl_r("ard <- ard[ard$variable != \"RACE\", ]\ndata <- data"))
  expect_error(tfl_content_code(out), NA)
  expect_error(spec_content_run(out, ard), NA)
  # code that does not parse is not judged here: R's own message comes with the run
  out$data$steps <- list(tfl_r("ard <- (ard"))
  expect_error(tfl_content_code(out), NA)
  expect_error(spec_content_run(out, ard), "unexpected|end of input")
})

test_that("an old-style Rework (it normalizes itself) builds the table it built before", {
  skip_if_not_installed("cards")
  ard <- cards::ard_stack(cards::ADSL, .by = ARM, cards::ard_tabulate(variables = c(SEX, RACE)))
  pages <- function(p) suppressMessages(rtfreporter::plan_apply(p, "table"))
  cells <- list(
    tfl_item("table_plan", list(cols = "ARM", rows = list(group = "variable"))),
    tfl_item("plan_cells", list(categorical = "{n} ({p:.1f%})")))
  # what it built before: the Rework's own `data`, planned as it is
  want <- function(data) pages(rtfreporter::plan_cells(
    rtfreporter::table_plan(data, cols = "ARM", rows = c(group = "variable")),
    categorical = "{n} ({p:.1f%})"))
  norm <- rtfreporter::normalize_ard
  st <- c("data <- normalize_ard(ard)",
          "data <- normalize_ard(ard)\ndata <- data[data$variable != \"RACE\", ]",
          "data <- normalize_ard(ard, drop_key_variables = TRUE)\ndata <- data[data$variable == \"SEX\", ]")
  expected <- list(
    want(norm(ard)),
    want({d <- norm(ard); d[d$variable != "RACE", ]}),
    want({d <- norm(ard, drop_key_variables = TRUE); d[d$variable == "SEX", ]}))
  for (k in seq_along(st)) {
    # under the study default's normalize_ard() with other arguments, and with none
    for (items in list(c(list(tfl_item("normalize_ard", list(drop_contexts = "attributes"), from = "defaults")), cells),
                       c(list(tfl_item("normalize_ard", list(), from = "defaults")), cells), cells)) {
      o <- spec_output("table", "T-1",
                      data = list(source = "ard", object = "ard", steps = list(tfl_r(st[k]))),
                      content = items)
      expect_identical(pages(spec_content_run(o, ard)), expected[[k]])
      env <- study_env()
      env$ard <- ard
      eval(parse(text = c("library(rtfreporter)", tfl_content_code(o, pipe = "|>"))), env)
      expect_identical(pages(env$plan), expected[[k]])
    }
  }
})

test_that("a table of records, a report's own data code and a figure keep their steps alone; a listing's map with steps stops", {
  tp <- list(tfl_item("table_plan", list(cols = "ARM", rows = list(group = "variable"))))
  # source: dataset -- no ARD to normalize
  out <- spec_output("table", "T-1",
    data = list(source = "dataset", object = "ard", steps = list(tfl_r("data <- ard[ard$AGE > 70, ]"))),
    content = c(list(tfl_item("normalize_ard", list())), tp))
  expect_identical(no_bign(tfl_content_code(out, pipe = "|>")),
                   c("data <- ard[ard$AGE > 70, ]", "",
                     "plan <- table_plan(data, cols = \"ARM\", rows = c(group = \"variable\"))"))
  # source: code -- `data$code` is the step
  out <- spec_output("table", "T-1",
    data = list(source = "code", code = tfl_r("data <- normalize_ard(ard)\ndata <- data[data$variable == \"SEX\", ]")),
    content = c(list(tfl_item("normalize_ard", list())), tp))
  # (two statements: in a scope of their own that leaves `data`, A1)
  expect_identical(no_bign(tfl_content_code(out, pipe = "|>")),
                   c("data <- local({", "  data <- normalize_ard(ard)",
                     "  data <- data[data$variable == \"SEX\", ]", "  data", "})", "",
                     "plan <- table_plan(data, cols = \"ARM\", rows = c(group = \"variable\"))"))
  skip_if_not_installed("cards")
  ard <- cards::ard_stack(cards::ADSL, .by = ARM, cards::ard_tabulate(variables = c(SEX, RACE)))
  expect_identical(unique(spec_content_run(out, ard)$data$variable), "SEX")
  # a listing's map with steps is an old form: its steps are its row's `then:` (spec 9-3, SR0021)
  expect_error(spec_output("listing", "L-1",
    data = list(source = "ard", object = "ard", steps = list(tfl_r("data <- ard"))), content = tp),
    class = "tflspec_old_form")
})

test_that("a Rework starts from the output's own object name", {
  skip_if_not_installed("cards")
  ard <- cards::ard_stack(cards::ADSL, .by = ARM, cards::ard_tabulate(variables = c(SEX, RACE)))
  out <- spec_output("table", "T-1",
    data = list(source = "ard", object = "ard_t1", steps = list(tfl_r(
      "data <- data[data$variable != \"RACE\", ]"))),
    content = list(
      tfl_item("normalize_ard", list()),
      tfl_item("table_plan", list(cols = "ARM", rows = list(group = "variable")))))
  code <- no_bign(tfl_content_code(out, pipe = "|>"))
  expect_identical(code[1L], "data <- ard_t1 |> normalize_ard()")
  env <- study_env()
  env$ard_t1 <- ard
  eval(parse(text = c("library(rtfreporter)", code)), env)
  pages <- function(p) suppressMessages(rtfreporter::plan_apply(p, "table"))
  expect_identical(pages(env$plan), pages(spec_content_run(out, ard)))
  out$content <- out$content[-1L]
  expect_identical(no_bign(tfl_content_code(out, pipe = "|>"))[1L], "data <- ard_t1")
})

test_that("the content as the report's own code is written as it is and runs to `content`", {
  out <- spec_output("figure", "F-1",
                    data = list(source = "ard", object = "ard",
                                steps = list(tfl_r("data <- ard[ard$x > 1, , drop = FALSE]"))))
  out$content <- tfl_r("content <- nrow(data)\ncontent <- data.frame(n = content * 10)")
  expect_identical(no_bign(tfl_content_code(out)), c("data <- ard[ard$x > 1, , drop = FALSE]", "",
                                            "content <- nrow(data)",
                                            "content <- data.frame(n = content * 10)"))
  expect_identical(spec_content_run(out, data.frame(x = 1:3)), data.frame(n = 20))
  # (what the content leaves is held to the content contract, tflspec#1018)
  out$content <- tfl_r("content <- nrow(data)")
  expect_error(spec_content_run(out, data.frame(x = 1:3)), "`content` is integer", fixed = TRUE,
               class = "tfl_content_contract")
  out$content <- tfl_r("plan <- 1")
  expect_error(spec_content_run(out, data.frame(x = 1)), "leaves no `content`")
})

test_that("a data step of the report's own code is that code, whatever else data says", {
  out <- spec_output("figure", "F-1", data = list(
    source = "code", code = tfl_r("df <- ard\ndata <- df[df$x > 1, , drop = FALSE]"),
    steps = list(list(fn = "geom_point"))))
  out$content <- tfl_r("content <- data.frame(n = nrow(data))")
  # (two statements: in a scope of their own that leaves `data`, A1; the
  # content code itself as it is)
  expect_identical(tfl_content_code(out), c("data <- local({", "  df <- ard",
                                            "  data <- df[df$x > 1, , drop = FALSE]", "  data", "})",
                                            "", "content <- data.frame(n = nrow(data))"))
  expect_identical(spec_content_run(out, data.frame(x = 1:3)), data.frame(n = 2L))
})

test_that("a nested variable with no heading keeps its place after its parent, back from the content (#273)", {
  sp <- tfl_table_spec(
    tables = data.frame(output_id = "T-1", cols = "TRT01A", rows = "group = variable"),
    variables = data.frame(output_id = "T-1",
                           variable = c("AGE", "RACE", "ASIANSUB", "ETHNIC"),
                           label = c("Age", "Race", NA, "Ethnicity"),
                           order = c("1", "2", "3", "4"),
                           under = c(NA, NA, "RACE: Asian", NA)),
    cells = data.frame(output_id = "T-1", template = "{n}"))
  items <- .plan_content_from_sheets(sp, "T-1", own = TRUE)
  back <- .plan_sheets_from_content(items, "T-1")$variables
  ord <- stats::setNames(as.character(back$order), back$variable)
  expect_identical(unname(ord[c("AGE", "RACE", "ASIANSUB", "ETHNIC")]), c("1", "2", "3", "4"))
  expect_identical(back$under[back$variable == "ASIANSUB"], "RACE: Asian")
  # two children of one parent: in plan_nest's order, both after it
  v <- list(A = list(variable = "A", order = 1L), B = list(variable = "B", order = 2L),
            C1 = list(variable = "C1", under = "A: x"), C2 = list(variable = "C2", under = "A: y"))
  o <- .nest_order(v)
  expect_identical(vapply(o, `[[`, 0L, "order"), c(A = 1L, B = 4L, C1 = 2L, C2 = 3L))
})

test_that("the variables' order is plan_levels(variable = ), both ways; the labels keep their order", {
  sp <- tfl_table_spec(
    tables = data.frame(output_id = "T-1", cols = "TRT01A", rows = "group = variable"),
    variables = data.frame(output_id = "T-1", variable = c("SEX", "AGE", "RACE", "ASIANSUB"),
                           label = c("Sex", "Age", NA, NA), order = c("2", "1", "3", NA),
                           under = c(NA, NA, NA, "RACE: Asian")),
    cells = data.frame(output_id = "T-1", template = "{n}"))
  code <- tfl_table_code(sp)
  # the nested one has its place from plan_nest(); a code list of it no
  expect_true(any(grepl('plan_levels(variable = c("AGE", "SEX", "RACE"))', code, fixed = TRUE)))
  expect_false(any(grepl("cl_variable", code, fixed = TRUE)))
  expect_true(any(grepl('plan_labels(variable = c(AGE = "Age", SEX = "Sex"))', code, fixed = TRUE)))
  back <- .plan_sheets_from_content(.plan_content_from_sheets(sp, "T-1", own = TRUE), "T-1")
  ord <- stats::setNames(as.character(back$variables$order), back$variables$variable)
  expect_identical(unname(ord[c("AGE", "SEX", "RACE", "ASIANSUB")]), c("1", "2", "3", "4"))
  expect_length(attr(back, "not_converted"), 0L)
  # labels alone set no order, and come back in their order
  items <- list(tfl_item("table_plan", list(cols = "TRT01A", rows = c(group = "variable"))),
                tfl_item("plan_cells", list(default = "{n}")),
                tfl_item("plan_levels", list(TRT01A = c("B", "A"))),
                tfl_item("plan_labels", list(SEX = "Sex", AGE = "Age")))
  sh <- .plan_sheets_from_content(items, "T-1")
  expect_true(all(is.na(sh$variables$order)))
  expect_true(any(grepl('plan_labels(variable = c(SEX = "Sex", AGE = "Age"))', tfl_table_code(sh), fixed = TRUE)))
  expect_false(any(grepl("plan_levels(variable", tfl_table_code(sh), fixed = TRUE)))
  # the recommended order puts plan_levels() first (the values' order, then
  # their names); plan_levels() is read first wherever a file writes it
  # (an older file: plan_labels() first): the rows, and so the code lists,
  # keep their place
  sp2 <- tfl_table_spec(
    tables = data.frame(output_id = "T-1", cols = "TRT01A", rows = "group = variable"),
    variables = data.frame(output_id = "T-1", variable = c("TRT01A", "SEX", "AGE"),
                           label = c(NA, "Sex", "Age"), order = c(NA, "2", "1"),
                           levels = c("B | A", "F | M", NA)),
    cells = data.frame(output_id = "T-1", template = "{n}"))
  items2 <- .plan_content_from_sheets(sp2, "T-1", own = TRUE)
  fns <- vapply(items2, `[[`, "", "fn")
  expect_lt(match("plan_levels", fns), match("plan_labels", fns))
  back2 <- .plan_sheets_from_content(items2, "T-1")
  expect_identical(back2$variables$variable, c("TRT01A", "SEX", "AGE"))
  expect_identical(tfl_table_code(back2), tfl_table_code(sp2))
  old <- c(items2[fns != "plan_levels" & seq_along(fns) <= match("plan_labels", fns)],
           items2[fns == "plan_levels"],
           items2[fns != "plan_levels" & seq_along(fns) > match("plan_labels", fns)])
  expect_lt(match("plan_labels", vapply(old, `[[`, "", "fn")), match("plan_levels", vapply(old, `[[`, "", "fn")))
  back3 <- .plan_sheets_from_content(old, "T-1")
  expect_identical(back3$variables$variable, c("TRT01A", "SEX", "AGE"))
  expect_identical(tfl_table_code(back3), tfl_table_code(sp2))
})

test_that("the recommended order: the mapping first, then the finishing (rank and stage)", {
  s <- .schema_all(figure = FALSE)
  verbs <- c("normalize_ard", "table_plan", "plan_cells", "plan_stat_groups", "plan_total",
             "plan_compare", "plan_filter", "plan_levels", "plan_labels", "plan_nest",
             "plan_digits", "plan_sort", "plan_col_header", "plan_stub", "plan_blanks",
             "plan_paginate_rows", "plan_paginate_group", "plan_paginate_cols", "plan_row_group",
             "plan_hide", "plan_columns", "plan_style", "plan_cell_style")
  ranks <- vapply(verbs, function(v) as.numeric(s[[v]]$rank), 0)
  expect_false(is.unsorted(ranks, strictly = TRUE))
  st <- vapply(verbs, function(v) tfl_schema(v)$stage, "")
  expect_true(all(st[1:7] == "mapping"))
  expect_true(all(st[-(1:7)] == "finishing"))
  # every figure function says its stage: the plot and layers, the settings, the output
  fig <- Filter(function(e) !is.null(e$figure), s)
  expect_true(all(vapply(fig, function(e) e$stage %in% c("mapping", "finishing", "output"), NA)))
  expect_identical(tfl_schema("rtfplot")$stage, "output")
  expect_identical(tfl_schema("scale_x_continuous")$stage, "finishing")
  expect_identical(tfl_schema("geom_line")$stage, "mapping")
  # the bridge writes the verbs in that order
  sp <- tfl_table_spec(
    tables = data.frame(output_id = "T", cols = "TRT", rows = "group = variable", sort = "-n",
                        total = "Total"),
    variables = data.frame(output_id = "T", variable = "AGE", label = "Age"),
    cells = data.frame(output_id = "T", template = "{n}"))
  fns <- vapply(.plan_content_from_sheets(sp, "T"), `[[`, "", "fn")
  r <- vapply(fns, function(f) as.numeric(s[[f]]$rank), 0)
  expect_false(is.unsorted(r))
  expect_true(match("plan_cells", fns) < match("plan_labels", fns))
  expect_true(match("plan_total", fns) < match("plan_sort", fns))
})

test_that("a value's labels: a column the plan makes, by its code list; one named vector as the map", {
  # plan_labels(c(AGE = ...)) -- one named vector, as rtfreporter takes it
  a <- tfl_args_from_r("plan_labels", 'c(AGE = "Age (years)", SEX = "Sex, n (%)")')
  expect_identical(unclass(a)[c("AGE", "SEX")], list(AGE = "Age (years)", SEX = "Sex, n (%)"))
  expect_identical(tfl_args_to_r("plan_labels", a), 'AGE = "Age (years)", SEX = "Sex, n (%)"')
  # a stack's column: its labels are the report's code list rows, and back
  items <- list(
    tfl_item("normalize_ard", list(stack = list(subgroup = c("ALL", "SEX", "AGEGR1")))),
    tfl_item("table_plan", list(cols = ".stat_group",
                                rows = c(arm = "TRT01A", grp1 = "subgroup", grp2 = "subgroup_level"),
                                label = NA)),
    tfl_item("plan_labels", list(subgroup = c(ALL = "All Subjects", SEX = "Sex"))))
  sh <- tflspec:::.plan_sheets_from_content(items, "T-1")
  expect_length(attr(sh, "not_converted"), 0L)
  expect_identical(sh$codelists$variable, c("subgroup", "subgroup"))
  expect_identical(sh$codelists$value, c("ALL", "SEX"))
  expect_identical(sh$codelists$label, c("All Subjects", "Sex"))
  sh$tables$stack <- "subgroup = ALL, SEX, AGEGR1"
  back <- tflspec:::.plan_content_from_sheets(sh, "T-1")
  fns <- vapply(back, `[[`, "", "fn")
  # labels only: a list naming some values does not drop the others (no plan_levels)
  expect_false("plan_levels" %in% fns)
  lb <- back[[which(fns == "plan_labels")]]$args
  expect_identical(unlist(lb$subgroup), c(ALL = "All Subjects", SEX = "Sex"))
  # a data variable's value labels are its code list's (the ARD program's): not here
  items[[3L]] <- tfl_item("plan_labels", list(TRT01A = c(Placebo = "PBO")))
  sh2 <- tflspec:::.plan_sheets_from_content(items, "T-1")
  expect_match(attr(sh2, "not_converted"), "TRT01A: a data variable's value labels go in the report's code list")
  expect_equal(NROW(sh2$codelists), 0L)
})

test_that("plan_digits() by a row key's value: the schema takes both forms, the code runs to them", {
  ok <- function(a) nrow(tfl_schema_check(tfl_item("plan_digits", a))) == 0L
  expect_true(ok(list(PARAMCD = list(ALT = 1, BILI = 3))))
  expect_true(ok(list(PARAMCD = list(ALT = list(mean = 1, sd = 2), BILI = 3))))
  expect_false(ok(list(PARAMCD = list(ALT = list(mean = list(1))))))
  data <- data.frame(
    ARM = "A", PARAMCD = rep(c("ALT", "BILI", "AST"), each = 2), variable = "AVAL",
    .label = NA_character_, .kind = "continuous", context = "summary",
    stat_name = rep(c("mean", "sd"), 3),
    stat = c(31.2345, 4.10234, 0.61234, 0.123456, 28.5555, 3.3333),
    stringsAsFactors = FALSE)
  out <- spec_output("table", "T-LB", content = list(
    tfl_item("table_plan", list(cols = "ARM", rows = list(param = "PARAMCD"))),
    tfl_item("plan_cells", list(continuous = list(`Mean (SD)` = "{mean} ({sd})"), notes = FALSE)),
    tfl_item("plan_digits", list(continuous = list(mean = 2, sd = 3),
                                 PARAMCD = list(ALT = list(mean = 1, sd = 2), BILI = 3)))))
  code <- paste(tfl_content_code(out, pipe = "|>"), collapse = "\n")
  expect_match(code, "PARAMCD = list(ALT = c(mean = 1, sd = 2), BILI = 3)", fixed = TRUE)
  env <- study_env()
  env$data <- data
  eval(parse(text = c("library(rtfreporter)", code)), env)
  t <- tryCatch(as.data.frame(suppressMessages(rtfreporter::plan_apply(env$plan, "table"))),
                error = function(e) e)
  # an rtfreporter before digits by value (rtfreporter #794) says the key matched nothing
  if (inherits(t, "error") && grepl("matched nothing", conditionMessage(t))) {
    skip("rtfreporter without digits by a row key's value (#794)")
  }
  expect_identical(t$A, c("31.2 (4.10)", "0.612 (0.123)", "28.56 (3.333)"))
})

test_that("plan_empty(): the schema checks it, places it with the mapping, and its code runs", {
  e <- tfl_schema("plan_empty")
  expect_identical(e$stage, "mapping")
  expect_true(e$rank > tfl_schema("plan_filter")$rank && e$rank < tfl_schema("plan_levels")$rank)
  ok <- function(a) nrow(tfl_schema_check(tfl_item("plan_empty", a))) == 0L
  expect_true(ok(list(text = "No events.", when = "no_rows", position = "replace",
                      footnote = "No subject had an event.")))
  expect_false(ok(list(when = "never")))
  expect_false(ok(list(position = "middle")))
  expect_false(ok(list(txt = "No events.")))
  skip_if_not_installed("cards")
  ard <- cards::ard_stack(cards::ADSL, .by = ARM, cards::ard_tabulate(variables = SEX))
  out <- spec_output("table", "T-1", content = list(
    tfl_item("table_plan", list(cols = "ARM", rows = list(group = "variable"))),
    tfl_item("plan_cells", list(categorical = "{n} ({p:.1f%})")),
    tfl_item("plan_empty", list(text = "No events.", position = "replace"))))
  code <- tfl_content_code(out, pipe = "|>")
  expect_match(paste(code, collapse = "\n"),
               "plan_empty(text = \"No events.\", position = \"replace\")", fixed = TRUE)
  env <- study_env()
  env$data <- rtfreporter::normalize_ard(ard)
  eval(parse(text = c("library(rtfreporter)", code)), env)
  expect_s3_class(env$plan, "table_plan")
})

test_that("a stub heading goes in the layout sheet's stub_heading and comes back (#538)", {
  d <- withr::local_tempdir()
  src <- system.file("extdata", "spec-yaml", package = "tflspec")
  file.copy(list.files(src, full.names = TRUE), d, recursive = TRUE)
  # (the report's own stub: the sheets hold reports only, so not the series')
  o <- tfl_read_outputs(d)[[1L]]
  stub <- tfl_item("plan_stub", list(name = "row_label", heading = "", before = TRUE))
  stub$id <- "stub"
  o$content <- c(Filter(function(it) !identical(it$fn, "plan_stub"), o$content), list(stub))
  tfl_write_output(o, file.path(d, "outputs", paste0(o$id, ".yml")))
  out <- series_tempdir()
  sh <- tfl_sheets_from_yaml(d)
  # the layout sheet's column, quoted (an empty heading), not the item whole
  lay <- sh$table$layout
  expect_identical(lay$stub_heading[lay$stub_name %in% "row_label" & lay$output_id %in% o$id], "\"\"")
  expect_false(any(grepl("plan_stub", unlist(sh$table$tables$content_more), fixed = TRUE)))
  suppressMessages(tfl_yaml_from_sheets(sh, out))
  back <- tfl_read_outputs(out)[[o$id]]
  st <- Filter(function(it) identical(it$fn, "plan_stub"), back$content)
  expect_length(st, 1L)
  expect_identical(st[[1L]]$args$heading, "")
  expect_identical(st[[1L]]$args$name, "row_label")
})

test_that("a guard's numbers reach the cells sheet as written, not as 5e-04", {
  it <- tfl_item("plan_cells", list(categorical = list(p > 0 & p < 0.0005 ~ "{n} (<0.1%)",
                                                       "{n} ({p:.1f%}%)")))
  s0 <- getOption("scipen")
  sh <- tflspec:::.plan_sheets_from_content(list(it), "T-1")
  w <- sh$cells$when[!is.na(sh$cells$when)]
  expect_identical(w, "p > 0 & p < 0.0005")
  expect_identical(getOption("scipen"), s0)
})

# A table's parts (rtfreporter's plan_append(), #737): one content item with
# the part's own data and items; read, written, its code and its run.

sp_fn <- tflspec:::.spec_part$fn
sp_yaml <- function() {
  f <- tempfile(fileext = ".yml")
  writeLines(c(
    "id: T-PK", "kind: table", "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_table]}", "label: Concentrations",
    "data: {source: dataset, dataset: ADPC}",
    "content:",
    "  - table_plan:",
    "      cols: ATPT",
    "      rows: {subject: !r '~ \"{USUBJID}/{AGE}/{SEX}\"'}",
    "      value: AVAL",
    "  - plan_cells: {default: \"{value:.3s}\", na: BLQ}",
    paste0("  - ", sp_fn, ":"),
    "      name: summary",
    "      data: {source: ard}",
    "      content:",
    "        - normalize_ard: {}",
    "        - table_plan:",
    "            cols: ATPT",
    "            rows: {block: !r '~ \"Summary Statistics\"'}",
    "        - plan_cells:",
    "            continuous: {N: \"{N:.0f}\", Mean: \"{mean:.4s}\"}"), f)
  f
}
sp_data <- function() {
  d <- data.frame(USUBJID = rep(c("1001", "1002"), each = 2), AGE = rep(c(37L, 63L), each = 2),
                  SEX = "F", ATPT = rep(c("1 hr", "4 hr"), 2), AVAL = c(3.331, 2.73, 3.11, NA),
                  stringsAsFactors = FALSE)
  list(data = d,
       ard = cards::ard_summary(d[!is.na(d$AVAL), ], by = ATPT, variables = AVAL,
                                statistic = ~ list(N = length, mean = mean)))
}

test_that("a part is read as an item with its own data and items, and written back the same", {
  o <- tfl_read_output(sp_yaml())
  it <- o$content[[3L]]
  expect_identical(it$fn, sp_fn)
  expect_identical(it$args$name, "summary")
  expect_identical(it$args$data$source, "ard")
  expect_true(all(vapply(it$args$content, inherits, NA, "tfl_item")))
  expect_identical(vapply(it$args$content, `[[`, "", "fn"), c("normalize_ard", "table_plan", "plan_cells"))
  f <- tempfile(fileext = ".yml")
  tfl_write_output(o, f)
  expect_identical(lapply(tfl_read_output(f)$content, unclass), lapply(o$content, unclass))
})

test_that("the program writes the part's plan from its own object, then lays it in", {
  o <- tfl_read_output(sp_yaml())
  code <- tfl_content_code(o, data = "data")
  at <- grep("^summary <- ard \\|>", code)
  expect_length(at, 1L)
  expect_true(at < grep("^plan <- ", code))
  expect_true(any(grepl(paste0(sp_fn, "(part = summary, name = \"summary\")"), code, fixed = TRUE)))
})

test_that("the run makes the part's plan from its object: its rows under the table's", {
  skip_if_not_installed("cards")
  skip_if_not_installed("rtfreporter")
  skip_if_not(exists(sp_fn, envir = asNamespace("rtfreporter")), "rtfreporter without the parts verb")
  o <- tfl_read_output(sp_yaml())
  p <- spec_content_run(o, sp_data())
  t <- as.data.frame(rtfreporter::plan_apply(p, "table"))
  expect_identical(t$label[1:2], c("1001/37/F", "1002/63/F"))
  expect_true("Summary Statistics" %in% t$label)
  expect_identical(t[["4 hr"]][2], "BLQ")
  # its object missing
  expect_error(spec_content_run(o, list(data = sp_data()$data)), "no `ard` to make its rows from")
})

test_that("a part's object: data's object, the ARD, the dataset in lower case; two parts of one name stop", {
  expect_identical(tflspec:::.part_object(list(source = "ard")), "ard")
  expect_identical(tflspec:::.part_object(list(source = "dataset", dataset = "ADPC")), "adpc")
  expect_identical(tflspec:::.part_object(list(object = "pk", source = "ard")), "pk")
  part <- function(nm) tfl_item(sp_fn, list(name = nm, data = list(source = "ard"),
                                              content = list(tfl_item("table_plan", list(cols = "A")))))
  expect_error(tflspec:::.content_parts(list(part("s"), part("s"))), "two parts are called")
  expect_error(tflspec:::.content_parts(list(tfl_item(sp_fn, list(name = "s")))), "its `content`")
})

test_that("in a study: tfl_run_output() builds a table of a listing and its summary from the ARD", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("rtfreporter")
  skip_if_not(exists(sp_fn, envir = asNamespace("rtfreporter")), "rtfreporter without the parts verb")
  d <- file.path(withr::local_tempdir(), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adlb")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)),
                     file.path(d, "adam", paste0(x, ".xpt")))
  }
  .test_study_init(d, adam = "adam", study_id = "SP-1")
  copy_series_templates(d, series = "tflspec_v1")
  keep <- "PARAMCD == \"ALT\" & AVISIT %in% c(\"BASELINE\", \"CYCLE 2 DAY 1\")"
  o <- tfl_set_report_set(spec_output("table",
    "T-LB", label = "ALT by subject",
    data = list(source = "dataset", dataset = "ADLB", population = "SAF", where = tfl_r(keep)),
    ard = list(
      analysis_data = list(
        list(id = "adsl_sub", from = "ADSL", population = "SAF"),
        list(id = "adlb_alt", from = "ADLB", subjects_in = "adsl_sub", where = tfl_r(keep))),
      analyses = list(list(id = "ALT", method = "continuous", data = "adlb_alt",
                           by = "AVISIT", variables = "AVAL", statistics = "N | mean"))),
    content = list(
      tfl_item("table_plan", list(cols = "AVISIT", rows = list(subject = tfl_r("~ \"{USUBJID}\"")),
                                  value = "AVAL")),
      tfl_item("plan_cells", list(default = "{value:.1f}", na = "-")),
      tfl_item(sp_fn, list(name = "summary", data = list(source = "ard"), content = list(
        tfl_item("normalize_ard", list()),
        tfl_item("table_plan", list(cols = "AVISIT", rows = list(block = tfl_r("~ \"Summary\"")))),
        tfl_item("plan_cells", list(continuous = list(N = "{N:.0f}", Mean = "{mean:.2f}")))))))), "SAF")
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-LB.yml"))
  f <- tfl_run_output("T-LB", dir = d)
  expect_true(file.exists(f))
  rtf <- paste(readLines(f, warn = FALSE), collapse = "\n")
  expect_match(rtf, "Summary", fixed = TRUE)
  expect_match(rtf, "Mean", fixed = TRUE)
})

test_that("the schema checks a part's arguments and each of its own items", {
  o <- tfl_read_output(sp_yaml())
  expect_identical(nrow(tfl_schema_check(o$content[[3L]])), 0L)
  it <- o$content[[3L]]
  it$args$content[[2L]]$args$nope <- 1
  it$args$absent <- "maybe"
  p <- tfl_schema_check(it)
  expect_true(any(p$fn == "table_plan" & p$arg == "nope"))
  expect_true(any(p$fn == sp_fn & p$arg == "absent" & p$level == "error"))
  it$args$content <- NULL
  expect_true(any(tfl_schema_check(it)$arg == "content"))
})

test_that("a records table with a part goes to the workbook and back: content_more, the planner's dataset", {
  skip_if_not_installed("haven")
  d <- file.path(withr::local_tempdir(), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  haven::write_xpt(tflspec:::.ai_chr(tflspec::adsl), file.path(d, "adam", "adsl.xpt"))
  .test_study_init(d, adam = "adam", study_id = "SP-2")
  copy_series_templates(d, series = "tflspec_v1")
  o <- tfl_read_output(sp_yaml())
  o$data$population <- "SAF"
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-PK.yml"))
  sh <- suppressMessages(tfl_sheets_from_yaml(d))
  tb <- sh$table$tables
  more <- tb$content_more[tb$output_id %in% "T-PK"]
  expect_match(more, "value: AVAL", fixed = TRUE)
  expect_match(more, paste0(sp_fn, ":"), fixed = TRUE)
  expect_identical(sh$planner$datasets[sh$planner$output_id %in% "T-PK"], "ADPC")
  out <- withr::local_tempdir()
  copy_series_templates(out, series = "tflspec_v1")
  suppressMessages(tfl_yaml_from_sheets(sh, out))
  f <- list.files(out, "^T-PK[.]yml$", recursive = TRUE, full.names = TRUE)
  b <- tfl_read_output(f[1L])
  expect_identical(b$data$source, "dataset")
  expect_identical(b$data$dataset, "ADPC")
  fns <- vapply(b$content, `[[`, "", "fn")
  expect_true(all(c("table_plan", sp_fn) %in% fns))
  expect_false("normalize_ard" %in% fns)
  tp <- b$content[[match("table_plan", fns)]]
  expect_identical(tp$args$value, "AVAL")
  pa <- b$content[[match(sp_fn, fns)]]
  expect_identical(vapply(pa$args$content, `[[`, "", "fn"), c("normalize_ard", "table_plan", "plan_cells"))
})

test_that("tfl_data_code(): each object the table and its parts read, a dataset read once, the ARD left out", {
  skip_if_not_installed("haven")
  d <- file.path(withr::local_tempdir(), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adlb")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)), file.path(d, "adam", paste0(x, ".xpt")))
  }
  .test_study_init(d, adam = "adam", study_id = "SP-3")
  copy_init_series(d)
  st <- tfl_read_study_spec(d)
  keep <- "PARAMCD == \"ALT\""
  o <- spec_output("table", "T-LB",
    data = list(source = "dataset", dataset = "ADLB", population = "SAF", where = tfl_r(keep)),
    ard = list(analysis_data = list(list(id = "adsl_sub", from = "ADSL", population = "SAF"))),
    content = list(
      tfl_item("table_plan", list(cols = "AVISIT", rows = list(subject = tfl_r("~ \"{USUBJID}\"")), value = "AVAL")),
      tfl_item(sp_fn, list(name = "summary", data = list(source = "ard"), content = list(
        tfl_item("table_plan", list(cols = "AVISIT"))))),
      tfl_item(sp_fn, list(name = "high", data = list(source = "dataset", dataset = "ADLB", where = tfl_r("ANRIND == \"HIGH\"")),
        content = list(tfl_item("table_plan", list(cols = "AVISIT", rows = list(subject = tfl_r("~ \"{USUBJID}\"")), value = "AVAL")))))))
  code <- tfl_data_code(o, st)
  expect_named(code, c("data", "ard", "adlb"))
  expect_true(any(grepl("^data <- ", code$data)))
  expect_true(any(grepl("^adlb <- ", code$adlb)))
  # (the table's own ARD file, through the study helpers)
  expect_true(any(grepl("read_ard(\"T-LB\")", code$ard, fixed = TRUE)))
  # the dataset read once: the part's code does not read ADLB again
  rd <- function(x) sum(grepl("read_xpt", x, fixed = TRUE))
  expect_identical(rd(code$adlb), 0L)
  expect_true(rd(code$data) >= 1L)
  expect_named(tfl_data_code(o, st, ard = FALSE), c("data", "adlb"))
  # the study as its folder too
  expect_identical(tfl_data_code(o, d), code)
})

test_that("tfl_data_code() writes the report it is given, not its file: a new listing and an edited one", {
  skip_if_not_installed("haven")
  d <- file.path(withr::local_tempdir(), "study")
  ep_study(d)
  st <- tfl_read_study_spec(d)
  saved <- tfl_read_outputs(d)[["X-l_records"]]
  code <- function(o) paste(unlist(tfl_data_code(o, st)), collapse = "\n")
  before <- code(saved)
  expect_match(before, "adae", fixed = TRUE)
  # a report with no file yet: the same data (its own name aside)
  new <- saved
  new$id <- "L-NEW"
  expect_identical(code(new), before)
  # an edit not saved yet: its condition is in the code, the file as it was
  edited <- saved
  edited$template$where <- tfl_r("AESER == \"Y\"")
  expect_no_match(before, "AESER", fixed = TRUE)
  expect_match(code(edited), "AESER == \"Y\"", fixed = TRUE)
  expect_identical(code(saved), before)
  # ... and in the code of its content, and in its records
  expect_match(paste(tfl_content_code(tfl_resolve_output(edited, st), study = st), collapse = "\n"),
               "AESER == \"Y\"", fixed = TRUE)
  recs <- tflspec:::.listing_data_of(tfl_resolve_output(edited, st), st, d)
  expect_true(all(recs$AESER == "Y"))
})

test_that("the schema knows table_plan's value (a records table: the column the cells show)", {
  p <- tfl_schema_check(tfl_item("table_plan", list(cols = "ATPT", rows = list(subject = tfl_r("~ \"{USUBJID}\"")),
                                                    value = "AVAL")))
  expect_identical(nrow(p[p$level == "error", , drop = FALSE]), 0L)
  expect_true("value" %in% names(tfl_schema("table_plan")$args))
})

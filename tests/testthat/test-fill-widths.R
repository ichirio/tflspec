# tfl_fill_widths(): a study's reports say their column widths

test_that("a table with no widths gets them written, with an assumption; one with widths is left", {
  skip_if_not_installed("rtfreporter")
  d <- withr::local_tempdir()
  dir.create(file.path(d, "adam"))
  saveRDS(tflspec::adsl, file.path(d, "adam", "adsl.rds"))
  invisible(tfl_ai_study_init(d, adam = "adam", study_id = "ONCO-01", overwrite = TRUE))
  copy_series_templates(d, series = "tflspec_v1")
  mk <- function(id, extra = list()) {
    o <- spec_output("table", id, common = list(population = "SAF"))
    o$ard <- list(analyses = list(list(id = "AGE", method = "continuous", dataset = "ADSL",
                                       population = "SAF", by = list("TRT01A"),
                                       variables = list("AGE"))))
    o$data <- list(source = "ard")
    o$content <- c(list(tfl_item("table_plan", list(cols = "TRT01A",
                                                    rows = list(group = "variable"))),
                        tfl_item("plan_cells", list(continuous = list(
                          n = "{N:.0f}", "Mean (SD)" = "{mean:.1f} ({sd:.2f})")))), extra)
    tfl_write_output(o, file.path(d, "spec", "outputs", paste0(id, ".yml")))
  }
  mk("T-1")
  mk("T-2", list(tfl_item("plan_columns", list(widths = list(row_label = 2, .values = 1)))))
  before <- readLines(file.path(d, "spec", "outputs", "T-2.yml"))
  set <- suppressMessages(tfl_fill_widths(d))
  expect_identical(set, "T-1")
  y <- yaml::read_yaml(file.path(d, "spec", "outputs", "T-1.yml"))
  pc <- Filter(function(it) identical(names(it), "plan_columns"), y$content)
  expect_length(pc, 1L)
  w <- pc[[1L]]$plan_columns$widths
  expect_true(length(w) >= 2L && all(unlist(w) > 0))
  # the one with widths: as it was
  expect_identical(readLines(file.path(d, "spec", "outputs", "T-2.yml")), before)
  # its assumption, once; no AI file made
  ass <- yaml::read_yaml(file.path(d, "spec", "_assumptions.yml"))
  wa <- Filter(function(x) identical(x$item, "widths"), ass)
  expect_identical(vapply(wa, `[[`, "", "output_id"), "T-1")
  expect_false(file.exists(file.path(d, "ai", "widths.yml")))
  # again: nothing to do
  expect_length(suppressMessages(tfl_fill_widths(d)), 0L)
  expect_error(tfl_fill_widths(d, output_id = "T-9"), "no report 'T-9'")
})

test_that("a table whose widths come from the study's defaults is left alone, quietly", {
  skip_if_not_installed("rtfreporter")
  d <- withr::local_tempdir()
  dir.create(file.path(d, "adam"))
  saveRDS(tflspec::adsl, file.path(d, "adam", "adsl.rds"))
  invisible(tfl_ai_study_init(d, adam = "adam", study_id = "ONCO-01", overwrite = TRUE))
  copy_series_templates(d, series = "tflspec_v1")
  # the defaults give every table its widths
  f <- file.path(d, "spec", "defaults.yml")
  y <- readLines(f, encoding = "UTF-8")
  at <- grep("^    - plan_blanks:", y)
  writeLines(append(y, "    - plan_columns: {widths: {row_label: 2, .values: 1}}", after = at), f)
  o <- spec_output("table", "T-3", common = list(population = "SAF"))
  o$ard <- list(analyses = list(list(id = "AGE", method = "continuous", dataset = "ADSL",
                                     population = "SAF", by = list("TRT01A"),
                                     variables = list("AGE"))))
  o$data <- list(source = "ard")
  o$content <- list(tfl_item("table_plan", list(cols = "TRT01A", rows = list(group = "variable"))),
                    tfl_item("plan_cells", list(continuous = list(n = "{N:.0f}"))))
  p <- file.path(d, "spec", "outputs", "T-3.yml")
  tfl_write_output(o, p)
  before <- readLines(p)
  # its file says no widths, the resolved report has them: nothing to do, no message
  expect_no_message(set <- tfl_fill_widths(d, output_id = "T-3"))
  expect_length(set, 0L)
  expect_identical(readLines(p), before)
  expect_false(file.exists(file.path(d, "spec", "_assumptions.yml")) &&
                 any(vapply(yaml::read_yaml(file.path(d, "spec", "_assumptions.yml")),
                            function(x) identical(x$item, "widths"), NA)))
})

# ---- a listing's columns fitted to the study's data (rtfreporter's fit_listing_widths()) ----

# a study with ADSL and ADAE (xpt) when `adam`, none when not
fw_study <- function(adam = TRUE, env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(d, "adam"))
  # (no ADaM yet: ADSL only, the study needs one file)
  for (x in if (adam) c("adsl", "adae") else "adsl") {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)),
                     file.path(d, "adam", paste0(x, ".xpt")))
  }
  invisible(tfl_ai_study_init(d, adam = "adam", study_id = "ONCO-01", overwrite = TRUE))
  copy_series_templates(d, series = "tflspec_v1")
  d
}
fw_col <- function(v, label, ...) {
  tfl_call("listing_col", c(list(vars = as.list(v), label = label), list(...)))
}
fw_cols <- function(...) {
  list(fw_col("USUBJID", "Subject", ...), fw_col("TRT01A", "Treatment"),
       fw_col("AEDECOD", "Preferred term"), fw_col("ASTDT", "Start date"),
       fw_col("AENDT", "End date"), fw_col("AESEV", "Severity"),
       fw_col("AEREL", "Relationship to study drug"))
}
fw_code <- function(id, cols, var = "USUBJID") {
  spec_output("listing", id, label = id,
             data = list(source = "dataset", dataset = "ADAE", population = "SAF",
                         where = tfl_r("AESER == \"Y\""), sort = list("TRT01A", var)),
             content = list(tfl_item("plan_listing", list(type = "multiline", cols = cols))))
}
fw_tpl <- function(id, columns) {
  tfl_output(id, "listing", label = id, common = list(population = "SAF"),
             template = list(name = "listing", columns = columns, where = "AESER == \"Y\"", sort = c("TRT01A", "USUBJID"), data = "ADAE"))
}
fw_tpl_cols <- function(width = NULL) {
  cl <- function(v, label, ...) list(vars = v, label = label, ...)
  list(cl("USUBJID", "Subject", width = width), cl("TRT01A", "Treatment"),
       cl("AEDECOD", "Preferred term"), cl("ASTDT", "Start date"), cl("AENDT", "End date"),
       cl("AESEV", "Severity"), cl("AEREL", "Relationship to study drug"))
}
fw_put <- function(d, o) tfl_write_output(o, file.path(d, "spec", "outputs", paste0(o$id, ".yml")))
fw_file <- function(d, id) file.path(d, "spec", "outputs", paste0(id, ".yml"))
# the widths a code listing's file says / a template listing's
fw_code_w <- function(d, id) {
  o <- tfl_read_output(fw_file(d, id))
  vapply(o$content[[1L]]$args$cols, function(cl) cl$args$width %||% NA_integer_, 1L)
}
fw_tpl_w <- function(d, id) {
  o <- tfl_read_output(fw_file(d, id))
  vapply(o$template$args$columns, function(cl) as.integer(cl$width %||% NA_integer_), 1L)
}
fw_skip <- function() {
  skip_if_not_installed("rtfreporter")
  skip_if_not_installed("haven")
  skip_if_not(is.function(tryCatch(getExportedValue("rtfreporter", "fit_listing_widths"),
                                   error = function(e) NULL)))
}

test_that("a code listing's and the listing template's widths are fitted to the data, as integers in the SPEC", {
  fw_skip()
  d <- fw_study()
  fw_put(d, fw_code("L-1", fw_cols()))
  fw_put(d, fw_tpl("L-2", fw_tpl_cols()))
  set <- suppressMessages(tfl_fill_widths(d))
  expect_setequal(set, c("L-1", "L-2"))
  wc <- fw_code_w(d, "L-1")
  wt <- fw_tpl_w(d, "L-2")
  expect_false(anyNA(wc))
  expect_false(anyNA(wt))
  # the same listing, the same data and page: the same widths, by either route
  expect_identical(wc, wt)
  # the fitted number is not the first guess, and the id fits on one line
  guess <- vapply(.ai_listing_widths(fw_code("L-9", fw_cols()))$content[[1L]]$args$cols,
                  function(cl) cl$args$width, 1L)
  expect_false(identical(wc, guess))
  expect_gte(wc[1L], max(nchar(tflspec::adae$USUBJID)))
  # whole numbers in the file, and they read back the same
  txt <- readLines(fw_file(d, "L-1"))
  expect_true(any(grepl("width: [0-9]+$", txt)))
  expect_false(any(grepl("width: [0-9]+\\.", txt)))
  expect_true(all(vapply(tfl_read_output(fw_file(d, "L-1"))$content[[1L]]$args$cols,
                         function(cl) is.integer(cl$args$width), NA)))
  o <- tfl_read_output(fw_file(d, "L-1"))
  tfl_write_output(o, fw_file(d, "L-1"))
  expect_identical(readLines(fw_file(d, "L-1")), txt)
  expect_identical(fw_code_w(d, "L-1"), wc)
  # the template's report is still the template: its columns carry the widths
  y <- yaml::read_yaml(fw_file(d, "L-2"))
  expect_identical(y$template$name, "listing")
  expect_length(y$content, 0L)
  # (the arguments beside `name:` in the file)
  expect_type(y$template$columns[[1L]]$width, "integer")
  # the assumption says which: fitted
  ass <- yaml::read_yaml(file.path(d, "spec", "_assumptions.yml"))
  wa <- Filter(function(x) identical(x$item, "widths"), ass)
  expect_setequal(vapply(wa, `[[`, "", "value"), "fitted widths")
  # again: nothing to do
  expect_length(suppressMessages(tfl_fill_widths(d)), 0L)
})

test_that("the listing template's `by` it does not print gets no width and takes none from the others", {
  fw_skip()
  d <- fw_study()
  cols <- fw_tpl_cols()[-6L]  # no Severity column: AESEV is the hidden `by`
  by_tpl <- function(id, brk) {
    o <- fw_tpl(id, cols)
    o$template$args$by <- "AESEV"
    o$template$args$by_break <- brk
    o
  }
  fw_put(d, fw_tpl("L-0", cols))
  fw_put(d, by_tpl("L-P", "page"))
  fw_put(d, by_tpl("L-B", "block"))
  set <- suppressMessages(tfl_fill_widths(d))
  expect_setequal(set, c("L-0", "L-P", "L-B"))
  w0 <- fw_tpl_w(d, "L-0")
  expect_false(anyNA(w0))
  # the printed columns are fitted as if the hidden one were not there
  expect_identical(fw_tpl_w(d, "L-P"), w0)
  expect_identical(fw_tpl_w(d, "L-B"), w0)
  # and the template's columns are its own: no width for the `by` variable
  expect_length(tfl_read_output(fw_file(d, "L-P"))$template$args$columns, length(cols))
})

test_that("a width a person set stays; the fit gives the other columns theirs", {
  fw_skip()
  d <- fw_study()
  cols <- fw_cols()
  cols[[3L]]$args$width <- 31L
  fw_put(d, fw_code("L-1", cols))
  tc <- fw_tpl_cols()
  tc[[3L]]$width <- 31L
  fw_put(d, fw_tpl("L-2", tc))
  # a listing with every width set is not touched, byte for byte
  full <- lapply(fw_cols(), function(cl) { cl$args$width <- 14L; cl })
  fw_put(d, fw_code("L-3", full))
  before <- readLines(fw_file(d, "L-3"))
  set <- suppressMessages(tfl_fill_widths(d))
  expect_setequal(set, c("L-1", "L-2"))
  expect_identical(readLines(fw_file(d, "L-3")), before)
  wc <- fw_code_w(d, "L-1")
  expect_identical(wc[3L], 31L)
  expect_false(anyNA(wc))
  expect_identical(fw_tpl_w(d, "L-2"), wc)
  # the others were fitted around the 31: the listing still fits the page
  expect_lte(sum(wc), 126L)
  expect_gte(wc[1L], max(nchar(tflspec::adae$USUBJID)))
})

test_that("with no data the code listing gets the first guess as before and the template is left alone", {
  fw_skip()
  d <- fw_study(adam = FALSE)
  fw_put(d, fw_code("L-1", fw_cols()))
  fw_put(d, fw_tpl("L-2", fw_tpl_cols()))
  before <- readLines(fw_file(d, "L-2"))
  set <- suppressMessages(tfl_fill_widths(d))
  expect_identical(set, "L-1")
  guess <- .ai_listing_widths(fw_code("L-1", fw_cols()))
  expect_identical(fw_code_w(d, "L-1"),
                   vapply(guess$content[[1L]]$args$cols, function(cl) cl$args$width, 1L))
  expect_identical(fw_code_w(d, "L-1")[1L], 12L)
  expect_identical(readLines(fw_file(d, "L-2")), before)
  ass <- yaml::read_yaml(file.path(d, "spec", "_assumptions.yml"))
  wa <- Filter(function(x) identical(x$item, "widths"), ass)
  expect_identical(vapply(wa, `[[`, "", "output_id"), "L-1")
  expect_identical(vapply(wa, `[[`, "", "value"), "default widths")
})

test_that("a column the data lacks falls back to the guess, without an error", {
  fw_skip()
  d <- fw_study()
  cols <- c(fw_cols(), list(fw_col("NOSUCHVAR", "Not there")))
  fw_put(d, fw_code("L-1", cols))
  tc <- c(fw_tpl_cols(), list(list(vars = "NOSUCHVAR", label = "Not there")))
  fw_put(d, fw_tpl("L-2", tc))
  before <- readLines(fw_file(d, "L-2"))
  expect_no_error(set <- suppressMessages(tfl_fill_widths(d)))
  expect_identical(set, "L-1")
  expect_identical(fw_code_w(d, "L-1")[c(1L, 8L)], c(12L, 20L))
  expect_identical(readLines(fw_file(d, "L-2")), before)
  ass <- yaml::read_yaml(file.path(d, "spec", "_assumptions.yml"))
  wa <- Filter(function(x) identical(x$item, "widths"), ass)
  expect_identical(vapply(wa, `[[`, "", "value"), "default widths")
})

test_that("a dataset that cannot be read falls back to the guess too", {
  fw_skip()
  d <- fw_study()
  writeLines("not an xpt file", file.path(d, "adam", "adae.xpt"))
  fw_put(d, fw_code("L-1", fw_cols()))
  expect_no_error(set <- suppressMessages(tfl_fill_widths(d)))
  expect_identical(set, "L-1")
  expect_identical(fw_code_w(d, "L-1")[1L], 12L)
})

test_that("above 5,000 records the fit is made on an even-spaced sample, and gives the full fit's widths", {
  fw_skip()
  set.seed(5)
  adae <- tflspec:::.ai_chr(tflspec::adae)
  big <- adae[sample(nrow(adae), 20000L, replace = TRUE), ]
  rownames(big) <- NULL
  # a short data set is not sampled
  expect_identical(tflspec:::.ai_fit_sample(adae), adae)
  s <- tflspec:::.ai_fit_sample(big)
  expect_identical(nrow(s), 5000L)
  # no random numbers: the same rows every time
  expect_identical(tflspec:::.ai_fit_sample(big), s)
  vs <- c("USUBJID", "TRT01A", "AEDECOD", "ASTDT", "AENDT", "AESEV", "AEREL")
  spec <- rtfreporter::listing_spec(lapply(vs, function(v) rtfreporter::listing_col(v, label = v)))
  w <- function(d) vapply(rtfreporter::fit_listing_widths(d, spec)$cols, function(cl) cl$width, 1L)
  expect_identical(w(s), w(big))
  expect_identical(w(tflspec:::.ai_fit_sample(big)), w(s))
})

# ---- the tables' ARD is built once for all of them; the listings read the study once ----

fw_tables <- function(ids, bad = character(), env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(d, "adam"))
  saveRDS(tflspec::adsl, file.path(d, "adam", "adsl.rds"))
  invisible(tfl_ai_study_init(d, adam = "adam", study_id = "ONCO-01", overwrite = TRUE))
  copy_series_templates(d, series = "tflspec_v1")
  for (id in ids) {
    o <- spec_output("table", id, common = list(population = "SAF"))
    o$ard <- list(analyses = list(list(id = "AGE", method = "continuous",
                                       dataset = if (id %in% bad) "NOSUCH" else "ADSL",
                                       population = "SAF", by = list("TRT01A"),
                                       variables = list("AGE"))))
    o$data <- list(source = "ard")
    o$content <- list(tfl_item("table_plan", list(cols = "TRT01A", rows = list(group = "variable"))),
                      tfl_item("plan_cells", list(continuous = list(
                        n = "{N:.0f}", "Mean (SD)" = "{mean:.1f} ({sd:.2f})"))))
    tfl_write_output(o, file.path(d, "spec", "outputs", paste0(id, ".yml")))
  }
  d
}
fw_count <- function(env = parent.frame()) {
  n <- new.env()
  n$ard <- 0L
  n$sheets <- 0L
  ard <- tflspec:::.ard_build
  sheets <- tflspec::tfl_sheets_from_yaml
  testthat::local_mocked_bindings(
    .ard_build = function(spec, dir = ".", output_id = NULL, ...) {
      n$ard <- n$ard + 1L
      n$sizes <- c(n$sizes, length(output_id))
      ard(spec, dir = dir, output_id = output_id, ...)
    },
    tfl_sheets_from_yaml = function(...) { n$sheets <- n$sheets + 1L; sheets(...) },
    .package = "tflspec", .env = env)
  n
}

test_that("the tables' ARD is built once for all of them, with the widths each gets alone", {
  skip_if_not_installed("rtfreporter")
  ids <- c("T-1", "T-2", "T-3")
  d <- fw_tables(ids)
  n <- fw_count()
  set <- suppressMessages(tfl_fill_widths(d))
  expect_setequal(set, ids)
  expect_identical(n$ard, 1L)
  # the study read into sheets once for the call, not once a build
  expect_identical(n$sheets, 1L)
  # each alone (a copy of the study): the same widths
  for (id in ids) {
    d1 <- fw_tables(ids)
    expect_identical(suppressMessages(tfl_fill_widths(d1, output_id = id)), id)
    expect_identical(readLines(fw_file(d1, id)), readLines(fw_file(d, id)))
  }
  # nothing left to fill: no ARD is built
  n$ard <- 0L
  n$sheets <- 0L
  expect_length(suppressMessages(tfl_fill_widths(d)), 0L)
  expect_identical(n$ard, 0L)
  expect_identical(n$sheets, 0L)
})

test_that("a table whose ARD stops the build is left, named, and the others are filled alone", {
  skip_if_not_installed("rtfreporter")
  d <- fw_tables(c("T-1", "T-bad", "T-3"), bad = "T-bad")
  n <- fw_count()
  before <- readLines(fw_file(d, "T-bad"))
  expect_message(set <- tfl_fill_widths(d), "T-bad could not be built")
  expect_setequal(set, c("T-1", "T-3"))
  expect_identical(readLines(fw_file(d, "T-bad")), before)
  # all together first, then halved down to the one that stops it, which is
  # left; the good ones are not built one by one
  expect_identical(n$sizes[1L], 3L)
  expect_identical(sum(n$sizes == 1L), 3L)
  expect_identical(n$ard, length(n$sizes))
  # (several builds, one reading of the study)
  expect_gt(n$ard, 1L)
  expect_identical(n$sheets, 1L)
  d1 <- fw_tables("T-1")
  suppressMessages(tfl_fill_widths(d1))
  expect_identical(readLines(fw_file(d1, "T-1")), readLines(fw_file(d, "T-1")))
})

test_that("the study is read into sheets once for all the listings, not once a listing", {
  fw_skip()
  d <- fw_study()
  fw_put(d, fw_code("L-1", fw_cols()))
  fw_put(d, fw_code("L-2", fw_cols(), var = "AEDECOD"))
  fw_put(d, fw_tpl("L-3", fw_tpl_cols()))
  n <- fw_count()
  set <- suppressMessages(tfl_fill_widths(d))
  expect_setequal(set, c("L-1", "L-2", "L-3"))
  expect_identical(n$sheets, 1L)
  # the widths are the fitted ones
  expect_false(anyNA(fw_code_w(d, "L-1")))
  expect_false(anyNA(fw_tpl_w(d, "L-3")))
  ass <- yaml::read_yaml(file.path(d, "spec", "_assumptions.yml"))
  wa <- Filter(function(x) identical(x$item, "widths"), ass)
  expect_true(all(vapply(wa, `[[`, "", "value") == "fitted widths"))
})

test_that("one tfl_build_ard() call runs the sheets bridge once, and gives the ARD it gave", {
  skip_if_not_installed("rtfreporter")
  d <- fw_tables(c("T-1", "T-2"))
  st <- tfl_read_study_spec(d)
  n <- fw_count()
  got <- tfl_build_ard(st, dir = d, save = FALSE)
  expect_identical(n$sheets, 1L)
  # given the sheets, none is read; the same ARD
  sh <- tfl_sheets_from_yaml(d)
  n$sheets <- 0L
  expect_identical(tflspec:::.ard_build(st, dir = d, save = FALSE, sheets = sh), got)
  expect_identical(n$sheets, 0L)
})

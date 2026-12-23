# tfl_fill_widths(): a study's reports say their column widths

test_that("a table with no widths gets them written, with an assumption; one with widths is left", {
  skip_if_not_installed("rtfreporter")
  d <- withr::local_tempdir()
  dir.create(file.path(d, "adam"))
  saveRDS(tflspec::adsl, file.path(d, "adam", "adsl.rds"))
  invisible(.test_study_init(d, adam = "adam", study_id = "ONCO-01", overwrite = TRUE))
  copy_init_series(d)
  mk <- function(id, extra = list()) {
    o <- spec_output("table", id)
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
  invisible(.test_study_init(d, adam = "adam", study_id = "ONCO-01", overwrite = TRUE))
  copy_init_series(d)
  # the study's style gives every table its widths (its copy of the series, canon 12-01 :515)
  set_series_cards(d, "  - plan_columns: {widths: {row_label: 2, .values: 1}}")
  o <- spec_output("table", "T-3")
  o$ard <- list(analyses = list(list(id = "AGE", method = "continuous", dataset = "ADSL",
                                     population = "SAF", by = list("TRT01A"),
                                     variables = list("AGE"))))
  o$data <- list(source = "ard")
  o$content <- list(tfl_item("table_plan", list(cols = "TRT01A", rows = list(group = "variable"))),
                    tfl_item("plan_cells", list(continuous = list(n = "{N:.0f}"))))
  p <- file.path(d, "spec", "outputs", "T-3.yml")
  tfl_write_output(o, p)
  before <- readLines(p)
  # its file says no widths, the resolved report has them: nothing to do, no
  # message of widths (its plan_cells over its style's is put together, P6)
  expect_no_message(set <- tfl_fill_widths(d, output_id = "T-3"), message = "width")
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
  invisible(.test_study_init(d, adam = "adam", study_id = "ONCO-01", overwrite = TRUE))
  copy_init_series(d)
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
             data = list(source = "dataset", data = "adae_sub"),
             ard = list(analysis_data = list(list(id = "adae_sub", from = "ADAE", population = "SAF",
                                                  where = tfl_r("AESER == \"Y\""), arrange = c("TRT01A", var)))),
             content = list(tfl_item("plan_listing", list(type = "multiline", cols = cols))))
}
fw_tpl <- function(id, columns) {
  tfl_output(id, "listing", label = id,
             template = list(name = "tflspec_v1/l_records", from = "ADAE", population = "SAF", columns = columns,
                           where = tfl_r("AESER == \"Y\""), sort = c("TRT01A", "USUBJID")))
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

test_that("a code listing's widths are fitted to the data, as integers in the SPEC", {
  fw_skip()
  d <- fw_study()
  fw_put(d, fw_code("L-1", fw_cols()))
  set <- suppressMessages(tfl_fill_widths(d))
  expect_setequal(set, "L-1")
  wc <- fw_code_w(d, "L-1")
  expect_false(anyNA(wc))
  # the fitted number is not the first guess, and the id fits on one line
  guess <- vapply(.widths_listing_guess(fw_code("L-9", fw_cols()))$content[[1L]]$args$cols,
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
  # the assumption says which: fitted
  ass <- yaml::read_yaml(file.path(d, "spec", "_assumptions.yml"))
  wa <- Filter(function(x) identical(x$item, "widths"), ass)
  expect_setequal(vapply(wa, `[[`, "", "value"), "fitted widths")
  # again: nothing to do
  expect_length(suppressMessages(tfl_fill_widths(d)), 0L)
})

test_that("a width a person set stays; the fit gives the other columns theirs", {
  fw_skip()
  d <- fw_study()
  cols <- fw_cols()
  cols[[3L]]$args$width <- 31L
  fw_put(d, fw_code("L-1", cols))
  # a listing with every width set is not touched, byte for byte
  full <- lapply(fw_cols(), function(cl) { cl$args$width <- 14L; cl })
  fw_put(d, fw_code("L-3", full))
  before <- readLines(fw_file(d, "L-3"))
  set <- suppressMessages(tfl_fill_widths(d))
  expect_setequal(set, "L-1")
  expect_identical(readLines(fw_file(d, "L-3")), before)
  wc <- fw_code_w(d, "L-1")
  expect_identical(wc[3L], 31L)
  expect_false(anyNA(wc))
  # the others were fitted around the 31: the listing still fits the page
  expect_lte(sum(wc), 126L)
  expect_gte(wc[1L], max(nchar(tflspec::adae$USUBJID)))
})

test_that("a listing of the l_records template is fitted too: found by its columns argument, a width a person set stays", {
  fw_skip()
  d <- fw_study()
  # (recognised by what it is: kind listing, a template with an argument of
  # rows that have a width column; not by its name)
  expect_identical(tflspec:::.ai_listing_columns_arg("tflspec_v1/l_records", d), "columns")
  expect_true(is.na(tflspec:::.ai_listing_columns_arg("tflspec_v1/t_summary", d)))
  cols <- fw_tpl_cols()
  cols[[3L]]$width <- 31L
  fw_put(d, fw_tpl("L-2", cols))
  set <- suppressMessages(tfl_fill_widths(d))
  expect_setequal(set, "L-2")
  wt <- fw_tpl_w(d, "L-2")
  expect_false(anyNA(wt))
  expect_identical(wt[3L], 31L)
  expect_gte(wt[1L], max(nchar(tflspec::adae$USUBJID)))
  # again: nothing to do
  expect_length(suppressMessages(tfl_fill_widths(d)), 0L)
  # every width set: not touched, byte for byte
  fw_put(d, fw_tpl("L-3", lapply(fw_tpl_cols(), function(cl) { cl$width <- 14L; cl })))
  before <- readLines(fw_file(d, "L-3"))
  expect_false("L-3" %in% suppressMessages(tfl_fill_widths(d)))
  expect_identical(readLines(fw_file(d, "L-3")), before)
})

test_that("a listing template of the study's own that extends l_records is fitted as well", {
  fw_skip()
  d <- fw_study()
  tdir <- file.path(d, "spec", "series", "tflspec_v1", "templates")
  if (!dir.exists(tdir)) tdir <- file.path(d, "spec", "series", "templates")
  skip_if_not(dir.exists(tdir), "the series folder of the study is not where this test expects it")
  writeLines(c("name: l_mine", "label: My listing", "extends: l_records"), file.path(tdir, "l_mine.yml"))
  o <- fw_tpl("L-4", fw_tpl_cols())
  o$template$name <- "tflspec_v1/l_mine"
  fw_put(d, o)
  expect_identical(tflspec:::.ai_listing_columns_arg("tflspec_v1/l_mine", d), "columns")
  set <- suppressMessages(tfl_fill_widths(d))
  expect_setequal(set, "L-4")
  expect_false(anyNA(fw_tpl_w(d, "L-4")))
})

test_that("with no data the code listing gets the first guess as before and the template is left alone", {
  fw_skip()
  d <- fw_study(adam = FALSE)
  fw_put(d, fw_code("L-1", fw_cols()))
  fw_put(d, fw_tpl("L-2", fw_tpl_cols()))
  before <- readLines(fw_file(d, "L-2"))
  set <- suppressMessages(tfl_fill_widths(d))
  expect_identical(set, "L-1")
  guess <- .widths_listing_guess(fw_code("L-1", fw_cols()))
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
  expect_identical(tflspec:::.widths_fit_sample(adae), adae)
  s <- tflspec:::.widths_fit_sample(big)
  expect_identical(nrow(s), 5000L)
  # no random numbers: the same rows every time
  expect_identical(tflspec:::.widths_fit_sample(big), s)
  vs <- c("USUBJID", "TRT01A", "AEDECOD", "ASTDT", "AENDT", "AESEV", "AEREL")
  spec <- rtfreporter::listing_spec(lapply(vs, function(v) rtfreporter::listing_col(v, label = v)))
  w <- function(d) vapply(rtfreporter::fit_listing_widths(d, spec)$cols, function(cl) cl$width, 1L)
  expect_identical(w(s), w(big))
  expect_identical(w(tflspec:::.widths_fit_sample(big)), w(s))
})

# ---- the tables' ARD is built once for all of them; the listings read the study once ----

fw_tables <- function(ids, bad = character(), env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(d, "adam"))
  saveRDS(tflspec::adsl, file.path(d, "adam", "adsl.rds"))
  invisible(.test_study_init(d, adam = "adam", study_id = "ONCO-01", overwrite = TRUE))
  copy_init_series(d)
  for (id in ids) {
    o <- spec_output("table", id)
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
  n <- fw_count()
  set <- suppressMessages(tfl_fill_widths(d))
  expect_setequal(set, c("L-1", "L-2"))
  expect_identical(n$sheets, 1L)
  # the widths are the fitted ones
  expect_false(anyNA(fw_code_w(d, "L-1")))
  expect_false(anyNA(fw_code_w(d, "L-2")))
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

test_that("the widths of one report read that report's file, not every report's (tflplanner#749)", {
  skip_if_not_installed("rtfreporter")
  d <- withr::local_tempdir()
  dir.create(file.path(d, "adam"))
  saveRDS(tflspec::adsl, file.path(d, "adam", "adsl.rds"))
  invisible(.test_study_init(d, adam = "adam", study_id = "ONCO-01", overwrite = TRUE))
  copy_init_series(d)
  out <- file.path(d, "spec", "outputs")
  for (id in c("T-1", "T-2")) {
    o <- spec_output("table", id)
    o$ard <- list(analyses = list(list(id = "AGE", method = "continuous", dataset = "ADSL",
                                       population = "SAF", by = list("TRT01A"),
                                       variables = list("AGE"))))
    o$data <- list(source = "ard")
    o$content <- list(tfl_item("table_plan", list(cols = "TRT01A", rows = list(group = "variable"))),
                      tfl_item("plan_cells", list(continuous = list(n = "{N:.0f}"))))
    tfl_write_output(o, file.path(out, paste0(id, ".yml")))
  }
  # the same report as reading them all gives
  all <- tfl_read_outputs(d)
  expect_identical(.read_outputs_some(d, "T-2"), all["T-2"])
  expect_identical(.read_outputs_some(d, c("T-2", "T-1")), all[c("T-2", "T-1")])
  n <- 0L
  whole <- tfl_read_outputs
  set <- with_mocked_bindings(suppressMessages(tfl_fill_widths(d, output_id = "T-1")),
                              tfl_read_outputs = function(...) {
                                n <<- n + 1L
                                whole(...)
                              })
  expect_identical(set, "T-1")
  n <- 0L
  set <- with_mocked_bindings(suppressMessages(tfl_fill_widths(d, output_id = "T-1")),
                              tfl_read_outputs = function(...) {
                                n <<- n + 1L
                                whole(...)
                              })
  expect_length(set, 0L)
  expect_identical(n, 0L)
  # a report whose file has another name, or another report in it: all are read
  file.rename(file.path(out, "T-2.yml"), file.path(out, "other.yml"))
  expect_null(.read_outputs_some(d, "T-2"))
  file.copy(file.path(out, "T-1.yml"), file.path(out, "T-2.yml"))
  expect_null(.read_outputs_some(d, "T-2"))
  unlink(file.path(out, "T-2.yml"))
  expect_error(tfl_fill_widths(d, output_id = "T-9"), "no report 'T-9'")
})

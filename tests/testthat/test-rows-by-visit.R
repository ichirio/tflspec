# Rows of chapter 3 that no test named (t_by_visit): one basic check each,
# on the sample ADVS (fictional).

rv_report <- function(...) {
  c("id: T-1", "kind: table", "label: Vital signs by visit", "template:",
    "  name: tflspec_v1/t_by_visit", "  population: SAF", "  from: ADVS",
    "  param: [SYSBP, WEIGHT]", "  by: [TRT01A]", ...)
}

rv_resolve <- function(...) {
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(rv_report(...), f)
  tfl_template_resolve(.series_read_yaml(f), study = list(settings = list()))
}

rv_lines <- function(d, ...) readLines(bds_run(d, "T-1", rv_report(...))$rtf, warn = FALSE)

test_that("SR0965 t_by_visit extends page_standard and style_table", {
  d <- file.path(tfl_series_dir("tflspec_v1"), "templates")
  expect_identical(.series_read_yaml(file.path(d, "t_by_visit.yml"))$extends, c("page_standard", "style_table"))
})

test_that("SR0966 t_by_visit's data: the subjects narrowed by the set and subject_where, the records by the parameters and where, with the group added", {
  o <- rv_resolve("  subject_where: !r SEX == \"F\"", "  where: !r ANL01FL == \"Y\"")
  r <- stats::setNames(o$ard$analysis_data, vapply(o$ard$analysis_data, `[[`, "", "id"))
  expect_identical(names(r), c("adsl_sub", "rec_sub"))
  expect_identical(r$adsl_sub$population, "SAF")
  expect_identical(as.character(r$adsl_sub$where), "SEX == \"F\"")
  expect_identical(r$rec_sub$from, "ADVS")
  expect_identical(r$rec_sub$add, "TRT01A")
  expect_identical(as.character(r$rec_sub$where), "PARAMCD %in% c(\"SYSBP\", \"WEIGHT\") & ANL01FL == \"Y\"")
})

test_that("SR0967 SR0968 SR0970 t_by_visit's ARD: BIGN, then an analysis for each parameter by its code, the statistics for f_trend; a page for each parameter", {
  bds_skip()
  d <- bds_study(withr::local_tempdir())
  r <- bds_run(d, "T-1", rv_report())
  expect_identical(unique(r$ard$analysis_id), c("BIGN", "SYSBP", "WEIGHT", "ANY_RECORD"))
  s <- r$ard[r$ard$analysis_id == "SYSBP", ]
  expect_setequal(unique(s$variable), c("AVAL", "CHG"))
  expect_setequal(unique(unlist(s$stat_name)),
                  c("N", "mean", "sd", "median", "min", "max", "se", "mean_lcl", "mean_ucl"))
  txt <- readLines(r$rtf, warn = FALSE)
  # (no list: each page is headed by PARAM's text, SR1549)
  expect_identical(sum(grepl("Parameter: Systolic Blood Pressure (mmHg)", txt, fixed = TRUE)), 1L)
  expect_identical(sum(grepl("Parameter: Weight (kg)", txt, fixed = TRUE)), 1L)
})

test_that("SR0969 t_by_visit: the baseline has no change; its change cells are empty", {
  bds_skip()
  d <- bds_study(withr::local_tempdir())
  r <- bds_run(d, "T-1", rv_report())
  chg <- r$ard[r$ard$analysis_id == "SYSBP" & r$ard$variable == "CHG", ]
  expect_false("BASELINE" %in% unlist(chg$group2_level))
  txt <- readLines(r$rtf, warn = FALSE)
  # the baseline's first row (n): a group's value, then its change, then the other group's
  row <- txt[grep("BASELINE[\\]cell", txt)[1L] + 1L]
  # (the value cells: after \\ri0, up to \\cell)
  m <- regmatches(row, gregexpr("[\\]ri0 [^\\]*[\\]cell", row))[[1L]]
  cells <- sub("[\\]cell$", "", sub("^[\\]ri0 ", "", m))
  expect_length(cells, 4L)
  expect_identical(cells[c(1L, 3L)] != "", c(TRUE, TRUE))
  expect_identical(cells[c(2L, 4L)], c("", ""))
})

test_that("SR0973 t_by_visit has a Total column only when total is true, the last one", {
  bds_skip()
  d <- bds_study(withr::local_tempdir())
  expect_false(any(grepl("Total", rv_lines(d), fixed = TRUE)))
  txt <- rv_lines(d, "  total: true")
  row <- txt[grep("Total", txt, fixed = TRUE)[1L]]
  cells <- strsplit(row, "\\cell", fixed = TRUE)[[1L]]
  hit <- grep("Total", cells, fixed = TRUE)
  expect_true(length(hit) >= 1L)
  # (after the groups' headings)
  expect_gt(hit[1L], grep("Control", cells, fixed = TRUE)[1L])
})

test_that("SR0975 t_by_visit's rows of a visit follow the order of cells", {
  bds_skip()
  d <- bds_study(withr::local_tempdir())
  txt <- rv_lines(d, "  cells:", "    Median: \"{median}\"", "    n: \"{N}\"")
  at <- function(s) grep(paste0("[?]", s, "[\\]cell"), txt)[1L]
  expect_lt(at("Median"), at("n"))
  expect_true(is.na(at("Mean")))
})

test_that("SR0971 the visits come in the order of the study's code list, the list's order when it is set, else the number variable's", {
  bds_skip()
  at <- function(txt, v) regexpr(v, txt, ignore.case = TRUE)[[1L]]
  order_of <- function(d) {
    txt <- paste(readLines(bds_run(d, "T-1", rv_report())$rtf, warn = FALSE), collapse = "\n")
    names(sort(c(`CYCLE 2` = at(txt, "Cycle 2"), `CYCLE 3` = at(txt, "Cycle 3"))))
  }
  # no list for AVISIT: AVISITN's order
  expect_identical(order_of(bds_study(withr::local_tempdir())), c("CYCLE 2", "CYCLE 3"))
  # the study's list reversed: its order leads
  d <- bds_study(withr::local_tempdir())
  define_levels_set(d, list(list(dataset = "ADVS", variable = "AVISIT", values = rev(bds_visits))))
  expect_identical(order_of(d), c("CYCLE 3", "CYCLE 2"))
})

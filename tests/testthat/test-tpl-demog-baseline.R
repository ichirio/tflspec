# tflspec_v1/t_dm_baseline: a report template that changes only its
# parent's defaults (spec 3-1-7, SR0323; canon 2026-12-11): t_summary
# with the groups (by: TRT01A), the values' labels from the study's code
# lists and the missing row as its defaults; no report number, title or
# analysis variables.  The package's sample data (fictional) only.

db_skip <- function() {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("rtfreporter")
}

# the study's code lists the child's value_labels names (tflspec_v1's
# codelists:, SAMPLE-01's lists)
db_lists <- c("SEX", "AGEGR1", "RACE", "ETHNIC")

test_that("t_dm_baseline is t_summary with only by, value_labels, missing_row and population's defaults, cells and col_header on top", {
  f <- file.path(tfl_series_dir("tflspec_v1"), "templates", "t_dm_baseline.yml")
  y <- yaml::read_yaml(f, handlers = list(r = function(x) paste0("!r ", x)))
  # (a report template: a name, a label, its parent and defaults; no
  # processing, no page -- no title, no report number)
  expect_setequal(names(y), c("name", "label", "extends", "params"))
  expect_identical(y$extends, "t_summary")
  expect_setequal(names(y$params), c("from", "population", "by", "value_labels", "missing_row", "cells", "col_header"))
  # (the source dataset, written at the parent's default, SR1286)
  expect_identical(y$params$from, list(default = "ADSL"))
  for (p in names(y$params)) {
    expect_true(all(names(y$params[[p]]) %in% c("default", "required", "tier", "unset", "help", "description")), info = p)
  }

  kid <- tfl_arg_defs(template = "tflspec_v1/t_dm_baseline")
  mum <- tfl_arg_defs(template = "tflspec_v1/t_summary")
  expect_identical(kid$name, mum$name)
  own <- c("population", "by", "value_labels", "missing_row", "cells", "col_header")
  # every other param is the parent's, whole
  same <- !kid$name %in% own
  expect_identical(kid[same, ], mum[same, ])
  # (shown on top, their definitions else the parent's: canon 12-21)
  for (p in c("cells", "col_header")) {
    expect_identical(y$params[[p]], list(tier = "key"), info = p)
    expect_identical(kid$tier[kid$name == p], "key", info = p)
    k <- kid[kid$name == p, setdiff(names(kid), "tier")]
    m <- mum[mum$name == p, setdiff(names(mum), "tier")]
    expect_identical(k, m, info = p)
  }
  # the defaults it sets
  dflt <- stats::setNames(kid$default, kid$name)
  expect_identical(unlist(dflt$by), "TRT01A")
  expect_false(kid$required[kid$name == "by"])
  expect_true(mum$required[mum$name == "by"])
  expect_true(dflt$missing_row)
  # (a safety report: the safety set by default, where t_summary has none)
  expect_true(mum$required[mum$name == "population"])
  expect_false(kid$required[kid$name == "population"])
  vl <- dflt$value_labels
  expect_identical(names(vl), db_lists)
  expect_identical(vapply(vl, function(x) x$value, ""), stats::setNames(paste0("study$codelists$", db_lists), db_lists))
  # the analysis variables stay without a default (canon 1.12: tflplanner's)
  for (p in c("continuous", "categorical")) {
    expect_null(dflt[[p]], info = p)
    expect_identical(kid[kid$name == p, ], mum[mum$name == p, ], info = p)
  }
  # the help of its own defaults, in English and Japanese (cells and
  # col_header change only where they are shown)
  for (p in setdiff(own, c("cells", "col_header"))) {
    expect_false(is.na(kid$help_en[kid$name == p]), info = p)
    expect_false(is.na(kid$help_ja[kid$name == p]), info = p)
  }
})

# A study of the sample data with tflspec_v1 copied (its codelists: the
# study's lists) and the two reports: the child with its analysis
# variables, and t_summary with the child's defaults written out
db_study <- function(env = parent.frame()) {
  d <- as_study(withr::local_tempdir(.local_envir = env))
  vars <- c("  continuous: [AGE]", "  categorical: [AGEGR1, SEX, RACE]")
  rep <- function(id, lines) {
    writeLines(c(paste0("id: ", id), "kind: table", "label: Demographics", "template:", lines),
               file.path(d, "spec", "outputs", paste0(id, ".yml")))
  }
  rep("DB-1", c("  name: tflspec_v1/t_dm_baseline", vars))
  rep("DS-1", c("  name: tflspec_v1/t_summary", vars,
                "  population: SAF", "  by: [TRT01A]", "  missing_row: true", "  value_labels:",
                paste0("    ", db_lists, ": !r study$codelists$", db_lists)))
  d
}

# a report's ARD (its rows, the report's id left out) and RTF
db_build <- function(d, id) {
  st <- tfl_read_study_spec(d)
  a <- suppressWarnings(suppressMessages(tfl_build_ard(st, dir = d, output_id = id, save = FALSE)))
  a <- as.data.frame(a[a$output_id %in% id, , drop = FALSE])
  a$output_id <- NULL
  rownames(a) <- NULL
  f <- suppressWarnings(suppressMessages(tfl_run_output(id, dir = d)))
  list(ard = a, rtf = f)
}

# an RTF's lines but the date's and the running header's
db_body <- function(f) {
  x <- readLines(f, warn = FALSE)
  x[!grepl("[0-9]{2}:[0-9]{2}\\\\cell|\\\\creatim|^\\{\\\\header", x)]
}

test_that("a t_dm_baseline report builds its ARD and RTF, the same as t_summary with its defaults written", {
  db_skip()
  d <- db_study()
  b <- db_build(d, "DB-1")
  s <- db_build(d, "DS-1")
  expect_setequal(unique(b$ard$analysis_id), c("BIGN", "AGE", "AGEGR1", "SEX", "RACE"))
  expect_identical(b$ard, s$ard)
  expect_true(file.exists(b$rtf))
  expect_identical(db_body(b$rtf), db_body(s$rtf))

  # the key, in plain R: the safety set's subjects by TRT01A, and the
  # women of each group
  saf <- adsl[adsl$SAFFL == "Y", ]
  n <- table(saf$TRT01A)
  flat <- function(v) vapply(v, function(x) paste(unlist(x), collapse = ""), "")
  big <- b$ard[b$ard$analysis_id == "BIGN" & b$ard$stat_name == "n", ]
  expect_identical(stats::setNames(as.integer(unlist(big$stat)), flat(big$variable_level))[names(n)],
                   stats::setNames(as.integer(n), names(n)))
  sx <- b$ard[b$ard$analysis_id == "SEX" & b$ard$stat_name == "n" & flat(b$ard$variable_level) == "F", ]
  women <- table(saf$TRT01A[saf$SEX == "F"])
  expect_identical(stats::setNames(as.integer(unlist(sx$stat)), flat(sx$group1_level))[names(women)],
                   stats::setNames(as.integer(women), names(women)))
  # the values print with the study's code list's labels
  txt <- paste(readLines(b$rtf, warn = FALSE), collapse = "\n")
  expect_match(txt, "Female", fixed = TRUE)
  expect_match(txt, ">=65 years", fixed = TRUE)
})

test_that("a t_dm_baseline report changes a default as any report does", {
  db_skip()
  d <- db_study()
  writeLines(c("id: DB-2", "kind: table", "label: Demographics", "template:",
               "  name: tflspec_v1/t_dm_baseline", "  by: [TRT01P]", "  missing_row: false",
               "  categorical: [SEX]"),
             file.path(d, "spec", "outputs", "DB-2.yml"))
  st <- tfl_read_study_spec(d)
  o <- tfl_resolve_output(tfl_read_output(file.path(d, "spec", "outputs", "DB-2.yml")), st)
  cat_item <- Filter(function(x) identical(x$id, "CAT") || identical(x$id, "SEX"), o$ard$analyses)
  expect_true(length(cat_item) >= 1L)
  expect_identical(unlist(cat_item[[1L]]$by), "TRT01P")
})

test_that("a t_dm_baseline report with a categorical variable passes tfl_check_spec and builds (its labels from the study's code lists, SR0930)", {
  db_skip()
  d <- db_study()
  writeLines(c("id: DB-3", "kind: table", "label: Demographics", "template:",
               "  name: tflspec_v1/t_dm_baseline", "  categorical: [SEX]"),
             file.path(d, "spec", "outputs", "DB-3.yml"))
  r <- as.data.frame(suppressWarnings(suppressMessages(tfl_check_spec(d, build = TRUE))))
  r <- r[r$output_id %in% c("DB-1", "DB-3", "DS-1"), , drop = FALSE]
  expect_identical(r$message[r$level == "error"], character())
  f <- suppressWarnings(suppressMessages(tfl_run_output("DB-3", dir = d)))
  expect_match(paste(readLines(f, warn = FALSE), collapse = "\n"), "Female", fixed = TRUE)
})

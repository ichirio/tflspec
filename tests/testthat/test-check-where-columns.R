# SR1542, SR1543: tfl_check_spec(adam = ) says a condition's variable the data
# lack (an error, the nearest name), as R or as a map, and a blank asked for
# where the data have none (a note).  Never an error where the check cannot
# know the columns.  Fictional data only: the package's sample ADSL and ADAE.

wc_study <- function(d) {
  tplfig_study(d, c("adsl", "adae"), "WC-1")
  d
}

wc_report <- function(d, where = NULL, events = NULL, data = NULL, id = "T-1") {
  events <- events %||% "    - {id: ANY, label: Any TEAE}"
  writeLines(c("spec_version: 3", paste("id:", id), "kind: table", "label: Events", "template:",
               "  name: tflspec_v1/t_event", "  population: SAF", "  from: ADAE", "  subject_from: ADSL",
               "  by: TRT01A",
               if (length(where)) paste0("  where: ", where),
               "  events:", events, data),
             file.path(d, "spec", "outputs", paste0(id, ".yml")))
  invisible(d)
}

wc_rows <- function(d, rule = c("K37", "K38")) {
  old <- setwd(d)
  on.exit(setwd(old), add = TRUE)
  r <- suppressMessages(suppressWarnings(tfl_check_spec(d, adam = TRUE)))
  # (K37 says "is not a column of", K38 "is asked for")
  pat <- c(K37 = "is not a column of", K38 = "is asked for")[rule]
  r[grepl(paste(pat, collapse = "|"), r$message), , drop = FALSE]
}

wc_findings <- function(d) {
  suppressMessages(suppressWarnings(tfl_check_findings(d, data = TRUE)))
}

wc_skip <- function() {
  skip_on_cran()
  for (p in c("haven", "cards")) skip_if_not_installed(p)
}

test_that("SR1542 a condition's variable the data lack is an error with the nearest name, as R and as a map", {
  wc_skip()
  for (w in c("!r AESERR == \"Y\"", "{AESERR: Y}", "!r 'AESEV == \"MILD\" & AESERR == \"Y\"'")) {
    d <- wc_study(withr::local_tempdir())
    wc_report(d, where = w)
    r <- wc_rows(d, "K37")
    expect_identical(nrow(r), 1L, info = w)
    expect_identical(r$level, "error", info = w)
    expect_match(r$message, "`AESERR` is not a column of ADAE", fixed = TRUE, info = w)
    expect_match(r$message, "Did you mean `AESER`?", fixed = TRUE, info = w)
  }
  # (a row of t_event's events)
  d <- wc_study(withr::local_tempdir())
  wc_report(d, events = "    - {id: SER, label: Serious, where: {AESERR: Y}}")
  r <- wc_rows(d, "K37")
  expect_identical(nrow(r), 1L)
  expect_match(r$message, "`AESERR`", fixed = TRUE)
  # (a variable the data have, as R and as a map: nothing)
  d <- wc_study(withr::local_tempdir())
  wc_report(d, where = "{AESER: Y, AESEV: [MILD, MODERATE]}")
  expect_identical(nrow(wc_rows(d)), 0L)
})

test_that("SR1542 no error where the columns cannot be known or a step of the report makes them", {
  wc_skip()
  # (a column the report's own data row derives, brings by add, or an R step makes)
  d <- wc_study(withr::local_tempdir())
  wc_report(d, where = "!r NEWVAR == \"Y\"",
            data = c("data:", "  - id: rec_sub", "    from: ADAE", "    derive: {NEWVAR: !r 'AESER'}"))
  expect_identical(nrow(wc_rows(d, "K37")), 0L)
  d <- wc_study(withr::local_tempdir())
  wc_report(d, where = "!r NEWVAR == \"Y\"",
            data = c("data:", "  - id: rec_sub", "    from: ADAE", "    then: !r dplyr::mutate(NEWVAR = AESER)"))
  expect_identical(nrow(wc_rows(d, "K37")), 0L)
  # (outside the data: a column by `$`, a package function, a constant, a name of base R)
  for (w in c("!r AESER == \"Y\" & x$y > 1", "!r AESER == \"Y\" & stats::median(AGE) > 1", "!r AESER == \"Y\" & pi > 3",
              "!r .env$limit < AGEMAX", "!r AESER %in% letters")) {
    d <- wc_study(withr::local_tempdir())
    wc_report(d, where = w)
    expect_identical(nrow(wc_rows(d, "K37")), 0L, info = w)
  }
})

test_that("SR1543 a blank asked for (~) of a variable that has none in the data is a note", {
  wc_skip()
  d <- wc_study(withr::local_tempdir())
  wc_report(d, where = "{AESER: [Y, ~]}")
  r <- wc_rows(d, "K38")
  expect_identical(nrow(r), 1L)
  expect_identical(r$level, "note")
  expect_match(r$message, "a blank of `AESER` is asked for (`~`), and ADAE has no blank `AESER`", fixed = TRUE)
  d <- wc_study(withr::local_tempdir())
  wc_report(d, where = "{AESER: Y}")
  expect_identical(nrow(wc_rows(d, "K38")), 0L)
})

test_that("SR1542 SR1543 every bundled template, with the study's data: not one finding of K37 or K38", {
  wc_skip()
  d <- ep_study(withr::local_tempdir())
  adam <- file.path(d, "adam")
  r <- suppressMessages(suppressWarnings(tfl_check_spec(d, adam = TRUE)))
  hit <- r[grepl("is not a column of|is asked for", r$message), c("output_id", "message"), drop = FALSE]
  expect_identical(nrow(hit), 0L, info = paste(utils::capture.output(print(hit)), collapse = "\n"))
  # (the study's data are read: one typo in one more report is the one finding)
  writeLines(c("id: X-typo", "kind: table", "template:", "  name: tflspec_v1/t_ae_overview", "  where: {AESERR: Y}"),
             file.path(d, "spec", "outputs", "X-typo.yml"))
  r <- suppressMessages(suppressWarnings(tfl_check_spec(d, adam = TRUE)))
  hit <- r[grepl("is not a column of", r$message), , drop = FALSE]
  expect_true(any(hit$output_id %in% "X-typo"))
  expect_true(all(hit$output_id %in% "X-typo"))
})

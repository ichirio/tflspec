# SR1476 (3-1-20): cont_label and min_group_rows, the arguments of the paging
# card (plan_paginate_rows) in every template that keeps groups of rows together;
# their defaults are the series' (`!series cont_label`, `!series min_group_rows`)
# and the default report does not change.  The fictional sample study's data.

pa_templates <- function() {
  dir <- file.path(tfl_series_dir("tflspec_v1"), "templates")
  fs <- list.files(dir, "[.]yml$", full.names = TRUE)
  Filter(function(f) any(grepl("^\\s*-\\s+plan_paginate_rows:", readLines(f, warn = FALSE))), fs)
}

# The listings that page without keeping groups of rows together: the two
# arguments would change nothing there, so they have neither.  A listing that
# pages by group one day leaves this list and gets both.
pa_no_groups <- c(
  l_records = "a listing of records: no row has rows under it, the card sets no group split",
  t_listing_summary = "a listing: a row a subject and parameter, no heading with rows under it")
# (t_event pages in groups too: a row with `indent: 1` rows under it is a group;
# its own test is below)

test_that("SR1476: every template that keeps groups of rows together has cont_label and min_group_rows, from the series; the listings that do not, have neither", {
  fs <- pa_templates()
  expect_setequal(sub("[.]yml$", "", basename(fs)),
                  c("t_summary", "t_hierarchy", "t_event", "t_response", "t_survival", "t_by_visit",
                    "t_lab_shift_grade", "t_pk_conc", "t_listing_summary", "l_records"))
  for (f in fs) {
    x <- readLines(f, warn = FALSE)
    nm <- sub("[.]yml$", "", basename(f))
    has <- c(any(x == "    default: !series cont_label"), any(x == "    default: !series min_group_rows"))
    cards <- x[grepl("max_rows: \"[{]max_rows[}]\"", x)]
    expect_gt(length(cards), 0L)
    if (nm %in% names(pa_no_groups)) {
      expect_false(any(has), label = nm)
      expect_false(any(grepl("min_group_rows|cont_label", x)), label = nm)
    } else {
      expect_true(all(has), label = nm)
      # both reach the card: every plan_paginate_rows map that sets max_rows sets them too
      expect_true(all(grepl("min_group_rows: \"[{]min_group_rows[}]\", cont_label: \"[{]cont_label[}]\"", cards)),
                  label = nm)
    }
  }
  v <- yaml::read_yaml(file.path(tfl_series_dir("tflspec_v1"), "series.yml"))
  expect_identical(v$values$cont_label, " (Cont.)")
  expect_identical(v$values$min_group_rows, 2L)
  expect_true(all(c("cont_label", "min_group_rows") %in% names(v$descriptions)))
})

# the tables walked, each with a max_rows that makes a heading go on over a page
# (t_event: a row an event, no heading goes on, so it is not walked here)
pa_rows <- c(t_hierarchy = 6, t_by_visit = 6, t_pk_conc = 6, t_summary = 4, t_response = 4, t_survival = 4)

pa_run <- function(d, id, extra = character()) {
  f <- file.path(d, "spec", "outputs", paste0(id, ".yml"))
  x <- readLines(f)
  writeLines(c(x, extra), f)
  rtf <- readLines(suppressMessages(tfl_run_output(id, dir = d)), warn = FALSE)
  rtf <- gsub("Generated on: [^\\\\]*", "Generated on: X", rtf)
  rtf[!grepl("Rtmp", rtf, fixed = TRUE)]
}

test_that("SR1476: over a page break the default report is the same with the defaults written out", {
  skip_if_not_installed("haven")
  d <- ep_study(withr::local_tempdir())
  for (id in names(pa_rows)) {
    f <- file.path(d, "spec", "outputs", paste0("X-", id, ".yml"))
    x <- readLines(f)
    out <- function(extra) {
      writeLines(x, f)
      pa_run(d, paste0("X-", id), extra)
    }
    mr <- paste0("  max_rows: ", pa_rows[[id]])
    plain <- out(mr)
    expect_true(any(grepl("(Cont.)", plain, fixed = TRUE)), label = id)
    expect_identical(out(c(mr, "  cont_label: \" (Cont.)\"", "  min_group_rows: 2")), plain)
    writeLines(x, f)
  }
})

test_that("SR1476: cont_label is the text after a heading that goes on over a page; min_group_rows the least rows kept with it", {
  skip_if_not_installed("haven")
  d <- ep_study(withr::local_tempdir())
  go <- function(id, ...) {
    f <- file.path(d, "spec", "outputs", paste0("X-", id, ".yml"))
    x <- readLines(f)
    on.exit(writeLines(x, f), add = TRUE)
    pa_run(d, paste0("X-", id), c(...))
  }
  n <- function(rtf, s) sum(grepl(s, rtf, fixed = TRUE))
  # a table (t_hierarchy) and the by-page tables (t_by_visit, t_pk_conc)
  for (id in names(pa_rows)) {
    mr <- paste0("  max_rows: ", pa_rows[[id]])
    base <- go(id, mr)
    lab <- go(id, mr, "  cont_label: \" MORE\"")
    expect_gt(n(base, "(Cont.)"), 0L)
    expect_equal(n(lab, "(Cont.)"), 0L)
    expect_equal(n(lab, "MORE"), n(base, "(Cont.)"))
  }
  base <- go("t_hierarchy", "  max_rows: 9")
  none <- go("t_hierarchy", "  max_rows: 9", "  min_group_rows: 0")
  six <- go("t_hierarchy", "  max_rows: 9", "  min_group_rows: 6")
  expect_false(identical(none, base))
  expect_false(identical(six, base))
  expect_false(identical(six, none))
  bv <- go("t_by_visit", "  max_rows: 6")
  expect_false(identical(go("t_by_visit", "  max_rows: 6", "  min_group_rows: 0"), bv))
  expect_false(identical(go("t_by_visit", "  max_rows: 6", "  min_group_rows: 6"), bv))
})

test_that("SR1476: a wrong cont_label or min_group_rows stops with a message that names it", {
  skip_if_not_installed("haven")
  d <- ep_study(withr::local_tempdir())
  go <- function(id, extra) {
    f <- file.path(d, "spec", "outputs", paste0("X-", id, ".yml"))
    x <- readLines(f)
    on.exit(writeLines(x, f), add = TRUE)
    pa_run(d, paste0("X-", id), c("  max_rows: 9", extra))
  }
  expect_error(go("t_summary", "  min_group_rows: abc"), "min_group_rows is a number")
  expect_error(go("t_summary", "  min_group_rows: -1"), "`min_group_rows` must be a single non-negative whole number")
  expect_error(go("t_summary", "  min_group_rows: 1.5"), "`min_group_rows` must be a single non-negative whole number")
  expect_error(go("t_summary", "  cont_label: [a, b]"), "cont_label is one value")
  expect_error(go("t_by_visit", "  cont_label: 5"), "`cont_label` must be a single string")
})

test_that("SR1476: t_event, a row with rows under it (indent: 1) is a group: both arguments act", {
  skip_if_not_installed("haven")
  d <- ep_study(withr::local_tempdir())
  f <- file.path(d, "spec", "outputs", "X-t_event.yml")
  x0 <- readLines(f)
  hd <- x0[seq_len(which(grepl("^kind:", x0))[1] - 1L)]
  ev <- c("    - {id: ANY, label: Any TEAE}",
          "    - {id: S1, label: Mild, where: !r AESEV == \"MILD\", indent: 1}",
          "    - {id: S2, label: Moderate, where: !r AESEV == \"MODERATE\", indent: 1}",
          "    - {id: S3, label: Severe, where: !r AESEV == \"SEVERE\", indent: 1}",
          "    - {id: S4, label: Other, where: !r AESEV == \"X\", indent: 1}",
          "    - {id: SER, label: Any serious TEAE, where: !r AESER == \"Y\"}",
          "    - {id: R1, label: Related, where: !r AEREL == \"RELATED\", indent: 1}",
          "    - {id: R2, label: Not related, where: !r AEREL != \"RELATED\", indent: 1}",
          "    - {id: R3, label: Unknown, where: !r AEREL == \"Y\", indent: 1}")
  go <- function(mr, ...) {
    writeLines(c(hd, "kind: table", "template:", "  name: tflspec_v1/t_event", "  from: ADAE",
                 "  by: [TRT01A]", "  events:", ev, paste0("  max_rows: ", mr), c(...)), f)
    rtf <- readLines(suppressMessages(tfl_run_output("X-t_event", dir = d)), warn = FALSE)
    rtf <- gsub("Generated on: [^\\\\]*", "Generated on: X", rtf)
    rtf[!grepl("Rtmp", rtf, fixed = TRUE)]
  }
  n <- function(rtf, s) sum(grepl(s, rtf, fixed = TRUE))
  base <- go(4)
  expect_gt(n(base, "(Cont.)"), 0L)
  expect_identical(go(4, "  cont_label: \" (Cont.)\"", "  min_group_rows: 2"), base)
  lab <- go(4, "  cont_label: \" MORE\"")
  expect_equal(n(lab, "(Cont.)"), 0L)
  expect_equal(n(lab, "MORE"), n(base, "(Cont.)"))
  five <- go(5)
  expect_false(identical(go(5, "  min_group_rows: 0"), five))
  expect_false(identical(go(5, "  min_group_rows: 6"), five))
})

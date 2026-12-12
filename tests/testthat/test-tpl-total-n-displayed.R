# The Total column counts the subjects of the groups the table shows: those
# with a value of `by` (not NA, not blank), as the column headings' N (BIGN)
# do, so the heading's Total N is the Total cells' denominator.  The package's
# sample data (fictional): some subjects have no arm.

tnd_skip <- function() {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("rtfreporter")
}

# (the sample ADSL with the arm of six safety subjects missing; a missing
# text is a blank in the .xpt)
tnd_adsl <- function() {
  s <- tflspec::adsl
  s$TRT01A[which(s$SAFFL %in% "Y")[1:6]] <- NA
  s
}

tnd_study <- function(d) {
  dir.create(file.path(d, "adam"), recursive = TRUE)
  haven::write_xpt(tflspec:::.ai_chr(tnd_adsl()), file.path(d, "adam", "adsl.xpt"))
  haven::write_xpt(tflspec:::.ai_chr(tflspec::adae), file.path(d, "adam", "adae.xpt"))
  .test_study_init(d, adam = "adam", study_id = "TND-1")
  copy_series_templates(d, series = "tflspec_v1", dir = test_path("fixtures", "twin", "series"))
  d
}

tnd_ard <- function(d, id, lines) {
  f <- file.path(d, "spec", "outputs", paste0(id, ".yml"))
  writeLines(lines, f)
  invisible(copy_series_templates(d, series = "tflspec_v1"))
  st <- tfl_read_study_spec(d)
  tfl_write_output(tfl_template_to_spec(tfl_read_output(f), st), f)
  st <- tfl_read_study_spec(d)
  suppressMessages(tfl_build_ard(st, dir = d, output_id = id, save = FALSE))
}

tnd_lines <- function(id, template, tpl, data = character()) {
  c(paste0("id: ", id), "kind: table", "label: Total column",
    "common:", "  population: SAF",
    "codelists:", "  TRT01A:", "    - value: Drug X", "    - value: Control",
    "template:", paste0("  name: tflspec_v1/", template), tpl,
    if (length(data)) c("data:", data))
}

# the heading's Total N, the denominators of the Total's cells, and the
# subjects with a value of the arm
tnd_check <- function(ard) {
  head_n <- tfl_bign_values(ard, total = "Total")$n[["Total"]]
  ov <- as.data.frame(ard)
  ov <- ov[!ov$analysis_id %in% "BIGN" & is.na(vapply(ov$group1, function(g)
    if (length(g)) as.character(g[[1L]]) else NA_character_, "")) &
      ov$stat_name %in% "N", , drop = FALSE]
  list(head = head_n, den = unique(as.numeric(unlist(ov$stat))))
}

tnd_n_arm <- function() {
  s <- tnd_adsl()
  sum(s$SAFFL %in% "Y" & !is.na(s$TRT01A) & nzchar(as.character(s$TRT01A)))
}

test_that("SR1099 SR0738: tflspec_summary: the Total's denominator is the heading's N, the subjects with an arm", {
  tnd_skip()
  s <- tnd_adsl()
  expect_true(any(s$SAFFL %in% "Y" & is.na(s$TRT01A)))
  d <- tnd_study(file.path(tempdir(), "tnd-sum"))
  on.exit(unlink(d, recursive = TRUE))
  ard <- tnd_ard(d, "S-1", tnd_lines("S-1", "tflspec_summary", c(
    "  by: [TRT01A]", "  categorical: [SEX]", "  continuous: [AGE]", "  total: true")))
  r <- tnd_check(ard)
  expect_identical(r$den, r$head)
  expect_identical(r$head, as.numeric(tnd_n_arm()))
})

test_that("SR1099 SR0759: tflspec_hierarchy: the Total's denominator is the heading's N, the subjects with an arm", {
  tnd_skip()
  d <- tnd_study(file.path(tempdir(), "tnd-hier"))
  on.exit(unlink(d, recursive = TRUE))
  ard <- tnd_ard(d, "H-1", tnd_lines("H-1", "tflspec_hierarchy", c(
    "  from: ADAE", "  by: [TRT01A]", "  hierarchy: [AEBODSYS, AEDECOD]", "  total: true"),
    c("  - id: rec_sub", "    where: !r TRTEMFL == \"Y\"")))
  r <- tnd_check(ard)
  expect_identical(r$den, r$head)
  expect_identical(r$head, as.numeric(tnd_n_arm()))
})

test_that("SR1099 SR0779: tflspec_shift: the Total's denominator is the heading's N, the subjects with an arm", {
  tnd_skip()
  d <- file.path(tempdir(), "tnd-shift")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  on.exit(unlink(d, recursive = TRUE))
  haven::write_xpt(tflspec:::.ai_chr(tnd_adsl()), file.path(d, "adam", "adsl.xpt"))
  haven::write_xpt(tflspec:::.ai_chr(tflspec::adlb), file.path(d, "adam", "adlb.xpt"))
  .test_study_init(d, adam = "adam", study_id = "TND-2")
  copy_series_templates(d, series = "tflspec_v1", dir = test_path("fixtures", "twin", "series"))
  rule <- paste0("dplyr::arrange(match(ANRIND, c(\"HIGH\", \"LOW\", \"NORMAL\"))) |> ",
                 "dplyr::distinct(USUBJID, PARAMCD, .keep_all = TRUE)")
  ard <- tnd_ard(d, "SH-1", c(
    "id: SH-1", "kind: table", "label: Shift", "common:", "  population: SAF",
    "template:", "  name: tflspec_v1/tflspec_shift", "  by: [TRT01A]", "  total: true", "data:", c(
    "  - id: rec_sub",
    paste0("    where: !r PARAMCD %in% c(\"ALT\", \"HGB\") & !ABLFL %in% \"Y\" & ",
           "AVISIT != \"WORST POST-BASELINE\""),
    paste0("    then: !r '", rule, "'"))))
  a <- as.data.frame(ard)
  head_n <- tfl_bign_values(a, total = "Total")$n[["Total"]]
  chr <- function(v) vapply(v, function(g) if (length(g)) as.character(g[[1L]]) else "", "")
  x <- a[a$analysis_id %in% "ALT" & a$stat_name %in% "N", , drop = FALSE]
  grouped <- Reduce(`|`, lapply(grep("^group[0-9]+$", names(x), value = TRUE),
                                function(k) chr(x[[k]]) == "TRT01A"))
  grouped <- grouped & !is.na(grouped)
  den <- unique(as.numeric(unlist(x$stat[!grouped])))
  expect_identical(den, head_n)
  expect_identical(head_n, as.numeric(tnd_n_arm()))
})

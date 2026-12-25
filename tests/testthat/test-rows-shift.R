# Rows of chapter 3 that no test named (t_shift): one basic check each, on
# the sample ADLB (fictional).

rs_study <- function(d) {
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in list(list("adsl", tflspec::adsl), list("adlb", tflspec::adlb))) {
    haven::write_xpt(tflspec:::.ai_chr(x[[2L]]), file.path(d, "adam", paste0(x[[1L]], ".xpt")))
  }
  .test_study_init(d, adam = "adam", study_id = "RS-1")
  copy_series_templates(d, series = "tflspec_v1", dir = test_path("fixtures", "twin", "series"))
  d
}

rs_rule <- "dplyr::arrange(match(ANRIND, c(\"HIGH\", \"LOW\", \"NORMAL\"))) |> dplyr::distinct(USUBJID, PARAMCD, .keep_all = TRUE)"

rs_report <- function() {
  c("id: S-1", "kind: table", "label: Shift from baseline", "template:",
    "  name: tflspec_v1/t_shift", "  population: SAF", "  by: [TRT01A]", "data:",
    "  - id: rec_sub",
    "    where: !r PARAMCD %in% c(\"ALT\", \"HGB\") & !ABLFL %in% \"Y\" & AVISIT != \"WORST POST-BASELINE\"",
    paste0("    then: !r '", rs_rule, "'"))
}

test_that("SR0775 t_shift's group headings show the BIGN N on every page", {
  skip_on_cran()
  for (p in c("haven", "cards", "rtfreporter")) skip_if_not_installed(p)
  d <- rs_study(withr::local_tempdir())
  writeLines(rs_report(), file.path(d, "spec", "outputs", "S-1.yml"))
  copy_series_templates(d, series = "tflspec_v1")
  st <- tfl_read_study_spec(d)
  f <- file.path(d, "spec", "outputs", "S-1.yml")
  tfl_write_output(tfl_template_to_spec(tfl_read_output(f), st), f)
  suppressMessages(tfl_build_ard(tfl_read_study_spec(d), dir = d, output_id = "S-1"))
  txt <- readLines(tfl_run_output("S-1", dir = d), warn = FALSE)
  # one page for each parameter
  at <- grep("Parameter: ", txt, fixed = TRUE)
  expect_length(at, 2L)
  pages <- lapply(seq_along(at), function(i) txt[at[i]:(c(at[-1L], length(txt) + 1L)[i] - 1L)])
  n <- vapply(pages, function(p) sum(grepl("Drug X (N=", p, fixed = TRUE)), 1L)
  expect_identical(n, c(1L, 1L))
})

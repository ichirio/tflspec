test_that("an ADSL with no ETHNIC: demog's table of the variables given, as written; A = B", {
  skip_on_cran()
  skip_if_not_installed("cards")
  skip_if_not_installed("haven")
  d <- tempfile()
  on.exit(unlink(d, recursive = TRUE))
  dir.create(file.path(d, "adam"), recursive = TRUE)
  sl <- adsl
  sl$ETHNIC <- NULL
  haven::write_xpt(tflspec:::.ai_chr(sl), file.path(d, "adam", "adsl.xpt"))
  .test_study_init(d, adam = "adam", study_id = "NO-ETH")
  copy_init_series(d)
  o <- tfl_set_report_set(tfl_output("T-9-1", "table", label = "Demographics",
                  template = list(name = "demog", by = "TRT01A", continuous = "AGE",
                                                              categorical = c("AGEGR1", "SEX", "RACE"))), "SAF")
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-9-1.yml"))
  st <- tfl_read_study_spec(d)
  code <- tfl_ard_code(st, output_id = "T-9-1", save = FALSE, part = "body")
  expect_false(grepl("variables = cards::any_of", paste(code, collapse = "\n"), fixed = TRUE))
  ard <- suppressMessages(tfl_build_ard(st, output_id = "T-9-1", dir = d, save = FALSE))
  ro <- tfl_resolve_output(tfl_read_output(file.path(d, "spec", "outputs", "T-9-1.yml")), st)
  tab <- function(p) {
    t <- as.data.frame(suppressMessages(rtfreporter::plan_apply(p, "table")))
    t[] <- lapply(t, as.character)
    t
  }
  b <- tab(suppressMessages(tfl_content_run(ro, ard)))
  expect_false(any(grepl("Ethnic", unlist(b))))
  expect_true(any(grepl("Race", unlist(b))))
  e <- new.env()
  e$ard <- ard
  suppressMessages(eval(parse(text = tfl_content_code(ro, pipe = "|>")), envir = e))
  expect_identical(tab(e$plan), b)
})

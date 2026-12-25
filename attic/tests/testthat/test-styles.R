# Moved out of tests/testthat/test-styles.R (attic).

test_that("titles_at / footnotes_at stop (canon :433); titles and footnotes print where they are written", {
  s <- st_study()
  o <- st_report()
  o$page$footnotes <- list(`1` = list(left = "SD: standard deviation."))
  ro <- tfl_resolve_output(o, s)
  code <- tfl_report_code(ro, content = "plan", study = s)
  expect_true(any(grepl("rtf_titles(", code, fixed = TRUE)))
  expect_true(any(grepl("rtf_footnotes(", code, fixed = TRUE)))
  # (no setting moves them: one given in code is not read)
  s$study$settings <- list(titles_at = "header", footnotes_at = "footer")
  expect_identical(tfl_report_code(ro, content = "plan", study = s), code)
  # a study.yml that has one stops, in both readers and in the sheets' converter
  d <- tempfile("st-at-")
  dir.create(d)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  for (k in c("titles_at", "footnotes_at")) {
    write_study_yml(d, c("study_id: S-1", "settings:", paste0("  ", k, ": header")))
    e <- tryCatch(tfl_read_study_spec(d), error = function(e) e)
    expect_s3_class(e, "tflspec_spec_keys")
    expect_identical(e$problems$form, k)
    expect_match(conditionMessage(e), paste0("`settings: ", k, "`: study.yml `settings: ", k,
                                             "` is no longer read: a "))
    expect_error(tflspec:::.tr_study(d, "tfl_tpl()"), k, class = "tflspec_spec_form")
    expect_error(tfl_yaml_from_sheets(list(study = list(settings = stats::setNames(list("header"), k))),
                                      file.path(d, "out")), k, class = "tflspec_spec_form")
  }
})

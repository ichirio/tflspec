# tfl_check_spec(): the rows only the user can settle carry settled_by = "user"
# (R/check_spec_rules.R, SR1369)

test_that("the sample COMPANY / STATUS rows are the user's; every other row is not", {
  d <- withr::local_tempdir("settled")
  file.copy(list.files(system.file("extdata", "spec-yaml", package = "tflspec"), full.names = TRUE),
            d, recursive = TRUE)
  copy_series_templates(d, series = "tflspec_v1")
  copy_series_parts(d)
  p <- suppressWarnings(suppressMessages(tfl_check_spec(d, adam = FALSE)))
  # (the column is the last: a reader of the first five by position is not moved)
  expect_identical(names(p), c("output_id", "part", "item", "level", "message", "settled_by"))
  user <- p[p$settled_by == "user", , drop = FALSE]
  expect_setequal(user$item, c("{COMPANY}", "{STATUS}"))
  expect_true(all(user$level == "warning"))
  expect_true(all(p$settled_by[p$settled_by != "user"] == ""))
  # a warning a draft can settle stays unmarked (the page's titles printed twice)
  expect_true(any(p$level == "warning" & p$item == "titles" & p$settled_by == ""))
  # tfl_check_reports(): the count; tfl_check_fix_text(): the user's rows are not for the agent
  rep <- tfl_check_reports(p)
  expect_identical(rep$user[rep$output_id == "T-14-1-1"], 2L)
  txt <- tfl_check_fix_text(p)
  expect_false(any(grepl("COMPANY", txt, fixed = TRUE)))
  expect_match(txt[["T-14-1-1"]], "titles", fixed = TRUE)
  # only the user's rows left: nothing for the agent to fix
  only <- p[p$settled_by == "user" | p$level == "note", , drop = FALSE]
  attr(only, "ids") <- attr(p, "ids")
  expect_length(tfl_check_fix_text(only), 0L)
  # a result without the column (an older one): counts 0
  old <- p[, 1:5]
  attr(old, "ids") <- attr(p, "ids")
  expect_identical(tfl_check_reports(old)$user, rep(0L, length(attr(p, "ids"))))
})

test_that("a result without the column (an older one, or built by hand) still gives its fix text", {
  p <- tflspec:::.check_rows(output_id = "T-1", part = "ard", item = "x", level = "warning", message = "m")
  expect_match(tfl_check_fix_text(p)[["T-1"]], "WARNING (ard, x): m", fixed = TRUE)
})

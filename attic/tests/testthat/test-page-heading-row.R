# Moved out of tests/testthat/test-page-heading-row.R (attic).

test_that("shift and param_change: the Parameter line where the mark is, on every page, left", {
  skip_on_cran()
  hd_skip()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  d <- hd_study(withr::local_tempdir())
  for (tpl in c("shift", "param_change")) {
    id <- paste0("T-", toupper(tpl))
    hd_write(d, id, tpl, hd_shell())
    t <- hd_page1(d, id)
    is_head <- startsWith(t$text, "Parameter: ")
    expect_gt(sum(is_head), 1L)
    # page 1: the shell's lines, the parameter's third
    expect_identical(t$text[1:4], c(hd_shell_texts[1:2], t$text[3L], hd_shell_texts[3L]))
    expect_true(is_head[3L], info = tpl)
    # every page: the same four lines in the same order, the heading's `left` kept
    n <- sum(is_head)
    expect_identical(which(is_head), seq(3L, by = 4L, length.out = n), info = tpl)
    expect_identical(t$text[!is_head], rep(hd_shell_texts, n), info = tpl)
    expect_true(all(t$align[is_head] == "l"), info = tpl)
    expect_true(all(t$align[!is_head] == "c"), info = tpl)
    # a heading in the middle, its alignment the row's
    hd_write(d, id, tpl, hd_shell(list(right = "{PAGE_HEADING}")))
    t <- hd_page1(d, id)
    expect_true(all(t$align[startsWith(t$text, "Parameter: ")] == "r"), info = tpl)
  }
})

test_that("a report with no mark keeps the Parameter line last, as it was", {
  skip_on_cran()
  hd_skip()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  d <- hd_study(withr::local_tempdir())
  hd_write(d, "T-SH0", "shift", hd_shell(list(center = "Population line")))
  t <- hd_page1(d, "T-SH0")
  expect_identical(t$text[1:4], c(hd_shell_texts[1:2], "Population line", hd_shell_texts[3L]))
  # (the mark's place taken by a plain line: the heading is a line after the four)
  expect_true(startsWith(t$text[5L], "Parameter: "))
  expect_identical(t$align[5L], "l")
})

test_that("lab_shift and pk_conc: the mark places their heading too", {
  skip_on_cran()
  hd_skip()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  d <- hd_study(withr::local_tempdir())
  for (tpl in c("lab_shift", "pk_conc")) {
    id <- paste0("T-", toupper(tpl))
    hd_write(d, id, tpl, hd_shell())
    t <- hd_page1(d, id)
    expect_identical(t$text[c(1:2, 4L)], hd_shell_texts, info = tpl)
    expect_false(t$text[3L] %in% hd_shell_texts, info = tpl)
    expect_identical(t$align[3L], "l", info = tpl)
  }
})

test_that("no heading to place: the mark's row is dropped (no parameter pages; demog; defaults)", {
  skip_on_cran()
  hd_skip()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  d <- hd_study(withr::local_tempdir())
  hd_write(d, "T-SHNP", "shift", hd_shell(), args = list(page_by = FALSE))
  t <- hd_page1(d, "T-SHNP")
  expect_identical(t$text, hd_shell_texts)
  hd_write(d, "T-DM", "demog", hd_shell())
  t <- hd_page1(d, "T-DM")
  expect_identical(t$text, hd_shell_texts)
  # the mark in the study's page (its copy's `standard`, canon 12-01 :516): a
  # report with a heading has it there, one without drops it
  std <- file.path(tflspec:::.study_series_root(d), "tflspec_v1", "templates", "page_standard.yml")
  pg <- tflspec:::.series_read_yaml(std)$page
  pg$titles <- list(`1` = list(center = "Table 14.3.4.2"), `2` = list(center = "Shift Table of Laboratory Values"),
                    `3` = list(left = "{PAGE_HEADING}"), `4` = list(center = "(Safety Analysis Set)"))
  set_series_page(d, pg)
  hd_write(d, "T-SHD", "shift")
  hd_write(d, "T-DMD", "demog")
  t <- hd_page1(d, "T-SHD")
  expect_identical(t$text[c(1:2, 4L)], hd_shell_texts)
  expect_true(startsWith(t$text[3L], "Parameter: "))
  expect_identical(hd_page1(d, "T-DMD")$text, hd_shell_texts)
})

test_that("the mark with other text, or twice: rtfreporter's message reaches the run", {
  skip_on_cran()
  hd_skip()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  d <- hd_study(withr::local_tempdir())
  hd_write(d, "T-TXT", "shift", hd_shell(list(left = "{PAGE_HEADING}", right = "Page {PAGE}")))
  expect_error(tfl_run_output("T-TXT", dir = d), "title row of its own")
  hd_write(d, "T-TXT", "shift", hd_shell(list(left = "Parameter {PAGE_HEADING}")))
  expect_error(tfl_run_output("T-TXT", dir = d), "title row of its own")
  two <- hd_shell()
  two[["5"]] <- list(left = "{PAGE_HEADING}")
  hd_write(d, "T-TXT", "shift", two)
  expect_error(tfl_run_output("T-TXT", dir = d), "in 2 rows")
})

test_that("the mark goes through the sheets and back, and the workbook", {
  skip_on_cran()
  hd_skip()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  d <- hd_study(withr::local_tempdir())
  hd_write(d, "T-SH", "shift", hd_shell())
  hd_write(d, "T-PC", "param_change", hd_shell(list(right = "{PAGE_HEADING}")))
  before <- hd_page1(d, "T-SH")
  # the sheets: the row is a titles line with the mark, and back
  sh <- tfl_sheets_from_yaml(d)
  tt <- sh$table$titles
  expect_identical(tt$left[tt$output_id == "T-SH" & tt$line == "3"], "{PAGE_HEADING}")
  expect_identical(tt$right[tt$output_id == "T-PC" & tt$line == "3"], "{PAGE_HEADING}")
  d2 <- withr::local_tempdir()
  copy_series_templates(d2, series = "tflspec_v1")
  # (the company's tokens: the study's spec/options.yml, already in `to`)
  file.copy(file.path(d, "spec", "options.yml"), file.path(d2, "spec"))
  tfl_yaml_from_sheets(sh, d2, overwrite = TRUE)
  back <- tfl_read_outputs(d2)
  expect_identical(back[["T-SH"]]$page$titles, hd_shell())
  expect_identical(back[["T-PC"]]$page$titles, hd_shell(list(right = "{PAGE_HEADING}")))
  file.copy(file.path(d, "adam"), d2, recursive = TRUE)
  file.copy(file.path(d, "study.yml"), d2, overwrite = TRUE)
  expect_identical(hd_page1(d2, "T-SH"), before)
  # the flat workbook: imported onto reports that have no mark, it puts it there
  skip_if_not_installed("openxlsx")
  skip_if_not_installed("readxl")
  x <- tempfile(fileext = ".xlsx")
  on.exit(unlink(x), add = TRUE)
  tfl_write_spec_xlsx(d, x)
  plain <- hd_shell()[c("1", "2", "4")]
  names(plain) <- c("1", "2", "3")
  hd_write(d, "T-SH", "shift", plain)
  hd_write(d, "T-PC", "param_change", plain)
  res <- tfl_import_spec_xlsx(d, x)
  expect_true(all(c("T-SH / 3", "T-PC / 3") %in% res$changes$key))
  expect_identical(tfl_read_outputs(d)[["T-SH"]]$page$titles, hd_shell())
  expect_identical(hd_page1(d, "T-SH"), before)
  # (no error; the series' standard header prints the label and title the
  # shell's titles repeat, a warning of the shell's own)
  r <- tfl_check_spec(d)
  expect_identical(nrow(r[r$level == "error", ]), 0L)
})

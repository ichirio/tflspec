# The page's heading (the "Parameter: ..." line of shift, lab_shift,
# param_change, pk_conc) is the last title line, or where a title row whose
# whole text is {PAGE_HEADING} is (rtfreporter#924): tflspec writes the row
# as a row list rtfreporter reads, and a report that writes no mark is as
# it was (tflspec#674).

hd_skip <- function() {
  skip_if_not_installed("rtfreporter")
  skip_if_not("PAGE_HEADING" %in% gsub("[{}]", "", rtfreporter::rtf_text_tokens()$token),
              "rtfreporter without the {PAGE_HEADING} title row")
}

hd_shell <- function(mark = list(left = "{PAGE_HEADING}")) list(
  `1` = list(center = "Table 14.3.4.2"),
  `2` = list(center = "Shift Table of Laboratory Values"),
  `3` = mark,
  `4` = list(center = "(Safety Analysis Set)"))

test_that("the mark's row is written as the row list rtfreporter reads, its alignment kept", {
  code <- function(mark, ...) {
    o <- spec_output("table", "T-1",
                    page = list(titles = hd_shell(mark)))
    paste(tfl_report_code(o), collapse = "\n")
  }
  expect_match(code(list(left = "{PAGE_HEADING}")),
               'list(text = "{PAGE_HEADING}", align = "left")', fixed = TRUE)
  expect_match(code(list(center = "{PAGE_HEADING}")),
               'list(text = "{PAGE_HEADING}", align = "center")', fixed = TRUE)
  expect_match(code(list(right = "{PAGE_HEADING}")),
               'list(text = "{PAGE_HEADING}", align = "right")', fixed = TRUE)
  # the other rows are as they were
  expect_match(code(list(left = "{PAGE_HEADING}")),
               'c(c = "(Safety Analysis Set)")', fixed = TRUE)
  # a row of its own height: the same list, the height in it
  o <- spec_output("table", "T-1", page = list(titles = hd_shell(
    list(left = "{PAGE_HEADING}", row_height_twips = 600L))))
  expect_match(paste(tfl_report_code(o), collapse = "\n"),
               'list(text = "{PAGE_HEADING}", align = "left", row_height_twips = 600)',
               fixed = TRUE)
  # a title without the mark: the code it was
  o <- spec_output("table", "T-1", page = list(titles = hd_shell(
    list(center = "Parameter: x"))))
  expect_match(paste(tfl_report_code(o), collapse = "\n"),
               'c(c = "Parameter: x")', fixed = TRUE)
  # the mark among other text is not rewritten: rtfreporter says it
  expect_match(code(list(left = "{PAGE_HEADING}", right = "x")),
               'c(l = "{PAGE_HEADING}", r = "x")', fixed = TRUE)
})

test_that("tfl_report(): the heading at the mark's row; last without it; no heading, no row", {
  hd_skip()
  named <- list(`Heading Alpha` = data.frame(Item = "a1", Val = "1"),
                `Heading Beta` = data.frame(Item = "b1", Val = "2"))
  titles <- function(mark) if (is.null(mark)) {
    data.frame(output_id = NA_character_, line = c("1", "2", "3"), left = NA_character_,
               center = c("Table 1", "Shift Table", "(Set)"), right = NA_character_)
  } else {
    data.frame(output_id = NA_character_, line = c("1", "2", "3", "4"),
               left = c(NA, NA, mark, NA), center = c("Table 1", "Shift Table", NA, "(Set)"),
               right = NA_character_)
  }
  texts <- function(doc, i) vapply(doc$contents[[i]]$title, function(r)
    if (is.list(r)) r$text else unname(r[[1L]]), "")
  build <- function(mark, content) {
    sp <- tfl_table_spec(study = c(output_path = "out"),
                         report = data.frame(output_id = NA, auto_title = TRUE),
                         titles = titles(mark))
    tfl_report(sp, content = content)
  }
  doc <- build("{PAGE_HEADING}", named)
  expect_identical(texts(doc, 1L), c("Table 1", "Shift Table", "Heading Alpha", "(Set)"))
  expect_identical(texts(doc, 2L), c("Table 1", "Shift Table", "Heading Beta", "(Set)"))
  expect_identical(doc$contents[[1L]]$title[[3L]]$align, "left")
  expect_true(isTRUE(doc$contents[[1L]]$title[[3L]]$heading))
  # no mark: the heading is the last line, as it was
  doc0 <- build(NULL, named)
  expect_identical(texts(doc0, 1L), c("Table 1", "Shift Table", "(Set)", "Heading Alpha"))
  # a table with no heading: the mark's row is dropped, never printed
  one <- build("{PAGE_HEADING}", list(data.frame(Item = "a1", Val = "1")))
  expect_identical(texts(one, 1L), c("Table 1", "Shift Table", "(Set)"))
})

# ---- the four templates, built to their RTF in a fictional study -----------

hd_study <- function(root) {
  d <- file.path(root, "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adlb", "advs")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)),
                     file.path(d, "adam", paste0(x, ".xpt")))
  }
  haven::write_xpt(tflspec:::.ai_chr(pk_adpc(tflspec::adsl)), file.path(d, "adam", "adpc.xpt"))
  .test_study_init(d, adam = "adam", study_id = "HD-1")
  copy_series_templates(d, series = "tflspec_v1")
  d
}

hd_args <- list(
  shift = list(population = "SAF", data_id = "adlb_shift", by_levels = c("Drug X", "Control")),
  lab_shift = list(population = "SAF", visit = "CYCLE 2 DAY 1", params = c("ALT", "AST")),
  param_change = list(population = "SAF", data = "ADLB", by = "TRT01A", params = c("ALT", "AST"),
                      where = NULL),
  pk_conc = list(population = "SAF", blq = "BLQFL == \"Y\""),
  demog = list(by = "TRT01A", continuous = "AGE", categorical = c("AGEGR1", "SEX")))

hd_write <- function(d, id, tpl, titles = NULL, args = list()) {
  tfl_write_output(tfl_set_report_set(tfl_output(id, "table", label = id,
                              template = c(list(name = tpl), utils::modifyList(hd_args[[tpl]], args)),
                              page = if (!is.null(titles)) list(titles = titles) else list()), "SAF"),
                   file.path(d, "spec", "outputs", paste0(id, ".yml")))
}

# the title rows of the first page: text and alignment, in the RTF's order
hd_page1 <- function(d, id) {
  f <- suppressWarnings(suppressMessages(tfl_run_output(id, dir = d)))
  x <- readLines(f, warn = FALSE)
  rx <- "^\\\\pard\\\\q([lcr])\\\\li0\\\\ri0 \\\\b (.*)\\\\b0 \\\\par$"
  x <- x[grepl(rx, x)]
  data.frame(text = sub(rx, "\\2", x), align = sub(rx, "\\1", x), stringsAsFactors = FALSE)
}
hd_shell_texts <- c("Table 14.3.4.2", "Shift Table of Laboratory Values", "(Safety Analysis Set)")

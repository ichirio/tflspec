# Saving a study (YAML -> sheets -> YAML, what tflplanner does) keeps a text
# that looks like a number or a logical as the text it is (#1459, SR1363):
# '1.10', '007', 'TRUE' in a token, a footnote, a label or a code list label
# come back as written; a number or a logical column (a width, a digit count,
# overall) stays a number or a logical.

st_texts <- c("1.10", "007", "0123", "1e5", "TRUE", "NA", "12345678901234567890", " x ", "=1+1",
              "true", "no", "null", "~", "0x10", "2026-12-22", "12:30", " lead", "trail ", "-",
              "a # b", "a: b", "１２３", "FALSE", "1.0", "-5", ".5")

test_that("a cell of a text column stays text, of a number or logical column the number or logical (#1459)", {
  cell <- function(v, col) tflspec:::.conv_cell(v, col, character(), character(), function(...) NULL, "R", "s", 1L)
  for (v in c("1.10", "007", "TRUE", "FALSE", "12345678901234567890", "1e5", "-5", ".5")) {
    for (col in c("value", "left", "center", "right", "label", "id", "text")) {
      expect_identical(cell(v, col), v, label = paste(col, v))
    }
  }
  expect_identical(cell("20", "width"), 20L)
  expect_identical(cell("0.5", "width"), 0.5)
  expect_identical(cell("TRUE", "overall"), TRUE)
  expect_identical(cell("FALSE", "optional"), FALSE)
  expect_identical(cell("26", "pages_max_rows"), 26L)
  expect_identical(cell("16", "row_height_twips"), 16L)
})

st_report <- function(d) {
  # a copy of the study's first report with every text in its slots
  f <- list.files(file.path(d, "spec", "outputs"), "[.]yml$", full.names = TRUE)[1L]
  o <- tfl_read_output(f)
  o$id <- "X-txt"
  o$label <- "1.10"
  o$tokens <- stats::setNames(as.list(st_texts), sprintf("TOK%02d", seq_along(st_texts)))
  o$page$footnotes <- stats::setNames(lapply(st_texts, function(v) list(left = v)),
                                      as.character(seq_along(st_texts)))
  o$codelists <- list(SEX = list(list(value = "F", label = "TRUE"), list(value = "M", label = "007")))
  tfl_write_output(o, file.path(d, "spec", "outputs", "X-txt.yml"))
  o
}

st_back <- function(d, sh) {
  to <- tempfile("st-back")
  dir.create(to)
  file.copy(list.files(d, full.names = TRUE, all.files = TRUE, no.. = TRUE), to, recursive = TRUE)
  suppressMessages(tfl_yaml_from_sheets(sh, to, overwrite = TRUE))
  to
}

test_that("YAML -> object -> YAML and YAML -> sheets -> YAML keep a text that looks like a number (#1459, SR1363)", {
  skip_if_not_installed("haven")
  root <- withr::local_tempdir()
  d <- ep_study(root)
  o <- st_report(d)
  f <- file.path(d, "spec", "outputs", "X-txt.yml")
  # (object -> YAML -> object)
  g <- tempfile(fileext = ".yml")
  tfl_write_output(tfl_read_output(f), g)
  expect_identical(tfl_read_output(g)$tokens, o$tokens)
  # (the study's own tokens, a text of each kind)
  y <- readLines(file.path(d, "study.yml"), encoding = "UTF-8")
  writeLines(c(y, "tokens:", sprintf("  STK%02d: %s", seq_along(st_texts),
                                      vapply(st_texts, function(v) yaml::as.yaml(v, line.sep = "\n"), "") |>
                                        sub(pattern = "\n$", replacement = "")),
               NULL), file.path(d, "study.yml"))
  s0 <- tfl_read_study_spec(d)
  sh <- suppressMessages(tfl_sheets_from_yaml(d))
  to <- st_back(d, sh)
  after <- tfl_read_output(file.path(to, "spec", "outputs", "X-txt.yml"))
  expect_identical(after$label, "1.10")
  expect_identical(after$tokens, o$tokens)
  expect_identical(unname(vapply(after$page$footnotes, function(l) l$left, "")), st_texts)
  expect_identical(vapply(after$codelists$SEX, function(e) e$label, ""), c("TRUE", "007"))
  s1 <- tfl_read_study_spec(to)
  expect_identical(s1$study$tokens, s0$study$tokens)
  # (saved twice: the same files)
  sh2 <- suppressMessages(tfl_sheets_from_yaml(to))
  to2 <- st_back(to, sh2)
  for (fl in c("study.yml", file.path("spec", "outputs", "X-txt.yml"), file.path("spec", "data.yml"))) {
    expect_identical(readLines(file.path(to2, fl), encoding = "UTF-8"),
                     readLines(file.path(to, fl), encoding = "UTF-8"), label = fl)
  }
})

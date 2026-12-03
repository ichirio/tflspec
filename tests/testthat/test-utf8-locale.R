# Text files as UTF-8 whatever the session's locale (#1054): outside a UTF-8
# locale (a plain Linux container's C locale) yaml::read_yaml() read
# inst/spec/schema.yml cut short at its Japanese text, and tfl_ai_run()
# stopped on 7 of 8 reports

# the session in the C locale until the test ends (skipped where R cannot set it)
u8_c_locale <- function(env = parent.frame()) {
  old <- Sys.getlocale("LC_CTYPE")
  ok <- suppressWarnings(Sys.setlocale("LC_CTYPE", "C"))
  if (!nzchar(ok)) skip("the C locale cannot be set")
  withr::defer(suppressWarnings(Sys.setlocale("LC_CTYPE", old)), envir = env)
  # (the schema read again in it, and again after it)
  withr::defer(assign("all", NULL, envir = tflspec:::.schema_cache), envir = env)
  assign("all", NULL, envir = tflspec:::.schema_cache)
}

test_that("in the C locale: the package's YAML and CSV, and a study's, read and write as UTF-8 (#1054)", {
  sch <- system.file("spec", "schema.yml", package = "tflspec")
  jp <- "\u89e3\u6790\u5bfe\u8c61\u96c6\u56e3"
  want <- tflspec:::.yaml_read(sch)
  # (the schema has text that is not ASCII: the case)
  expect_true(any(grepl("[^ -~]", unlist(want), perl = TRUE)))
  d <- withr::local_tempdir()
  u8_c_locale()
  expect_identical(tflspec:::.yaml_read(sch), want)
  expect_true(length(tfl_schema()) > 0L)
  # a study's YAML: written and read back as the same UTF-8 bytes
  f <- file.path(d, "a.yml")
  tflspec:::.yaml_write(list(label = jp), f)
  expect_identical(readBin(f, "raw", file.size(f))[seq_len(7L)], charToRaw("label: "))
  expect_identical(tflspec:::.yaml_read(f)$label, jp)
  o <- spec_output("table", "T-1", label = jp)
  tfl_write_output(o, file.path(d, "T-1.yml"))
  expect_identical(tfl_read_output(file.path(d, "T-1.yml"))$label, jp)
  # a CSV with a byte-order mark (as Excel writes one): its first column's
  # name without it, its text as written
  f <- file.path(d, "a.csv")
  writeLines(enc2utf8(c("\ufeffoutput_id,label", paste0("T-1,", jp))), f, useBytes = TRUE)
  x <- tflspec:::.csv_read(f, colClasses = "character")
  expect_identical(names(x), c("output_id", "label"))
  expect_identical(x$label, jp)
  expect_error(tflspec:::.csv_read(file.path(d, "a.yml.none")))
  # a CSV written as UTF-8: the text as it is, a quote doubled, NA as asked
  w <- data.frame(id = c("T-1", "T-2"), label = c(jp, 'say "hi"'), n = c(1.5, NA),
                  ok = c(TRUE, FALSE), stringsAsFactors = FALSE)
  f <- file.path(d, "w.csv")
  tflspec:::.csv_write(w, f, na = "")
  b <- readBin(f, "raw", file.size(f))
  expect_true(length(grepRaw(charToRaw(enc2utf8(jp)), b, fixed = TRUE)) > 0L)
  expect_false(length(grepRaw("<U+", b, fixed = TRUE)) > 0L)
  r <- tflspec:::.csv_read(f, colClasses = "character", na.strings = character())
  expect_identical(r$label, w$label)
  expect_identical(r$n, c("1.5", ""))
  expect_identical(r$ok, c("TRUE", "FALSE"))
})

test_that("in the C locale: tfl_ai_run() builds the reports (#1054)", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("rtfreporter")
  root <- withr::local_tempdir()
  ad <- file.path(root, "adam")
  dir.create(ad)
  for (x in c("adsl", "adae", "adrs", "adlb", "adtte")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)), file.path(ad, paste0(x, ".xpt")))
  }
  d <- file.path(root, "study")
  u8_c_locale()
  book <- system.file("ai", "example", "onco_toc_shell.xlsx", package = "tflspec")
  copy_series_templates(d, series = "tflspec_v1")
  tfl_ai_prepare(unit = "toc", d, book, adam = ad, quiet = TRUE, size = 3L)
  ai_drafts_from_fixtures(d)
  res <- suppressMessages(tfl_ai_run(d))
  expect_identical(nrow(res$reports), 5L)
  expect_true(all(file.exists(file.path(d, res$reports$rtf))))
})

test_that("R/ reads and writes its text files through the UTF-8 helpers (R/utf8_io.R)", {
  src <- test_path("..", "..", "R")
  skip_if_not(dir.exists(src), "the package's source is not here")
  hits <- character()
  for (f in setdiff(list.files(src, "[.]R$", full.names = TRUE), file.path(src, "utf8_io.R"))) {
    x <- readLines(f, warn = FALSE, encoding = "UTF-8")
    code <- !grepl("^\\s*#", x)
    # (a program tflspec writes reads in its own session: inside a string)
    bad <- code & grepl("yaml::read_yaml\\(|yaml::write_yaml\\(|utils::read\\.csv\\(|utils::write\\.csv\\(|fileEncoding", x) &
      !grepl("\"[^\"]*(utils::read\\.csv|utils::write\\.csv)\\(", x)
    if (any(bad)) hits <- c(hits, paste0(basename(f), ":", which(bad)))
  }
  expect_identical(hits, character())
})

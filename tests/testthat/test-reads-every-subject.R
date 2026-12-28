# SR1556 (1-10-3-1-1): a records row that reads every subject, beside a set not named adsl_sub.
# Fictional data only.

asd_study <- function(rows, env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(d, "adam"))
  adam <- tfl_example_adam()
  for (x in c("ADSL", "ADTTE")) haven::write_xpt(.ai_chr(adam[[x]]), file.path(d, "adam", paste0(tolower(x), ".xpt")))
  invisible(.test_study_init(d, adam = "adam", study_id = "DOOR"))
  copy_series_templates(d, series = "tflspec_v1")
  dir.create(file.path(d, "spec", "outputs"), showWarnings = FALSE, recursive = TRUE)
  writeLines(c("id: F-1", "kind: figure", "label: Time to event",
               "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_figure]}", "data:", rows,
               "content: !r |-", "  content <- ggplot2::ggplot(adtte_sub, ggplot2::aes(AVAL))"),
             file.path(d, "spec", "outputs", "F-1.yml"))
  d
}

res_study <- function(rows, kind = "figure", env = parent.frame()) {
  d <- asd_study(rows, env)
  f <- file.path(d, "spec", "outputs", "F-1.yml")
  if (kind != "figure") {
    x <- sub("style_figure", "style_table", sub("kind: figure", paste0("kind: ", kind), readLines(f)))
    writeLines(x, f)
  }
  d
}
res_hits <- function(d) {
  r <- tfl_check_spec(d, adam = FALSE)
  r[grepl("reads every subject", r$message, fixed = TRUE), , drop = FALSE]
}

test_that("SR1556 a set on adsl_saf and a records row without subjects_in: a warning, figure and table alike", {
  skip_on_cran()
  skip_if_not_installed("haven")
  rows <- c("  - {id: adsl_saf, from: ADSL, population: SAF}", "  - {id: adtte_sub, from: ADTTE}")
  for (kind in c("figure", "table")) {
    h <- res_hits(res_study(rows, kind))
    expect_identical(h$level, "warning", info = kind)
    expect_identical(h$item, "data$adtte_sub", info = kind)
    expect_match(h$message, "`adsl_saf`", fixed = TRUE)
    expect_match(h$message, "`subjects_in: adsl_saf`", fixed = TRUE)
    expect_match(h$message, "`subjects_in: none`", fixed = TRUE)
  }
})

test_that("SR1556 a listing takes data rows too: the same warning by the row", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- res_study(c("  - {id: adsl_saf, from: ADSL, population: SAF}", "  - {id: adtte_sub, from: ADTTE}"))
  writeLines(c("id: F-1", "kind: listing", "label: Records",
               "template: {name: [tflspec_v1/page_standard]}", "data:",
               "  - {id: adsl_saf, from: ADSL, population: SAF}", "  - {id: adtte_sub, from: ADTTE}"),
             file.path(d, "spec", "outputs", "F-1.yml"))
  h <- res_hits(d)
  expect_identical(h$level, "warning")
  expect_identical(h$item, "data$adtte_sub")
  expect_match(h$message, "`subjects_in: adsl_saf`", fixed = TRUE)
})

test_that("SR1556 no warning when the row names its subjects, or the set is adsl_sub", {
  skip_on_cran()
  skip_if_not_installed("haven")
  for (v in c("adsl_saf", "none")) {
    d <- res_study(c("  - {id: adsl_saf, from: ADSL, population: SAF}", sprintf("  - {id: adtte_sub, from: ADTTE, subjects_in: %s}", v)))
    expect_identical(nrow(res_hits(d)), 0L)
  }
  d <- res_study(c("  - {id: adsl_sub, from: ADSL, population: SAF}", "  - {id: adtte_sub, from: ADTTE}"))
  expect_identical(nrow(res_hits(d)), 0L)
})

test_that("SR1556 goes by the row: a template's own rows are left out", {
  row <- function(id, from, ...) list(id = id, from = from, ...)
  o <- list(kind = "figure", data = list(row("adtte_x", "ADTTE")))
  ro <- list(kind = "figure", data = list(row("adsl_saf", "ADSL", population = "SAF"), row("adae_t", "ADAE"), row("adtte_x", "ADTTE")))
  expect_identical(.check_reads_all_rows(o, "F-1", ro)$item, "data$adtte_x")
})

test_that("a row made from another data row written below it is no row that reads every subject", {
  skip_on_cran()
  skip_if_not_installed("haven")
  h <- res_hits(res_study(c("  - {id: adsl_saf, from: ADSL, population: SAF}",
                            "  - {id: adtte_two, from: adtte_sub}",
                            "  - {id: adtte_sub, from: ADTTE, subjects_in: adsl_saf}")))
  expect_identical(nrow(h), 0L)
})

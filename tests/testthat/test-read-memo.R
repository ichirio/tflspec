# What a report's reading remembers (R/spec_keys.R, R/tpl_report_fold.R,
# R/ard_catalog.R): the same reports, problems and errors as read with
# nothing remembered, and a definition changed on disk read again.

read_memo_study <- function(env = parent.frame()) {
  d <- withr::local_tempdir("readmemo", .local_envir = env)
  file.copy(list.files(system.file("extdata", "spec-yaml", package = "tflspec"), full.names = TRUE),
            d, recursive = TRUE)
  copy_series_templates(d, series = "tflspec_v1")
  d
}

read_memo_forget <- function() {
  for (e in list(tflspec:::.spec_keys_memo, tflspec:::.tpl_style_name_memo,
                 tflspec:::.ard_methods_memo)) {
    rm(list = ls(e, all.names = TRUE), envir = e)
  }
}

read_memo_all <- function(d) {
  f <- sort(list.files(file.path(d, "outputs"), "[.]yml$", full.names = TRUE))
  lapply(stats::setNames(f, basename(f)), function(x) {
    tflspec:::.spec_keys_collect(tryCatch(tfl_read_output(x), error = conditionMessage))
  })
}

test_that("reports read with the memos give what they give read with none", {
  d <- read_memo_study()
  one <- file.path(d, "outputs", "T-14-1-1.yml")
  # (copies of the sample's report: two with key problems, one that does not
  # read, one as it is)
  f <- file.path(d, "outputs", paste0("T-9-", 1:3, ".yml"))
  for (x in f) file.copy(one, x)
  cat("lable: A typo\nmemo_x: 1\nai:\n  foo: 1\n", file = f[1L], append = TRUE)
  cat("plots: 3\n", file = f[2L], append = TRUE)
  cat("label: [\n", file = f[3L], append = TRUE)
  read_memo_forget()
  cold <- read_memo_all(d)
  warm <- read_memo_all(d)
  expect_identical(warm, cold)
  p <- cold[[basename(f[1L])]]$problems
  expect_setequal(p$key, c("lable", "memo_x", "ai: foo"))
  expect_identical(p$kind[p$key == "lable"], "typo")
  expect_true("old_form" %in% cold[[basename(f[2L])]]$problems$kind)
  expect_type(cold[[basename(f[3L])]]$value, "character")
  expect_s3_class(cold[["T-14-1-1.yml"]]$value, "tfl_output")
  expect_identical(nrow(cold[["T-14-1-1.yml"]]$problems), 0L)
  # (a report without a problem: the one empty frame, its columns as before)
  none <- tflspec:::.spec_keys_rows()
  expect_identical(names(none), c("file", "key", "kind", "near", "form", "text", "more", "takes"))
  expect_identical(nrow(none), 0L)
})

test_that("a style name is asked again once its definition is changed on disk", {
  d <- read_memo_study()
  read_memo_forget()
  nm <- "tflspec_v1/style_table"
  expect_true(tflspec:::.tpl_is_style_name(nm, d))
  expect_true(tflspec:::.tpl_is_style_name(nm, d))
  expect_length(ls(tflspec:::.tpl_style_name_memo), 1L)
  tf <- file.path(tflspec:::.study_series_root(d), "tflspec_v1", "templates", "style_table.yml")
  old <- readLines(tf, warn = FALSE)
  # (a key no style has: no longer a style)
  writeLines(c(old, "params: {}"), tf)
  expect_false(tflspec:::.tpl_is_style_name(nm, d))
  writeLines(c(old, "# back"), tf)
  expect_true(tflspec:::.tpl_is_style_name(nm, d))
  # (a name with no definition: FALSE, not kept)
  expect_false(tflspec:::.tpl_is_style_name("tflspec_v1/no_such", d))
  expect_length(ls(tflspec:::.tpl_style_name_memo), 1L)
})

test_that("tfl_ard_methods() follows the option and the series it is read from", {
  read_memo_forget()
  m <- tfl_ard_methods()
  # (a catalog with no labels: each its method's name)
  small <- m[1:2, setdiff(names(m), "label")]
  withr::with_options(list(tflspec.ard_methods = small), {
    s <- tfl_ard_methods()
    expect_identical(s$method, m$method[1:2])
    expect_identical(s$label, m$method[1:2])
  })
  expect_identical(tfl_ard_methods(), m)
})

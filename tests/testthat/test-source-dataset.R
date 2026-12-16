# The source dataset of a template (SR1285, SR1286): a param of every layout
# template, written in a report and in a report template even at its default.

sd_dir <- function() file.path(tfl_series_dir("tflspec_v1"), "templates")

# a template file's params that pick a study dataset
sd_params <- function(name) {
  d <- tfl_arg_defs(template = paste0("tflspec_v1/", name))
  d[vapply(d$choices, identical, NA, "study_data"), ]
}

sd_read <- function(name) {
  yaml::read_yaml(file.path(sd_dir(), paste0(name, ".yml")), handlers = list(r = as.character))
}

sd_names <- function() {
  f <- sub("[.]yml$", "", list.files(sd_dir(), "[.]yml$"))
  f[!grepl("^(page|style)_", f)]
}

test_that("SR1285 every layout template takes its source dataset as `from`", {
  for (nm in sd_names()) {
    d <- sd_params(nm)
    expect_identical(d$name, "from", info = nm)
    # and a data row reads it
    y <- sd_read(nm)
    if (is.list(y$data)) {
      expect_true("{from}" %in% unlist(lapply(y$data, `[[`, "from")), info = nm)
    }
  }
  dflt <- function(nm) sd_params(nm)$default[[1L]]
  expect_identical(dflt("t_summary"), "ADSL")
  for (nm in c("f_km", "f_km_fn", "f_forest_hr")) expect_identical(dflt(nm), "ADTTE", info = nm)
})

test_that("SR1285 `from` is the dataset the report's data row reads", {
  rows <- function(args) {
    r <- tfl_template_resolve(list(id = "T-1", kind = "table", template = c(
      list(name = "tflspec_v1/t_summary", population = "SAF", by = "TRT01A", continuous = "AGE"), args)))
    r$ard$analysis_data[[1L]]$from
  }
  expect_identical(rows(list()), "ADSL")
  expect_identical(rows(list(from = "ADSLX")), "ADSLX")
})

test_that("SR1286 tfl_output() writes the source dataset, its default too", {
  made <- function(args, ...) {
    tfl_output("T-1", "table", template = c(list(name = "tflspec_v1/t_summary"), args), ...)
  }
  o <- made(list(population = "SAF", by = "TRT01A"))
  expect_identical(o$template$args, list(from = "ADSL", population = "SAF", by = "TRT01A"))
  # a value given stays, in its place
  o2 <- made(list(by = "TRT01A", from = "ADSLX"))
  expect_identical(o2$template$args, list(by = "TRT01A", from = "ADSLX"))
  # the file says it, and a file without it is read as it is
  f <- withr::local_tempfile(fileext = ".yml")
  tfl_write_output(o, f)
  expect_true("  from: ADSL" %in% readLines(f))
  writeLines(setdiff(readLines(f), "  from: ADSL"), f)
  expect_null(tfl_read_output(f)$template$args$from)
  # a template whose dataset has no default, and a style, get none
  expect_null(tfl_output("T-2", "table", template = list(name = "tflspec_v1/t_by_visit"))$template$args)
  expect_null(tfl_output("T-3", "table", template = list(
    name = c("tflspec_v1/page_standard", "tflspec_v1/style_table")))$template$args)
})

test_that("SR1286 the default is the study's copy of the template's", {
  st <- withr::local_tempdir("sd")
  writeLines(c("spec_version: 3", "study_id: STUDY-SD"), file.path(st, "study.yml"))
  copy_series_templates(st, series = "tflspec_v1")
  f <- list.files(st, "^t_summary[.]yml$", recursive = TRUE, full.names = TRUE)
  x <- readLines(f, encoding = "UTF-8")
  at <- which(x == "    default: ADSL")
  expect_length(at, 1L)
  x[at] <- "    default: ADSLX"
  writeLines(x, f, useBytes = TRUE)
  o <- tfl_output("T-1", "table", study = st,
                  template = list(name = "tflspec_v1/t_summary", by = "TRT01A"))
  expect_identical(o$template$args$from, "ADSLX")
})

test_that("SR1286 a report template writes the source dataset in its definition", {
  for (nm in sd_names()) {
    y <- sd_read(nm)
    up <- y$extends
    if (length(up) != 1L || grepl("^(page|style)_", up)) next
    expect_identical(y$params$from$default, sd_params(up)$default[[1L]], info = nm)
  }
})

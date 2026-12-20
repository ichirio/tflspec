est_df <- data.frame(label = c("Overall", "Male", "Female"), est = c(0.8, 0.7, 0.9),
                     lcl = c(0.6, 0.5, 0.6), ucl = c(1.1, 1.0, 1.3), n = c(38, 20, 18))

test_that("the catalogue classifies every type and marks the defaults", {
  cat <- tfl_fig_catalog()
  expect_true(all(c("category", "type", "style", "default", "status", "fun", "subtypes") %in% names(cat)))
  expect_false(anyDuplicated(paste(cat$type, cat$style)) > 0)
  impl <- tfl_fig_catalog("implemented")
  expect_gte(length(unique(impl$type)), 15)
  # exactly one default style per type
  expect_true(all(tapply(cat$default, cat$type, sum) == 1))
  for (f in unique(stats::na.omit(impl$fun))) expect_true(exists(f, mode = "function"), info = f)
  expect_true(all(is.na(tfl_fig_catalog("planned")$fun)))
  expect_identical(tfl_fig_types()$type, impl$type[!is.na(impl$fun)])
})

test_that("every style of the template types generates runnable code", {
  # every figure type drawn with ggplot2: about 20 s on CRAN's machines; CI
  # runs it on every configuration
  skip_on_cran()
  skip_if_not_installed("patchwork")
  adam <- tfl_example_adam()
  impl <- tfl_fig_catalog("implemented")
  impl <- impl[!is.na(impl$fun) & !impl$type %in% c("km", "waterfall", "swimmer", "sankey", "sunburst"), ]
  for (i in seq_len(nrow(impl))) {
    fun <- get(impl$fun[i])
    for (use_adam in list(adam, NULL)) {
      code <- fun(use_adam, style = impl$style[i])
      expect_s3_class(code, "tfl_code")
      expect_false(grepl("tflspec::", code, fixed = TRUE))
      expect_no_warning(expect_no_error(run_code(code, list(est_df = est_df)),
                                        message = paste(impl$type[i], impl$style[i])))
    }
  }
})

test_that("the onco example study is shipped, and runs: specs -> programs -> outputs", {
  d <- system.file("examples", "onco", package = "tflspec")
  expect_true(all(file.exists(file.path(d, c("README.md", "prepare_data.R", "make_specs.R", "run_all.R",
                                             file.path("spec", c("ard_spec.xlsx", "tables.xlsx",
                                                                 "report.xlsx")))))))
  skip_on_cran()
  for (p in c("cards", "cardx", "rtfreporter", "dplyr", "ggplot2", "ggsurvfit", "patchwork", "survival")) {
    skip_if_not_installed(p)
  }
  w <- withr::local_tempdir()
  file.copy(d, w, recursive = TRUE)
  withr::local_dir(file.path(w, "onco"))
  withr::local_options(tflspec.data_expr = NULL, tflspec.fig_path = NULL)
  suppressMessages(suppressWarnings(utils::capture.output(source("run_all.R", local = new.env()))))
  out <- paste0("T-14-", c("1-1", "2-1", "3-1", "3-2"), ".rtf")
  expect_true(all(file.exists(file.path("output", out))), label = paste(out, collapse = ", "))
  rtf <- paste(readLines(file.path("output", "T-14-2-1.rtf"), warn = FALSE), collapse = "\n")
  expect_match(rtf, "Objective response rate (CR + PR)", fixed = TRUE)
  expect_match(rtf, "Drug X", fixed = TRUE)
  rtf <- paste(readLines(file.path("output", "T-14-3-2.rtf"), warn = FALSE), collapse = "
")
  expect_match(rtf, "Any TEAE leading to death", fixed = TRUE)
})

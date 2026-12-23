est_df <- data.frame(label = c("Overall", "Male", "Female"), est = c(0.8, 0.7, 0.9),
                     lcl = c(0.6, 0.5, 0.6), ucl = c(1.1, 1.0, 1.3), n = c(38, 20, 18))

test_that("the catalogue classifies every type and marks the defaults", {
  cat <- tfl_fig_catalog()
  expect_true(all(c("category", "type", "style", "default", "status", "subtypes") %in% names(cat)))
  expect_false(anyDuplicated(paste(cat$type, cat$style)) > 0)
  impl <- tfl_fig_catalog("implemented")
  expect_gte(length(unique(impl$type)), 10)
  # exactly one default style per type
  expect_true(all(tapply(cat$default, cat$type, sum) == 1))
  expect_identical(tfl_fig_types()$type, impl$type)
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


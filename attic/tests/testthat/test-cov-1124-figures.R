# Moved out of tests/testthat/test-cov-1124-figures.R (attic).

# ---- forest_hr's body (R/tpl_fig.R, #988) ------------------------------------------

test_that("forest_hr's subgroup headings are the code lists' variable labels", {
  a <- list(data = "ADTTE", population = "SAF", param = "PFS", group = "TRT01A", subgroups = "SEX",
            time = "AVAL", censor = "CNSR")
  ctx <- list(codelists = list(variable = list(list(value = "SEX", label = "Sex at birth"))))
  b <- .tpl_forest_body(a, ctx)
  expect_identical(b$ard$analysis_data[[1L]]$id, "adtte_saf_pfs")
  expect_true(any(grepl("Sex at birth", deparse(b), fixed = TRUE)))
  # the report's own heading wins over the code list's
  a$subgroup_labels <- list(SEX = "Sex")
  b2 <- .tpl_forest_body(a, ctx)
  expect_false(any(grepl("Sex at birth", deparse(b2), fixed = TRUE)))
})

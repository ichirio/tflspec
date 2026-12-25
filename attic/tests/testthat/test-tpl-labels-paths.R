# Moved out of tests/testthat/test-tpl-labels-paths.R (attic).

test_that("each template's labels: the same plan_labels() item and line on both paths", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tlp_study(withr::local_tempdir())
  for (nm in names(tlp_cases)) {
    cs <- tlp_cases[[nm]]
    x <- tlp_both(d, paste0("T-", gsub("[^A-Za-z0-9]", "-", nm)), cs$tpl)
    la <- tlp_labels(x$a)
    expect_length(la, 1L)
    expect_identical(la, tlp_labels(x$b), info = nm)
    ca <- tlp_block(suppressMessages(tfl_content_code(x$a, template = "items")))
    cb <- tlp_block(suppressMessages(tfl_content_code(x$b)))
    expect_true(length(ca) > 0L, info = nm)
    expect_identical(ca, cb, info = nm)
    expect_true(cs$line %in% ca, info = paste(nm, paste(ca, collapse = " ")))
    # a variable's heading is never a flat entry of its own
    expect_false(any(grepl("^plan_labels\\(AGE = ", ca)), info = nm)
    unlink(x$file)
  }
})

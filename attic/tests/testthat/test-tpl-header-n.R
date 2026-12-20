# Moved out of tests/testthat/test-tpl-header-n.R (attic).

test_that("stack templates: header_n is a parameter with its choices", {
  ch <- function(nm) tfl_tpl_args(nm)$doc[tfl_tpl_args(nm)$param == "header_n"]
  for (nm in c("hierarchical", "ae_pt_freq",
               "ae_max_grade", "lab_abnormal", "orr", "ae_overview")) {
    expect_true("header_n" %in% tfl_tpl_args(nm)$param, info = nm)
    expect_match(ch(nm), "none", info = nm)
  }
})

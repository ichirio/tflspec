# Moved out of tests/testthat/test-cov-older-sankey.R (attic).

# ---- tfl_plot_sankey(): the argument checks --------------------------------

test_that("tfl_plot_sankey(): nodes that are no rows, or links that are not a data frame, are refused", {
  expect_error(tfl_plot_sankey(cov_sk_nodes()[0L, ], cov_sk_links()), "`nodes` must be a non-empty data.frame")
  expect_error(tfl_plot_sankey(list(id = "A"), cov_sk_links()), "`nodes` must be a non-empty data.frame")
  expect_error(tfl_plot_sankey(cov_sk_nodes(), NULL), "`links` must be a data.frame")
})

test_that("tfl_plot_sankey(): a node or link column not there is named", {
  expect_error(tfl_plot_sankey(cov_sk_nodes(), cov_sk_links(), node_stage = "STAGE"),
               "Missing node columns: STAGE")
  expect_error(tfl_plot_sankey(cov_sk_nodes(), cov_sk_links(), link_value = "n"),
               "Missing link columns: n")
})

test_that("tfl_plot_sankey(): the label, value, treatment and line columns must be in nodes", {
  expect_error(cov_sk_plot(node_label = "lbl"), "`node_label` column not found")
  expect_error(cov_sk_plot(node_value = "N"), "`node_value` column not found")
  expect_error(cov_sk_plot(node_treatment = "TRT"), "`node_treatment` column not found")
  expect_error(cov_sk_plot(node_line = "LINE"), "`node_line` column not found")
})

test_that("tfl_plot_sankey(): sizes that are not positive numbers are refused", {
  expect_error(cov_sk_plot(adaptive_max_multiplier = 0), "`adaptive_max_multiplier` must be a positive number")
  expect_error(cov_sk_plot(adaptive_max_multiplier = "3"), "`adaptive_max_multiplier` must be a positive number")
  expect_error(cov_sk_plot(node_width = 0), "`node_width` must be > 0")
  expect_error(cov_sk_plot(node_gap = -1), "`node_gap` must be NULL")
  expect_error(cov_sk_plot(node_gap = c(0.1, 0.2)), "`node_gap` must be NULL")
  expect_error(cov_sk_plot(node_gap = NA_real_), "`node_gap` must be NULL")
  expect_error(cov_sk_plot(label_gap_scale = NA_real_), "`label_gap_scale` must be a single number >= 0")
  expect_error(cov_sk_plot(bezier_n = 4), "`bezier_n` must be >= 8")
})

test_that("nodes with no size and no links: the automatic gap and the scale fall back to 1", {
  nodes <- data.frame(id = c("A", "B"), stage = c("L1", "L2"), stringsAsFactors = FALSE)
  links <- data.frame(source = "A", target = "B", value = 0)
  p <- tfl_plot_sankey(nodes, links, node_min_size = 0)
  expect_s3_class(p, "ggplot")
  r <- ggplot2::layer_data(p, length(p$layers) - 1L)
  expect_identical(nrow(r), 2L)
  expect_false(anyNA(r$ymin))
})

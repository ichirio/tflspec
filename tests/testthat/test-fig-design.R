test_that("the pieces are described, the catalog's layers with them", {
  p <- tfl_fig_parts()
  expect_setequal(unique(p$section), c("data", "plot", "layers"))
  expect_true(all(c("read", "join", "survfit", "summary", "km_curve", "risk_table",
                    "line", "errorbar", "ribbon", "boxplot", "text_repel") %in% p$piece))
  expect_equal(p$kind[p$piece == "hline" & p$field == "yintercept"], "values")
  expect_true("data" %in% p$field[p$piece == "line"])
  expect_false("data" %in% p$field[p$piece == "hline"])
})

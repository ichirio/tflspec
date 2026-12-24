test_that("figure digits: .fig_digit_pad() lines the decimal points up in a monospaced column and leaves other shapes", {
  x <- tflspec:::.fig_digit_pad(c("0.60 (0.41, 0.88)", "12.30 (5.10, 120.50)", "NE", ""))
  # the points of the estimate and of both limits stand in the same place in each cell
  pos <- function(s, k) vapply(gregexpr(".", s, fixed = TRUE), function(m) m[[k]], 0L)
  expect_length(unique(pos(x[1:2], 1L)), 1L)
  expect_length(unique(pos(x[1:2], 2L)), 1L)
  expect_length(unique(pos(x[1:2], 3L)), 1L)
  # the text is the same text: the blanks aside
  expect_identical(gsub(" ", "", x[1:2]), gsub(" ", "", c("0.60 (0.41, 0.88)", "12.30 (5.10, 120.50)")))
  # NE and the empty cell as they were
  expect_identical(x[3:4], c("NE", ""))
  # a negative value, "<0.01" and n/N
  expect_length(unique(nchar(tflspec:::.fig_digit_pad(c("-1.20", "0.35", "10.00")))), 1L)
  y <- tflspec:::.fig_digit_pad(c("<0.01", "0.35", "1.20"))
  expect_identical(y, c("<0.01", " 0.35", " 1.20"))
  expect_identical(tflspec:::.fig_digit_pad(c("6/78", "18/78", "5/100")), c(" 6/ 78", "18/ 78", " 5/100"))
})

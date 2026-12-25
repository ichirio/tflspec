# SR1495: the text columns of a figure take the tables' form: digits, decimal
# point and closing bracket line up in the column, the space of a short value
# before the opening bracket.  The pure parts (monospaced text and pieces)
test_that("SR1495 figure digits: .fig_digit_pad() lines up digits, decimal points and closing brackets, the space before the opening bracket", {
  x <- tflspec:::.fig_digit_pad(c("25.6 (10.6, 41.9)", "24.0 (9.4, 39.8)", "5.8 (-4.6, 19.6)"))
  expect_identical(x, c("25.6 (10.6, 41.9)", "24.0  (9.4, 39.8)", " 5.8 (-4.6, 19.6)"))
  # NE takes the form of the cells it fits; the closing bracket stays in its column
  y <- tflspec:::.fig_digit_pad(c("18.2 (15.2, 19.6)", "NE (21.3, NE)", "8.4 (6.1, 10.0)"))
  expect_identical(y, c("18.2 (15.2, 19.6)", "NE   (21.3, NE)", " 8.4  (6.1, 10.0)"))
  # an NE that a closing bracket follows at once takes no padding: "(11.9, NE)"; the numbers' rows line up
  expect_identical(tflspec:::.fig_digit_pad(c("18.2 (15.2, 19.6)", "NE (NE, NE)", "8.4 (6.1, 10.0)")),
                   c("18.2 (15.2, 19.6)", "NE   (NE  , NE)", " 8.4  (6.1, 10.0)"))
  expect_identical(tflspec:::.fig_digit_pad(c("18.2 (15.2, 19.6)", "18.2 (NE, 19.6)", "8.4 (6.1, 10.0)")),
                   c("18.2 (15.2, 19.6)", "18.2 (NE  , 19.6)", " 8.4  (6.1, 10.0)"))
  # such an NE is no part of the slot's width: the numbers' rows stand as without it
  a <- c("1.0 (2.0, 3.0)", "25.0 (14.5, 9.0)")
  expect_identical(tflspec:::.fig_digit_pad(c(a, "5.0 (4.0, NE)"))[1:2], tflspec:::.fig_digit_pad(a))
  lay <- tflspec:::.fig_digit_layout(c(a, "5.0 (4.0, NE)"), 8, width_of = function(x) max(nchar(x)))
  expect_identical(lay$forms[[1L]]$ww, tflspec:::.fig_digit_layout(a, 8, width_of = function(x) max(nchar(x)))$forms[[1L]]$ww)
  # "NR" and "-" are no number: the cell stays as it is
  expect_identical(tflspec:::.fig_digit_pad(c("18.2 (15.2, 19.6)", "NR", "-")), c("18.2 (15.2, 19.6)", "NR", "-"))
  # "<0.01", a bare number, n/N, a percent sign: the minus sign and "<" belong to their number
  expect_identical(tflspec:::.fig_digit_pad(c("<0.01", "0.35", "1.20")), c("<0.01", " 0.35", " 1.20"))
  expect_identical(tflspec:::.fig_digit_pad(c("6/78", "18/78", "5/100")), c(" 6/ 78", "18/ 78", " 5/100"))
  expect_identical(tflspec:::.fig_digit_pad(c("18.4% (6.0%, 38.0%)", "5.8% (-4.6%, 19.6%)")),
                   c("18.4%  (6.0%, 38.0%)", " 5.8% (-4.6%, 19.6%)"))
  # across forms: the units digits of the first numbers stand in one column
  expect_identical(tflspec:::.fig_digit_pad(c("1.0 (2.0, 3.0)", "100")), c("  1.0 (2.0, 3.0)", "100"))
  # a cell without a number, an empty cell and NA stay as they are
  expect_identical(tflspec:::.fig_digit_pad(c("1.5", "-", "", NA)), c("1.5", "-", "", NA))
})

test_that("SR1495 figure digits: .fig_digit_cells() places the pieces: whole parts right-aligned, the rest left-aligned, the bracket with its number", {
  cells <- c("25.6 (10.6, 41.9)", "24.0 (9.4, 39.8)", "NE (21.3, NE)", "-", "")
  lay <- tflspec:::.fig_digit_layout(cells, 8, width_of = function(x) max(nchar(x)))
  p <- tflspec:::.fig_digit_cells(cells, lay)
  # the bracket is the beginning of the lower limit's whole part
  expect_true(all(c("(10", "(9", "(21") %in% p$label[p$hjust == 1]))
  # the decimal points of a slot stand at the x its whole parts end at
  w <- p[p$hjust == 1, ]
  d <- p[p$hjust == 0 & startsWith(p$label, "."), ]
  expect_true(all(round(d$x, 6) %in% round(w$x, 6)))
  # the first numbers end at one x in every cell
  first <- vapply(1:3, function(i) w$x[w$cell == i][[1L]], 0)
  expect_length(unique(first), 1L)
  # "-" is one piece at x = 0, an empty cell has none
  expect_identical(p$x[p$cell == 4L], 0)
  expect_false(5L %in% p$cell)
})

test_that("SR1495 figure digits: a hyphen directly after a digit is a separator; its number's room goes before the bracket", {
  # the room "1.2" lacks against "12.0" stands before the opening bracket, not between the hyphen and the number
  expect_identical(tflspec:::.fig_digit_pad(c("0.8 [0.50-1.2]", "0.6 [0.05-12.0]")),
                   c("0.8  [0.50-1.2]", "0.6 [0.05-12.0]"))
  # an en dash is the same
  expect_identical(tflspec:::.fig_digit_pad(c("0.8 [0.50\u20131.2]", "0.6 [0.05\u201312.0]")),
                   c("0.8  [0.50\u20131.2]", "0.6 [0.05\u201312.0]"))
  # a negative second limit: the hyphen of the separator and the minus sign each stay with their number
  expect_identical(tflspec:::.fig_digit_pad(c("0.8 [-0.50--0.10]", "0.6 [-0.05--12.00]")),
                   c("0.8  [-0.50--0.10]", "0.6 [-0.05--12.00]"))
  # a minus after a space or a comma is a minus sign: the numbers' rows line up as before
  expect_identical(tflspec:::.fig_digit_pad(c("-0.50 to 0.10", "-12.50 to 10.10", "1.5 to 2.25")),
                   c(" -0.50 to  0.10", "-12.50 to 10.10", "  1.5 to 2.25"))
  expect_identical(tflspec:::.fig_digit_pad(c("0.8 (-0.50, 1.2)", "0.6 (-0.05, 12.0)")),
                   c("0.8 (-0.50,  1.2)", "0.6 (-0.05, 12.0)"))
  # the pieces drawn: the same room before the bracket, the hyphen next to its number
  lay <- tflspec:::.fig_digit_layout(c("0.8 [0.50-1.2]", "0.6 [0.05-12.0]"), width_of = function(x) max(nchar(x)))
  d <- tflspec:::.fig_digit_cells(c("0.8 [0.50-1.2]", "0.6 [0.05-12.0]"), lay)
  one <- d[d$cell == 1L, ]
  two <- d[d$cell == 2L, ]
  expect_identical(one$x[one$label == "-"] - two$x[two$label == "-"], 1)
  expect_identical(one$x[one$label == ".2"], two$x[two$label == ".0"])
  expect_identical(one$x[one$label == "]"], two$x[two$label == "]"])
})

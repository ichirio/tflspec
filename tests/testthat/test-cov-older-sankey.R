# R/sankey.R: the argument checks and the branches no other test reaches --
# a zero-size layout, an empty palette, a named palette by line, link colors
# by target.  Fictional treatment lines only.

cov_sk_nodes <- function() {
  data.frame(id = c("A", "B", "C"), stage = c("L1", "L2", "L2"),
             trt = c("Drug X", "Drug X", "Control"), line = c("1", "2", "2"),
             n = c(15, 10, 5), stringsAsFactors = FALSE)
}

cov_sk_links <- function() {
  data.frame(source = c("A", "A"), target = c("B", "C"), value = c(10, 5),
             arm = c("X", "Y"), stringsAsFactors = FALSE)
}

cov_sk_plot <- function(...) tfl_plot_sankey(cov_sk_nodes(), cov_sk_links(), ...)

# the fills of the node rectangles, in node order (the second last layer)
cov_sk_fills <- function(p) ggplot2::layer_data(p, length(p$layers) - 1L)$fill

# ---- tfl_plot_sankey(): the layout and colours -----------------------------

test_that("link_fill as one colour a link keeps each link's colour; a wrong length takes the default", {
  p <- cov_sk_plot(link_fill = c("#111111", "#222222"))
  poly <- ggplot2::layer_data(p, 1L)
  expect_setequal(unique(poly$fill), c("#111111", "#222222"))
  p2 <- cov_sk_plot(link_fill = c("#111111", "#222222", "#333333"))
  expect_identical(unique(ggplot2::layer_data(p2, 1L)$fill), "#CCCCCC")
})

test_that("an empty treatment palette gives every treatment the one default colour", {
  p <- cov_sk_plot(node_treatment = "trt", treatment_palette = character())
  expect_identical(unique(cov_sk_fills(p)), "#4F6D7A")
})

test_that("by line, the palette starts afresh for each line (rotated)", {
  p <- cov_sk_plot(node_treatment = "trt", node_line = "line", treatment_color_mode = "by_line",
                   treatment_palette = c("#AA0000", "#00AA00", "#0000AA"))
  # line 1 takes the palette as it is, line 2 rotated by one
  expect_identical(cov_sk_fills(p), c("#AA0000", "#00AA00", "#0000AA"))
})

test_that("by line, a palette of one colour is that colour on every line", {
  p <- cov_sk_plot(node_treatment = "trt", node_line = "line", treatment_color_mode = "by_line",
                   treatment_palette = "#AA0000")
  expect_identical(unique(cov_sk_fills(p)), "#AA0000")
})

test_that("by line, a named palette fixes a treatment's colour on every line", {
  p <- cov_sk_plot(node_treatment = "trt", node_line = "line", treatment_color_mode = "by_line",
                   treatment_palette = c(`Drug X` = "#AA0000", Control = "#0000AA"))
  expect_identical(cov_sk_fills(p), c("#AA0000", "#AA0000", "#0000AA"))
})

test_that("adaptive scale with no shared maximum: the plot's own scale", {
  a <- cov_sk_plot(scale_mode = "adaptive")
  b <- cov_sk_plot(scale_mode = "auto")
  expect_identical(ggplot2::layer_data(a, length(a$layers) - 1L)$ymax,
                   ggplot2::layer_data(b, length(b$layers) - 1L)$ymax)
})

test_that("links coloured by their target node", {
  p <- cov_sk_plot(node_fill = c("#111111", "#222222", "#333333"), use_link_color_by_target = TRUE)
  poly <- ggplot2::layer_data(p, 1L)
  expect_setequal(unique(poly$fill), c("#222222", "#333333"))
})

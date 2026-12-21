
test_that("more groups than colours: the colours repeat with a warning, and the check says which share one", {
  e <- new.env(parent = globalenv())
  eval(parse(text = tfl_fig_setup_code()), envir = e)
  expect_warning(pal <- e$tfl_colours("treatment", LETTERS[1:7]),
                 "has 6 colours for 7 groups: they repeat [(]G[)]")
  expect_identical(unname(pal[["G"]]), unname(pal[["A"]]))
  expect_null(e$tfl_shapes(LETTERS[1:3]))
  expect_null(e$tfl_linetypes(LETTERS[1:3]))
  df <- data.frame(x = 1:7, y = 1:7, g = LETTERS[1:7])
  p <- ggplot2::ggplot(df, ggplot2::aes(x, y, colour = g)) + ggplot2::geom_point() +
    ggplot2::scale_colour_manual(values = suppressWarnings(e$tfl_colours("treatment", df$g)))
  r <- suppressWarnings(e$tfl_check(p, quiet = TRUE))
  expect_match(r$problems, "the colour legend has 7 values and 6 colours [(]A, G share one[)]")
})


# f_km's summary table below the curves (SR1496): the values of a column stand
# as a block under its heading with digits and brackets in line; the heading of
# the comparisons is one line when it fits the width, else two; the legend keeps
# 7 points of air above the numbers at risk.  Fictional values.

ksb_rows <- function(ref = "Placebo") {
  list(c("", "N", "Events", "Median (95% CI)", paste0("HR (95% CI)\nvs ", ref), paste0("Log-rank p-value\nvs ", ref)),
       c(ref, "78", "51", "12.7 (10.2, 17.4)", "", ""),
       c("Drug A", "41", "21", "8.2 (5.6, 9.7)", "0.71 (0.43, 1.19)", "0.1901"),
       c("Drug B", "41", "21", "18.2 (11.9, NE)", "0.69 (0.41, 1.15)", "0.0010"))
}

# the grob picked and drawn in a viewport `w` inches wide
ksb_pick <- function(rows, w) {
  grDevices::pdf(NULL, width = 12, height = 6)
  on.exit(grDevices::dev.off())
  grid::pushViewport(grid::viewport(width = grid::unit(w, "in")))
  x <- tflspec:::.kms_frame_below(rows, grid::gpar(fontsize = 3.5 * ggplot2::.pt))
  list(pick = tflspec:::.kms_below_pick(x), kids = grid::childNames(tflspec:::makeContent.tfl_kms_frame(x)))
}

test_that("ST1312 SR1496 the comparisons' heading is one line when the table fits the width, else two", {
  expect_identical(ksb_pick(ksb_rows(), 7.6)$pick$nl[[1L]], 1L)
  # a control group of 25 characters: its name in two headings is too long for 7.6 in
  expect_identical(ksb_pick(ksb_rows("Placebo of twenty-five char"), 7.6)$pick$nl[[1L]], 2L)
  # ... and a narrow figure: two lines also with a short name
  expect_identical(ksb_pick(ksb_rows(), 4)$pick$nl[[1L]], 2L)
})

test_that("ST1313 SR1496 a column of values stands as a block centred under its heading, the digits in line", {
  p <- ksb_pick(ksb_rows(), 9.5)$pick
  j <- 5L
  expect_true(p$num[[j]])
  mid <- p$left[[j]] + p$width[[j]] / 2
  pc <- tflspec:::.fig_digit_cells(p$col[[j]][-1L], p$lay[[j]])
  x <- mid - p$lay[[j]]$width / 2 + pc$x
  # the block is centred in its column (the column's room is the block's, or the heading's)
  expect_lte(max(x[pc$hjust == 0]) , p$left[[j]] + p$width[[j]])
  expect_gte(min(x[pc$hjust == 1]) , p$left[[j]])
  # the decimal points of the two rows' first numbers stand at one x
  pts <- pc[startsWith(pc$label, ".") & pc$x == min(pc$x[startsWith(pc$label, ".")]), ]
  expect_length(unique(round(pts$x, 6)), 1L)
})

test_that("ST1314 SR1496 f_km: the legend keeps 7 points above the numbers at risk with the summary below, 12 otherwise", {
  skip_on_cran()
  one <- function(extra) {
    f <- withr::local_tempfile(fileext = ".yml")
    writeLines(c("id: F-K", "kind: figure", "template:", "  name: tflspec_v1/f_km", "  param: OS",
                 "  by: TRT01A", "  population: SAF", extra), f)
    paste(unlist(tfl_template_resolve(tfl_read_output(f), study = list(settings = list()))$content), collapse = " ")
  }
  expect_match(one("  summary_stats: [n]"), "margin(b = 7)", fixed = TRUE)
  expect_match(one(c("  summary_stats: [n]", "  summary_position: top_right")), "margin(b = 12)", fixed = TRUE)
  expect_match(one(character()), "margin(b = 12)", fixed = TRUE)
})

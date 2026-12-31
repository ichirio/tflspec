# A figure's size on its report's page (tfl_fig_page_size()): a number,
# fit (the page's body) or blank (its own size); the report step places it
# so; a design's plot keeps only its dpi
sz_spec <- function(report = data.frame(output_id = "F-1", type = "figure"),
                    page = data.frame(output_id = NA, paper_size = "letter",
                                      orientation = "landscape"),
                    titles = data.frame(output_id = "F-1", line = c("1", "2"),
                                        center = c("Figure 1", "KM"))) {
  tfl_table_spec(report = report, page = page, titles = titles)
}

test_that("blank: its own size; fit: the page's body; a number: that size", {
  s <- tfl_fig_page_size(sz_spec(), "F-1")
  expect_equal(c(s$width_in, s$height_in), c(6.5, 4.5))
  expect_identical(s$mode, c(width = "native", height = "native"))
  expect_equal(tfl_fig_page_size(sz_spec(), "F-1", native = c(7.3, 4.2))$width_in, 7.3)
  fit <- data.frame(output_id = "F-1", type = "figure", figure_width_in = "fit",
                    figure_height_in = "FIT")
  s <- tfl_fig_page_size(sz_spec(report = fit), "F-1")
  # letter landscape 11 x 8.5, margins 0.75: 9.5 wide; 7 high less 2 titles
  # and 2 spacing lines at 9 pt (0.15 in each)
  expect_equal(c(s$width_in, s$height_in), c(9.5, 6.4))
  expect_identical(s$mode, c(width = "fit", height = "fit"))
  # portrait A4, margins of its own
  pg <- data.frame(output_id = NA, paper_size = "A4", orientation = "portrait",
                   margin_left_in = 1, margin_right_in = 1)
  expect_equal(tfl_fig_page_size(sz_spec(report = fit, page = pg), "F-1")$width_in, 6.27)
  # one a number, the other its own
  rep <- data.frame(output_id = "F-1", type = "figure", figure_width_in = "6")
  s <- tfl_fig_page_size(sz_spec(report = rep), "F-1")
  expect_equal(c(s$width_in, s$height_in), c(6, 4.5))
  expect_identical(s$mode, c(width = "fixed", height = "native"))
  # anything else: a problem of the spec
  bad <- data.frame(output_id = "F-1", type = "figure", figure_width_in = "-2")
  expect_error(sz_spec(report = bad), "a number of inches or fit")
})

test_that("the report step sizes only what is said", {
  code <- tfl_report_code(sz_spec(), "F-1", content = "plot")
  expect_true(any(grepl("rtf_figures(plot)", code, fixed = TRUE)))
  rep <- data.frame(output_id = "F-1", type = "figure", figure_width_in = "fit")
  code <- tfl_report_code(sz_spec(report = rep), "F-1", content = "plot")
  expect_true(any(grepl("rtf_figures(plot, width_twips = 13680)", code, fixed = TRUE)))
})


# f_km with its summary below the curves: the figure fills the page's body
# (the template's own page setting), a size the report writes wins, other
# positions and no summary keep the figure style's size.
fk_page <- function(extra = character()) {
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("id: F-K", "kind: figure", "template:", "  name: tflspec_v1/f_km", "  param: OS",
               "  by: TRT01A", "  population: SAF", extra), f)
  tfl_template_resolve(tfl_read_output(f), study = list(settings = list()))$page$rtf_figures
}

test_that("a report of the YAML spec: its size as its program draws it", {
  fig <- function(...) {
    tfl_output("F-1", kind = "figure", label = "KM", template = NULL, page = list(
      rtf_page = list(paper_size = "letter", orientation = "landscape"),
      titles = list(`1` = list(center = "{OUTPUT_LABEL}"), `2` = list(center = "{OUTPUT_TITLE}")), ...))
  }
  own <- tfl_fig_page_size(fig(), native = c(7, 4))
  expect_equal(c(own$width_in, own$height_in), c(7, 4))
  expect_identical(own$mode, c(width = "native", height = "native"))
  expect_equal(tfl_fig_page_size(fig(rtf_figures = list(width_twips = 8640L)))$width_in, 6)
  fit <- list(width_twips = "fit", height_twips = "fit")
  full <- tfl_fig_page_size(fig(rtf_figures = fit))
  expect_equal(full$width_in, 9.5)
  # a running header takes its line of the height
  less <- tfl_fig_page_size(fig(rtf_figures = fit, header = list(`1` = list(left = "Study"))))
  expect_lt(less$height_in, full$height_in)
})

test_that("ST1310 SR1496 f_km: summary below fills the page; inside or no summary keeps the figure style's size", {
  skip_on_cran()
  expect_identical(fk_page("  summary_stats: [n]"), list(width_twips = "fit 80%", height_twips = "fit"))
  expect_null(fk_page(c("  summary_stats: [n]", "  summary_position: top_right")))
  expect_null(fk_page())
})

test_that("ST1311 SR1496 f_km: the fitted size is the body wide (or its share) and as high as titles, footnotes, header and footer leave; long lines shorten it; a size written wins", {
  pg <- list(rtf_figures = list(width_twips = "fit", height_twips = "fit"),
             rtf_page = list(paper_size = "letter", orientation = "landscape"))
  size <- function(bands, img = NULL, page = pg) {
    n <- length(bands)
    .fig_image_size(img, page, function(w) .fig_fit_lines(bands[seq_len(min(3L, n))], bands[-seq_len(min(3L, n))],
                                                          page, running = 4L, w))
  }
  std <- size(list("Figure 1", "KM plot", "(Full Analysis Set)", "+ marks a censored subject.", "At risk is under the curves."))
  expect_equal(std$width_in, 9.5)
  # a share of the body, "fit 80%"
  sh <- list(rtf_figures = list(width_twips = "fit 80%", height_twips = "fit"), rtf_page = pg$rtf_page)
  expect_equal(.fig_image_size(NULL, sh, 12)$width_in, 7.6)
  expect_equal(std$height_in, 4.9, tolerance = 0.05)
  long <- size(list("Figure 1", paste(rep("long title", 20), collapse = " "),
                    "+ marks a censored subject.", paste(rep("a long footnote", 30), collapse = " ")))
  expect_lt(long$height_in, std$height_in)
  expect_gt(long$height_in, 3.5)
  # the footnotes stand as wide as the figure: a share of the body wraps them more
  note <- list("Figure 1", "KM plot", "(Full Analysis Set)", paste(rep("word", 22), collapse = " "))
  expect_lt(size(note, page = sh)$height_in, size(note)$height_in)
  own <- size(list("Figure 1"), img = list(render_width = 8, render_height = 4.2))
  expect_equal(c(own$width_in, own$height_in), c(8, 4.2))
})

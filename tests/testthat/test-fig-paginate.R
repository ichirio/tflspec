# The figure pagination part (spec 3-29, SR1084-SR1098): the rows of a figure
# split into pages, one figure a page, the list to rtf_figures().

pg_rows <- function(n = 7L) {
  data.frame(label = c(paste("Row", seq_len(n - 1L)), "A much longer row name"),
             x = c(1, 3, 2, 5, 4, 2, 6, 1, 2)[seq_len(n)], stringsAsFactors = FALSE)
}

# a toy figure: a point a row, the x range and the label width from `shared`
pg_draw <- function(seen = NULL) {
  function(rows, shared, slots) {
    if (!is.null(seen)) seen$shared[[length(seen$shared) + 1L]] <- shared
    y <- fig_page_y(nrow(rows), slots)
    ggplot2::ggplot(cbind(rows, y = y), ggplot2::aes(x, y)) +
      ggplot2::geom_point() +
      ggplot2::scale_x_continuous(limits = shared$xlim, breaks = shared$breaks) +
      ggplot2::scale_y_continuous(limits = attr(y, "limits"), expand = c(0, 0))
  }
}
pg_shared <- function(rows) {
  list(xlim = range(rows$x), breaks = pretty(rows$x), width = max(nchar(rows$label)))
}
pg_range <- function(p, axis) {
  ggplot2::ggplot_build(p)$layout$panel_params[[1L]][[paste0(axis, ".range")]]
}

# the pages as an RTF report: the figures one call, a title and a footnote
pg_rtf <- function(figs, ...) {
  f <- tempfile(fileext = ".rtf")
  doc <- rtfreporter::rtf_document(file = f)
  doc <- rtfreporter::rtf_figures(doc, figs, ...)
  doc <- rtfreporter::rtf_titles(doc, list("Fictional title"))
  doc <- rtfreporter::rtf_footnotes(doc, list("Fictional note"))
  rtfreporter::generate_rtfreport(doc)
  paste(readLines(f, warn = FALSE), collapse = "\n")
}
pg_count <- function(x, pattern) lengths(regmatches(x, gregexpr(pattern, x)))

test_that("SR1084 rows that do not fit a page make a report of several figure pages", {
  skip_if_not_installed("ggplot2")
  figs <- fig_paginate(pg_rows(), 3, pg_draw(), pg_shared)
  expect_length(figs, 3L)
  rtf <- pg_rtf(figs, render_width = 5, render_height = 3, render_dpi = 96)
  expect_identical(pg_count(rtf, "\\\\pict"), 3L)
})

test_that("SR1085 the rows are split in their order, max_rows a page, the rest on the last", {
  pages <- fig_page_split(pg_rows(), 3)
  expect_identical(vapply(pages, nrow, 0L), c(3L, 3L, 1L))
  expect_identical(do.call(rbind, pages)$label, pg_rows()$label)
})

test_that("SR1086 a figure a page, the list to rtf_figures() with a page break between figures", {
  skip_if_not_installed("ggplot2")
  figs <- fig_paginate(pg_rows(), 3, pg_draw(), pg_shared)
  expect_true(all(vapply(figs, inherits, NA, "ggplot")))
  rtf <- pg_rtf(figs)
  expect_identical(pg_count(rtf, "\\\\page\\\\"), 2L)
})

test_that("SR1087 the axis range and ticks come from all the rows, the same on every page", {
  skip_if_not_installed("ggplot2")
  figs <- fig_paginate(pg_rows(), 3, pg_draw(), pg_shared)
  # (the last page has one row, x = 6 only; the range and ticks are all the rows')
  sc <- lapply(figs, function(p) ggplot2::ggplot_build(p)$layout$panel_params[[1L]]$x)
  expect_identical(pg_range(figs[[1L]], "x"), pg_range(figs[[3L]], "x"))
  expect_equal(pg_range(figs[[3L]], "x")[2L], 6 + 0.05 * 5, tolerance = 1e-8)
  expect_identical(sc[[1L]]$breaks, sc[[3L]]$breaks)
  expect_identical(sc[[1L]]$breaks, sc[[2L]]$breaks)
  expect_true(6 %in% sc[[1L]]$breaks)
})

test_that("SR1088 the columns' widths come from all the rows, the same on every page", {
  seen <- new.env()
  seen$shared <- list()
  calls <- 0L
  sh <- function(rows) {
    calls <<- calls + 1L
    pg_shared(rows)
  }
  fig_paginate(pg_rows(), 3, function(rows, shared, slots) {
    seen$shared[[length(seen$shared) + 1L]] <- shared
    NULL
  }, sh)
  # (made once, before the split, from the longest label of the last page too)
  expect_identical(calls, 1L)
  expect_identical(vapply(seen$shared, `[[`, 0L, "width"), rep(nchar("A much longer row name"), 3L))
})

test_that("SR1089 a row is as high on every page: the same places, the last page's left empty", {
  skip_if_not_installed("ggplot2")
  figs <- fig_paginate(pg_rows(), 3, pg_draw(), pg_shared)
  expect_identical(pg_range(figs[[1L]], "y"), pg_range(figs[[3L]], "y"))
  expect_identical(pg_range(figs[[3L]], "y"), c(0.5, 3.5))
  expect_identical(as.numeric(fig_page_y(1, 3)), 3)
})

test_that("SR1090 every page is drawn at one size and resolution", {
  skip_if_not_installed("ggplot2")
  figs <- fig_paginate(pg_rows(), 3, pg_draw(), pg_shared)
  rtf <- pg_rtf(figs, render_width = 5, render_height = 3, render_dpi = 96)
  expect_identical(unique(regmatches(rtf, gregexpr("\\\\picwgoal[0-9]+", rtf))[[1L]]), "\\picwgoal7200")
  expect_identical(unique(regmatches(rtf, gregexpr("\\\\pichgoal[0-9]+", rtf))[[1L]]), "\\pichgoal4320")
  expect_identical(pg_count(rtf, "\\\\pict"), 3L)
})

test_that("SR1091 rows that fit one page make one figure, the one drawn without pagination", {
  skip_if_not_installed("ggplot2")
  rows <- pg_rows(4L)
  figs <- fig_paginate(rows, 4, pg_draw(), pg_shared)
  expect_length(figs, 1L)
  plain <- pg_draw()(rows, pg_shared(rows), NULL)
  expect_identical(pg_range(figs[[1L]], "y"), pg_range(plain, "y"))
  expect_identical(figs[[1L]]$data, plain$data)
})

test_that("SR1092 a max_rows that is not a whole number of 1 or more is an error naming it and its value", {
  for (bad in list(0, 2.5, -1, NA_real_, "a", c(2, 3))) {
    expect_error(fig_paginate(pg_rows(), bad, pg_draw()), "`max_rows`")
  }
  expect_error(fig_page_split(pg_rows(), 0), "`max_rows`.*0 given")
  expect_error(fig_page_split(pg_rows(), 2.5), "2.5 given")
})

test_that("SR1093 a generated program runs the part the package runs: the same pages", {
  skip_if_not_installed("ggplot2")
  # the setup the program starts with writes the pagination functions
  code <- tfl_fig_setup_code(tfl_fig_style())
  for (f in c("fig_paginate", "fig_page_split", "fig_page_y", "fig_rtfplots", "fig_save_pages", "%||%")) {
    expect_true(any(grepl(paste0("^`?", f, "`? <- function"), code)), info = f)
  }
  # run in an env with no tflspec namespace behind it
  env2 <- new.env(parent = globalenv())
  eval(parse(text = code), env2)
  expect_identical(environment(env2$fig_paginate), env2)
  here <- fig_paginate(pg_rows(), 3, pg_draw(), pg_shared)
  there <- env2$fig_paginate(pg_rows(), 3, pg_draw(), pg_shared)
  expect_identical(length(there), length(here))
  expect_identical(lapply(there, function(p) p$data), lapply(here, function(p) p$data))
})

test_that("SR1094 the split changes no row and takes no ARD, so any max_rows has the same rows", {
  rows <- pg_rows()
  expect_false(any(grepl("ard", names(formals(fig_paginate)), ignore.case = TRUE)))
  for (m in c(2, 3, 5, 20)) {
    expect_identical(do.call(rbind, fig_page_split(rows, m)), rows)
  }
})

test_that("SR1095 rows over max_rows are paged with no error, warning or message", {
  skip_if_not_installed("ggplot2")
  expect_no_condition(figs <- fig_paginate(pg_rows(), 2, pg_draw(), pg_shared))
  expect_length(figs, 4L)
})

test_that("SR1096 the titles and footnotes are on every page", {
  skip_if_not_installed("ggplot2")
  figs <- fig_paginate(pg_rows(), 3, pg_draw(), pg_shared)
  rtf <- pg_rtf(figs)
  expect_identical(pg_count(rtf, "Fictional title"), 3L)
  expect_identical(pg_count(rtf, "Fictional note"), 3L)
})

test_that("SR1097 the part takes a row table and the rows of a page: forest_hr's rows split the same way", {
  est <- data.frame(subgroup = c("ALL", "SEX", "SEX"), level = c("ALL", "F", "M"),
                    estimate = c(0.8, 0.7, 0.9), conf.low = c(0.5, 0.4, 0.5),
                    conf.high = c(1.2, 1.1, 1.5), n_obs = c(100, 50, 50),
                    txt = c("0.80 (0.50, 1.20)", "0.70 (0.40, 1.10)", "0.90 (0.50, 1.50)"),
                    stringsAsFactors = FALSE)
  rows <- .forest_hr_layout(est)
  expect_identical(names(formals(fig_page_split)), c("rows", "max_rows"))
  pages <- fig_page_split(rows, 2)
  expect_identical(vapply(pages, nrow, 0L), c(2L, 2L))
  expect_identical(do.call(rbind, pages)$label, rows$label)
})

test_that("SR1098 the series says figure_max_rows, 25, with its description", {
  s <- tfl_series_read("tflspec_v1")
  expect_identical(s$values$figure_max_rows, 25L)
  expect_match(s$descriptions[["figure_max_rows"]], "page of a figure")
})

test_that("SR1085 max_rows 1, an exact multiple, no rows, and a max_rows past the rows", {
  r <- pg_rows()
  expect_identical(vapply(fig_page_split(r, 1), nrow, 0L), rep(1L, 7L))
  expect_identical(vapply(fig_page_split(r[1:6, ], 3), nrow, 0L), c(3L, 3L))
  expect_identical(vapply(fig_page_split(r[0, ], 3), nrow, 0L), 0L)
  expect_identical(vapply(fig_page_split(r, 1e10), nrow, 0L), 7L)
  expect_error(fig_page_split(r, Inf), "`max_rows`")
  expect_error(fig_page_split(r, NA_real_), "`max_rows`")
  many <- data.frame(label = as.character(1:23))
  expect_length(fig_page_split(many, 2), 12L)
})

test_that("SR1087 shared may be NULL, a list as it is, or a function; else it is an error", {
  skip_if_not_installed("ggplot2")
  got <- list()
  d <- function(rows, shared, slots) {
    got[[length(got) + 1L]] <<- shared
    ggplot2::ggplot(rows, ggplot2::aes(x, 1)) + ggplot2::geom_point()
  }
  fig_paginate(pg_rows(), 3, d)
  expect_identical(got[[1L]], list())
  got <- list()
  fig_paginate(pg_rows(), 3, d, list(xlim = c(0, 9)))
  expect_identical(got[[3L]], list(xlim = c(0, 9)))
  expect_error(fig_paginate(pg_rows(), 3, d, "xlim"), "`shared`")
  expect_length(fig_paginate(pg_rows()[0, ], 3, d), 1L)
})

test_that("SR1086 a figure function's list of plots is one rtfplot a page in the report code", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("rtfreporter")
  o <- spec_output("figure", "F-1", content = list(tfl_item("ggplot", list()),
                                                       tfl_item("rtfplot", list(render_dpi = 96))))
  st <- structure(list(study = list(study_id = "F-1", tokens = list(COMPANY = "Acme", STATUS = "DRAFT")), data = list(),
                       defaults = list(content = list(), page = list()), codelists = list(),
                       patterns = list(), toc = list(), dir = series_tempdir()),
                  class = "tfl_study_spec")
  code <- paste(tfl_report_code(o, study = st, content = "content"), collapse = "\n")
  expect_match(code, "rtf_figures\\(\\s*fig_rtfplots\\(\\s*content,\\s*render_width")
  pages <- fig_paginate(pg_rows(), 3, pg_draw(), pg_shared)
  doc <- tfl_report(o, study = st, content = pages)
  f <- tempfile(fileext = ".rtf")
  doc$document$file <- f
  rtfreporter::generate_rtfreport(doc)
  rtf <- paste(readLines(f, warn = FALSE), collapse = "\n")
  expect_identical(pg_count(rtf, "\\\\pict"), 3L)
  # one plot is one figure, as before
  expect_length(fig_rtfplots(pages[[1L]], render_dpi = 96), 1L)
  expect_length(fig_rtfplots(pages, render_dpi = 96), 3L)
})

test_that("SR1086 a list of pages with a file is a file a page, and a page of the report each", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("rtfreporter")
  pages <- fig_paginate(pg_rows(), 4, pg_draw(), pg_shared)
  expect_length(pages, 2L)
  d <- tempfile("pg")
  dir.create(d)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  out <- fig_save_pages(file.path(d, "F-1.png"), pages, width = 4, height = 3, dpi = 50)
  expect_identical(basename(out), c("F-1_1.png", "F-1_2.png"))
  expect_true(all(file.exists(out)))
  # fewer pages: the earlier run's file of a page that is gone is removed
  fig_save_pages(file.path(d, "F-1.png"), pages[1L], width = 4, height = 3, dpi = 50)
  expect_identical(sort(list.files(d)), "F-1.png")
  fig_save_pages(file.path(d, "F-1.png"), pages, width = 4, height = 3, dpi = 50)
  expect_identical(sort(list.files(d)), c("F-1_1.png", "F-1_2.png"))
  # one plot: the name it has
  one <- fig_save_pages(file.path(d, "G.png"), pages[[1L]], width = 4, height = 3, dpi = 50)
  expect_identical(basename(one), "G.png")
  expect_identical(pg_count(pg_rtf(pages, render_dpi = 50), "\\\\pict"), 2L)
})

test_that("SR1086 a generated program saves with fig_save_pages() and writes every page; the standalone code stays ggsave()", {
  skip_if_not_installed("ggplot2")
  x <- tfl_fig_content_from_design(tfl_fig_template("mean_se", group = "TRT01A"))
  n <- length(x$content)
  x$content[[n]] <- tfl_item("rtfplot", list(render_width = 4, render_height = 3, render_dpi = 50,
                                             file = "{output_id}.png"))
  o <- spec_output("figure", "F-1", data = x$data, content = x$content)
  expect_identical(sub("\\(.*$", "", utils::tail(tfl_content_code(o), 1L)), "ggsave")
  old <- .ctx_set(list(study_setup = TRUE))
  prog <- tryCatch(tfl_content_code(o), finally = .ctx_set(old))
  save_line <- utils::tail(prog, 1L)
  expect_match(save_line, "^fig_save_pages\\(\"F-1.png\", content,")
  # run with the figure setup (what a study program sources): a list of pages, a file a page
  d <- tempfile("pg")
  dir.create(d)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  env <- new.env(parent = globalenv())
  eval(parse(text = tfl_fig_setup_code(tfl_fig_style())), env)
  env$content <- fig_paginate(pg_rows(), 4, pg_draw(), pg_shared)
  expect_length(env$content, 2L)
  eval(parse(text = sub('"F-1.png"', sprintf('"%s"', file.path(d, "F-1.png")), save_line, fixed = TRUE)), env)
  expect_identical(sort(list.files(d)), c("F-1_1.png", "F-1_2.png"))
})

test_that("SR1086 saving F_14 does not remove the page file of report F_14_1", {
  skip_if_not_installed("ggplot2")
  pages <- fig_paginate(pg_rows(), 4, pg_draw(), pg_shared)
  d <- tempfile("pg")
  dir.create(d)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  one <- function(f, p) fig_save_pages(file.path(d, f), p, width = 4, height = 3, dpi = 50)
  # report F_14_1 (one page) and report F_14 (one page, rerun): both stay
  one("F_14_1.png", pages[[1L]])
  one("F_14.png", pages[[1L]])
  one("F_14.png", pages[[1L]])
  expect_identical(sort(list.files(d)), c("F_14.png", "F_14_1.png"))
  # F_14 with two pages writes its own F_14_1.png, F_14_2.png; fewer again removes
  # only what it wrote (F_14_2.png, and F_14.png is its single file)
  one("F_14.png", pages)
  expect_identical(sort(list.files(d)), c("F_14_1.png", "F_14_2.png"))
  one("F_14.png", pages[[1L]])
  expect_identical(sort(list.files(d)), "F_14.png")
})

test_that("SR1086 a program that saves its pages with fig_save_pages() reads as ggsave() does", {
  x <- tfl_fig_content_from_r(c('p <- ggplot(adlb, aes(AVISITN, AVAL)) + geom_point()',
                                'fig_save_pages("f.png", p, width = 6, height = 4)'))
  img <- x$content[[length(x$content)]]
  expect_identical(img$fn, "rtfplot")
  expect_identical(img$args$file, "f.png")
  expect_identical(img$args$render_width, 6)
})

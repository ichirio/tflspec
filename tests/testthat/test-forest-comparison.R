# SR1413 SR1414: forest_hr() with three groups or more shows every comparison
# with the reference: the ARD holds each pair's model (the two groups' records),
# and the figure has the layouts colours (one panel), pages and panels.
# Fictional data: arms P (reference), A, B.

fc_skip <- function() {
  skip_on_cran()
  for (p in c("cards", "cardx", "survival", "broom.helpers", "patchwork")) skip_if_not_installed(p)
}
fc_labels <- list(TRT = c(P = "Control", A = "Drug A", B = "Drug B"))

fc_limits <- function(p) ggplot2::ggplot_build(p)$layout$panel_params[[1L]]$x.range

test_that("SR1413 forest_hr rows: every comparison with the reference, each from its two groups' records (HR, interval, N)", {
  fc_skip()
  d <- fc_data()
  r <- tflspec:::.forest_hr_rows(fc_ard(d))
  expect_identical(attr(r, "comparison"), c("A", "B"))
  for (arm in c("A", "B")) {
    for (cn in list(list("ALL", "ALL", rep(TRUE, nrow(d))), list("SEX", "F", d$SEX == "F"))) {
      x <- r[r$comparison == arm & r$subgroup == cn[[1L]] & r$level == cn[[2L]], ]
      w <- fc_cox(d, arm, "P", cn[[3L]])
      expect_equal(unname(unlist(x[, c("estimate", "conf.low", "conf.high")])),
                   unname(w[c("estimate", "conf.low", "conf.high")]), tolerance = 1e-6)
      expect_equal(x$n_obs, unname(w[["n"]]))
    }
  }
  # (`comparison` picks them)
  expect_identical(unique(tflspec:::.forest_hr_rows(fc_ard(d), "B")$comparison), NULL)
  expect_identical(attr(tflspec:::.forest_hr_rows(fc_ard(d), "B"), "comparison"), "B")
})

test_that("SR1414 forest_hr, colours: one panel, a colour and a marker shape for each comparison, the legend names both groups, a text line each", {
  fc_skip()
  p <- tflspec::forest_hr(fc_ard(), list(compare_layout = "colours"), codelists = fc_labels)
  expect_s3_class(p, "ggplot")
  b <- ggplot2::ggplot_build(p)
  pts <- b$data[[which(vapply(p$layers, function(l) inherits(l$geom, "GeomPoint"), NA))]]
  expect_length(unique(pts$colour), 2L)
  expect_length(unique(pts$shape), 2L)
  expect_identical(levels(p$data$comparison), c("Drug A vs Control", "Drug B vs Control"))
  expect_identical(p$theme$legend.position, "bottom")
  # (two lines of text in a row, one for each comparison: overall, F, M = 3 rows x 2, a heading)
  expect_equal(sum(nzchar(b$layout$panel_params[[1L]]$y.sec$get_labels())), 3L * 2L + 1L)
  # (the default is colours)
  expect_equal(length(ggplot2::ggplot_build(tflspec::forest_hr(fc_ard(), list(), codelists = fc_labels))$data),
               length(b$data))
})

test_that("SR1414 forest_hr, pages: a figure for each comparison, panels: side by side; the same x axis", {
  fc_skip()
  pg <- tflspec::forest_hr(fc_ard(), list(compare_layout = "pages"), codelists = fc_labels)
  expect_length(pg, 2L)
  expect_identical(vapply(pg, function(g) g$labels$title, ""), c("Drug A vs Control", "Drug B vs Control"))
  expect_equal(fc_limits(pg[[1L]]), fc_limits(pg[[2L]]))
  pn <- tflspec::forest_hr(fc_ard(), list(compare_layout = "panels"), codelists = fc_labels)
  expect_s3_class(pn, "patchwork")
  expect_length(pn$patches$plots, 1L)
  expect_equal(fc_limits(pn$patches$plots[[1L]]), fc_limits(pn))
  expect_equal(fc_limits(pn), fc_limits(pg[[1L]]))
})

test_that("SR1414 SR1470 forest_hr: one comparison is the figure it was, whatever `compare_layout` says; more than a page holds stops and names pages", {
  fc_skip()
  two <- tflspec::forest_hr(fc_ard(fc_data(), c("P", "A")), list(favours = c("A", "P")), codelists = fc_labels)
  one <- tflspec::forest_hr(fc_ard(), list(compare = "A", favours = c("A", "P")), codelists = fc_labels)
  lay <- tflspec::forest_hr(fc_ard(), list(compare = "A", compare_layout = "panels", favours = c("A", "P")), codelists = fc_labels)
  strip <- function(p) lapply(ggplot2::ggplot_build(p)$data, as.data.frame)
  expect_equal(strip(one), strip(two))
  expect_equal(strip(lay), strip(two))
  expect_identical(one$labels, two$labels)
  # the "Favours" texts have space under them, in every form
  txt <- ggplot2::ggplot_build(one)$data[[which(vapply(ggplot2::ggplot_build(one)$data, function(d) "label" %in% names(d), TRUE))[1L]]]
  expect_equal(unique(txt$y), -0.3)
  expect_equal(ggplot2::ggplot_build(one)$layout$panel_scales_y[[1L]]$limits[1L], -0.9)
  d4 <- fc_data(300L, c("P", "A", "B", "C", "D"))
  expect_error(tflspec::forest_hr(fc_ard(d4), list(compare_layout = "panels")), "compare_layout = \"pages\"", fixed = TRUE)
  expect_length(tflspec::forest_hr(fc_ard(d4), list(compare_layout = "pages")), 4L)
})

test_that("SR1471 forest_hr: no tick marks beside the rows, left or right, in every form; the HR axis keeps its ticks", {
  fc_skip()
  forms <- list(one = tflspec::forest_hr(fc_ard(), list(compare = "A"), codelists = fc_labels),
                colours = tflspec::forest_hr(fc_ard(fc_data(), c("P", "A")), list(), codelists = fc_labels),
                panels = tflspec::forest_hr(fc_ard(fc_data(), c("P", "A")), list(compare_layout = "panels"), codelists = fc_labels))
  forms$pages <- tflspec::forest_hr(fc_ard(fc_data(), c("P", "A")), list(compare_layout = "pages"), codelists = fc_labels)
  forms <- c(forms[c("one", "colours")], list(forms$pages), list(forms$panels))
  for (p in forms) {
    th <- ggplot2::ggplot_build(p)$plot$theme
    expect_s3_class(th$axis.ticks.y, "element_blank")
    expect_false(inherits(th$axis.ticks.x, "element_blank"))
  }
})

test_that("forest_hr: the hazard ratio column's digits line up", {
  fc_skip()
  g <- tflspec::forest_hr(fc_ard(fc_data(), c("P", "A")), list(), codelists = fc_labels)
  lab <- ggplot2::ggplot_build(g)$layout$panel_params[[1L]]$y.sec$get_labels()
  hr <- lab[grepl("[0-9][.][0-9]", lab)]
  expect_length(unique(vapply(gregexpr(".", hr, fixed = TRUE), function(m) m[[1L]], 0L)), 1L)
})

test_that("forest_hr: the row names, the headings and the text columns are black (a result a reader takes from the figure), the axis's tick numbers keep the theme's grey", {
  fc_skip()
  colour <- function(g, el) ggplot2::calc_element(el, ggplot2::theme_get() + g$theme)$colour
  forms <- list(one = tflspec::forest_hr(fc_ard(fc_data(), c("P", "A")), list(compare = "A"), codelists = fc_labels),
                colours = tflspec::forest_hr(fc_ard(), list(), codelists = fc_labels),
                panels = tflspec::forest_hr(fc_ard(), list(compare_layout = "panels"), codelists = fc_labels))
  forms <- c(forms[c("one", "colours")], list(forms$panels))
  # (a panels form is a patchwork: its plots one by one; the right panel draws no row names)
  for (g in forms) for (q in if (inherits(g, "patchwork")) c(g$patches$plots, list(g)) else list(g)) {
    if (!is.null(colour(q, "axis.text.y.left"))) expect_identical(colour(q, "axis.text.y.left"), "black")
    expect_identical(colour(q, "axis.text.y.right"), "black")
    expect_false(identical(colour(q, "axis.text.x"), "black"))
  }
  expect_identical(colour(forms[[1L]], "axis.text.y.left"), "black")
  fav <- tflspec::forest_hr(fc_ard(fc_data(), c("P", "A")), list(favours = c("Favours A", "Favours P")), codelists = fc_labels)
  txt <- Filter(function(l) inherits(l$geom, "GeomText"), fav$layers)
  expect_true(length(txt) > 0L)
  for (l in txt) expect_identical(l$aes_params$colour, "black")
})

# (every record of A censored: P 80 subjects, A 80 with no event, B 80)
fc_no_event <- function(arms = "A") {
  d <- fc_data()
  d$CNSR[d$TRT %in% arms] <- 1L
  d
}

test_that("SR1413 a group with no event: rows of its own, NE; it is not the reference, and the other comparison's N is its two groups'", {
  fc_skip()
  d <- fc_no_event()
  a <- suppressWarnings(fc_ard(d))
  r <- tflspec:::.forest_hr_rows(a, n_by_arm = c("P", "A", "B"))
  expect_identical(attr(r, "comparison"), c("A", "B"))
  expect_identical(attr(r, "reference"), "P")
  conds <- list(list("ALL", rep(TRUE, nrow(d))), list("F", d$SEX == "F"), list("M", d$SEX == "M"))
  for (cn in conds) {
    # (N and events counted in the data)
    en <- vapply(c("P", "A", "B"), function(g) {
      x <- d[d$TRT == g & cn[[2L]], ]
      sprintf("%d/%d", sum(x$CNSR == 0L), nrow(x))
    }, "")
    for (g in c("A", "B")) {
      x <- r[r$comparison == g & r$level == cn[[1L]], ]
      expect_equal(x$n_obs, sum(d$TRT %in% c("P", g) & cn[[2L]]))
      expect_identical(unname(unlist(x[c("n_arm1", "n_arm2", "n_arm3")])), unname(en))
      if (g == "A") {
        expect_identical(x$txt, "NE")
        expect_true(is.na(x$estimate) && is.na(x$conf.low) && is.na(x$conf.high))
      } else {
        w <- fc_cox(d, g, "P", cn[[2L]])
        expect_equal(unname(unlist(x[c("estimate", "conf.low", "conf.high")])),
                     unname(w[c("estimate", "conf.low", "conf.high")]), tolerance = 1e-6)
      }
    }
  }
  # `compare` names it as any other group; the reference and a name that is none have their own words
  one <- tflspec:::.forest_hr_rows(a, c("B", "A"))
  expect_identical(attr(one, "comparison"), c("B", "A"))
  expect_identical(unique(tflspec:::.forest_hr_rows(a, "A")$txt), "NE")
  expect_error(tflspec:::.forest_hr_rows(a, "P"), "`compare` (P) is the reference arm; one of A, B.", fixed = TRUE)
  expect_error(tflspec:::.forest_hr_rows(a, c("A", "Z")), "`compare` (Z) is not an arm of the HR rows; one of A, B.", fixed = TRUE)
})

test_that("SR1414 a group with no event in the figure: its line has N and NE, its key stands in the legend; the other group's marks are its own", {
  fc_skip()
  a <- suppressWarnings(fc_ard(fc_no_event()))
  p <- tflspec::forest_hr(a, list(compare_layout = "colours"), codelists = fc_labels)
  b <- ggplot2::ggplot_build(p)
  pts <- b$data[[which(vapply(p$layers, function(l) inherits(l$geom, "GeomPoint"), NA))]]
  expect_equal(nrow(pts), 3L)
  w <- fc_cox(fc_no_event(), "B")
  expect_equal(max(pts$y), max(pts$y[abs(pts$x - log10(w[["estimate"]])) < 1e-6]))
  expect_identical(b$plot$scales$get_scales("colour")$get_limits(), c("Drug A vs Control", "Drug B vs Control"))
  expect_equal(sum(grepl("160 +NE", b$layout$panel_params[[1L]]$y.sec$get_labels())), 1L)
  pg <- tflspec::forest_hr(a, list(compare_layout = "pages"), codelists = fc_labels)
  expect_identical(vapply(pg, function(g) g$labels$title, ""), c("Drug A vs Control", "Drug B vs Control"))
  expect_true(all(is.na(pg[[1L]]$data$estimate)))
  expect_equal(pg[[2L]]$data$n_obs[1L], 160)
})

test_that("SR1413 a control group with no event: every ratio is NE; an ARD that names no reference: the arm without an interval", {
  fc_skip()
  r <- tflspec:::.forest_hr_rows(suppressWarnings(fc_ard(fc_no_event("P"))))
  expect_identical(attr(r, "reference"), "P")
  expect_identical(unique(r$txt), "NE")
  expect_equal(r$n_obs[r$level == "ALL"], c(160, 160))
  a <- fc_ard()
  a <- a[a$stat_name != "reference_row", ]
  expect_identical(attributes(tflspec:::.forest_hr_rows(a))[c("comparison", "reference")], list(comparison = c("A", "B"), reference = "P"))
  # (nor an interval anywhere: nothing says which one it is)
  none <- suppressWarnings(fc_ard(fc_no_event("P")))
  expect_error(tflspec:::.forest_hr_rows(none[none$stat_name != "reference_row", ]), "no arm with an interval")
  # another factor in the model: its levels are no arms, and not in the N
  m <- cardx::ard_regression(survival::coxph(survival::Surv(AVAL, CNSR == 0) ~ TRT + SEX, data = fc_data(120L, c("P", "A"))), exponentiate = TRUE)
  r <- tflspec:::.forest_hr_rows(m)
  expect_identical(attr(r, "comparison"), "A")
  expect_equal(r$n_obs, 120)
})

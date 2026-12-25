# The figure content functions a template names in `figure:` (km_curves,
# forest_hr).  Fictional data only.

.fcf_adtte <- function() {
  set.seed(20261116)
  n <- 40L
  data.frame(
    USUBJID = sprintf("S-%03d", seq_len(n)),
    TRT01A = rep(c("Control", "Drug X"), each = n / 2L),
    SEX = rep(c("F", "M"), times = n / 2L),
    AVAL = round(c(stats::rexp(n / 2L, 1 / 200), stats::rexp(n / 2L, 1 / 320)) + 1),
    CNSR = stats::rbinom(n, 1L, 0.3),
    stringsAsFactors = FALSE
  )
}

.fcf_bign <- function(d) {
  b <- cards::ard_tabulate(d, variables = "TRT01A")
  b$analysis_id <- "BIGN"
  b
}

# The HR ARD as the template's analysis makes it: a Cox model per
# condition row, tagged with the subgroup and its level, ALL first
.fcf_hr <- function(d) {
  conds <- list(c("ALL", "ALL"), c("SEX", "F"), c("SEX", "M"))
  rows <- lapply(conds, function(cnd) {
    sub <- if (cnd[[1L]] == "ALL") d else d[d[[cnd[[1L]]]] == cnd[[2L]], , drop = FALSE]
    fit <- survival::coxph(survival::Surv(AVAL, CNSR == 0) ~ TRT01A, data = sub)
    a <- cardx::ard_regression(fit, exponentiate = TRUE)
    a$group1 <- "subgroup"
    a$group1_level <- list(cnd[[1L]])
    a$group2 <- "subgroup_lvl"
    a$group2_level <- list(cnd[[2L]])
    a
  })
  hr <- do.call(rbind, lapply(rows, as.data.frame))
  hr$analysis_id <- "HR"
  hr
}

test_that("km_curves() draws the KM curves with N in the legend", {
  skip_if_not_installed("ggplot2", "3.5.2")
  skip_if_not_installed("ggsurvfit")
  skip_if_not_installed("survival")
  skip_if_not_installed("cards")
  d <- .fcf_adtte()
  fit <- ggsurvfit::survfit2(survival::Surv(AVAL, CNSR == 0) ~ TRT01A, data = d)
  p <- km_curves(fit, .fcf_bign(d), list(time_unit = "days"))
  expect_s3_class(p, "ggplot")
  expect_no_error(b <- ggplot2::ggplot_build(p))
  sc <- b$plot$scales$get_scales("colour")
  expect_equal(unname(sc$get_labels()), c("Control (N=20)", "Drug X (N=20)"), ignore_attr = TRUE)
  expect_identical(p$labels$x %||% ggplot2::get_labs(p)$x, "Time (Days)")
  expect_identical(p$labels$y %||% ggplot2::get_labs(p)$y, "Survival Probability")
})

test_that("km_curves() takes its params; an unknown one stops", {
  skip_if_not_installed("ggplot2", "3.5.2")
  skip_if_not_installed("ggsurvfit")
  skip_if_not_installed("survival")
  d <- .fcf_adtte()
  fit <- ggsurvfit::survfit2(survival::Surv(AVAL, CNSR == 0) ~ TRT01A, data = d)
  for (lg in c("inside", "bottom", "none")) {
    p <- km_curves(fit, NULL, list(legend_position = lg, x_label = "Months ({time_unit})",
                                   time_unit = "months", y_label = "S(t)"))
    expect_no_error(ggplot2::ggplot_build(p))
  }
  expect_identical(p$theme$legend.position, "none")
  # no BIGN: the levels alone
  sc <- ggplot2::ggplot_build(p)$plot$scales$get_scales("colour")
  expect_equal(unname(sc$get_labels()), c("Control", "Drug X"), ignore_attr = TRUE)
  expect_error(km_curves(fit, NULL, list(colour = "red")), "unknown params colour")
  expect_error(km_curves(fit, NULL, list(legend_position = "left")), "should be one of")
  # SR1224: one name only: the old `legend` is an unknown param, and the message names legend_position
  expect_error(km_curves(fit, NULL, list(legend = "bottom")), "unknown params legend.*legend_position")
  expect_error(km_curves(list(), NULL), "survfit")
})

test_that("forest_hr() draws a row per condition row, ALL first", {
  skip_if_not_installed("ggplot2", "3.5.2")
  skip_if_not_installed("survival")
  skip_if_not_installed("ggsurvfit")
  skip_if_not_installed("cards")
  skip_if_not_installed("cardx")
  skip_if_not_installed("broom.helpers")
  d <- .fcf_adtte()
  hr <- .fcf_hr(d)
  p <- forest_hr(hr)
  expect_s3_class(p, "ggplot")
  expect_no_error(b <- ggplot2::ggplot_build(p))
  # three conditions (ALL, SEX F, SEX M): three points; a heading for SEX
  expect_identical(nrow(p$data), 3L)
  expect_identical(p$data$label, c("All subjects", "    F", "    M"))
  ys <- b$plot$scales$get_scales("y")
  # (the last label: the text columns' heading row, empty at the left)
  expect_identical(ys$get_labels(), c("All subjects", "Sex", "    F", "    M", ""))
  # the reference line at 1
  expect_true(any(vapply(p$layers, function(l) inherits(l$geom, "GeomVline"), logical(1))))
  # the estimates are Drug X's (the arm with an interval)
  ref <- .fig_fn_num(hr$stat)[.fig_fn_chr(hr$stat_name) == "estimate" &
                                .fig_fn_chr(hr$variable_level) == "Drug X"]
  expect_equal(p$data$estimate, unname(ref))
})

test_that("forest_hr() takes its params", {
  skip_if_not_installed("ggplot2", "3.5.2")
  skip_if_not_installed("survival")
  skip_if_not_installed("ggsurvfit")
  skip_if_not_installed("cards")
  skip_if_not_installed("cardx")
  skip_if_not_installed("broom.helpers")
  d <- .fcf_adtte()
  hr <- .fcf_hr(d)
  # the BIGN rows in the same ARD are not read
  ard <- rbind(hr[, c("analysis_id", "variable", "variable_level", "stat_name", "stat")],
                                  as.data.frame(.fcf_bign(d))[, c("analysis_id", "variable", "variable_level",
                                                                  "stat_name", "stat")])
  p <- forest_hr(hr, list(compare = "Drug X", subgroup_labels = list(SEX = "Gender"),
                          favours = c("Favours Drug X", "Favours Control"),
                          x_breaks = c(0.25, 0.5, 1, 2, 4), size_by_n = TRUE,
                          bold_headings = TRUE, n_by_arm = c("Drug X", "Control")))
  expect_no_error(b <- ggplot2::ggplot_build(p))
  labs <- b$plot$scales$get_scales("y")$labels
  expect_true(is.expression(labs))
  expect_true(any(grepl("Gender", vapply(labs, deparse, ""))))
  expect_true(all(grepl("^\\S+\\s+\\d+/\\d+\\s+\\d+/\\d+", p$data$txt) | grepl("NE$", p$data$txt)))
  # no subgroup rows: one row
  all_only <- hr[.fig_fn_chr(hr$group1_level) == "ALL", ]
  p1 <- forest_hr(all_only)
  expect_identical(nrow(p1$data), 1L)
  expect_no_error(ggplot2::ggplot_build(p1))
  expect_no_error(ggplot2::ggplot_build(forest_hr(ard)))
  expect_error(forest_hr(hr, list(compare = "Control")), "reference arm")
  expect_error(forest_hr(hr, list(favours = "x")), "two labels")
  expect_error(forest_hr(hr, list(size = 3)), "unknown params size")
  expect_error(forest_hr(as.data.frame(.fcf_bign(d))), "no HR rows")
})

test_that("SR1226: the heading and the axis title say the level of conf_level", {
  skip_if_not_installed("ggplot2", "3.5.2")
  hr <- data.frame(analysis_id = "HR", variable = "TRT01A", variable_level = "Drug X",
                   stat_name = c("estimate", "conf.low", "conf.high"), stat = c(0.8, 0.5, 1.2),
                   stringsAsFactors = FALSE)
  said <- function(p) {
    ys <- ggplot2::ggplot_build(p)$plot$scales$get_scales("y")
    c(p$labels$x %||% ggplot2::get_labs(p)$x, ys$secondary.axis$labels[length(ys$secondary.axis$labels)])
  }
  p <- said(forest_hr(hr))
  expect_identical(p[1L], "Hazard Ratio (95% CI)")
  expect_match(p[2L], "HR (95% CI)", fixed = TRUE)
  p <- said(forest_hr(hr, list(conf_level = 0.9)))
  expect_identical(p[1L], "Hazard Ratio (90% CI)")
  expect_match(p[2L], "HR (90% CI)", fixed = TRUE)
  expect_error(forest_hr(hr, list(conf_level = 95)), "conf_level is a number between 0 and 1")
  # the template: the model's intervals at that level, and the call says it
  o <- tfl_template_resolve(list(id = "F-1", kind = "figure",
                                 template = list(name = "tflspec_v1/f_forest_hr", param = "OS", by = "TRT01A",
                                                 ref_group = "Placebo", compare = "Drug X", conf_level = 0.9)),
                            study = list(settings = list()))
  hr_item <- Filter(function(a) identical(a$id, "HR"), o$ard$analyses)[[1L]]
  expect_match(as.character(hr_item$args), "conf.level = 0.9", fixed = TRUE)
  expect_match(paste(tfl_content_code(o), collapse = " "), "conf_level = 0.9", fixed = TRUE)
})

test_that("forest_hr()'s text rounds by the study's rule, as a table's {x:.2f}", {
  skip_if_not_installed("ggplot2", "3.5.2")
  # (A3) 0.125 is "0.13" under rounding: sas (half away from zero), and
  # 2.675 (2.67499999... in binary) "2.68"; under "r" 0.125 is "0.12"
  hr <- data.frame(analysis_id = "HR", variable = "TRT01A", variable_level = "Drug X",
                   stat_name = c("estimate", "conf.low", "conf.high"),
                   stat = c(0.125, 0.0625, 2.675), stringsAsFactors = FALSE)
  old <- options(rtfreporter.rounding = "sas")
  on.exit(options(old), add = TRUE)
  p <- forest_hr(hr)
  expect_true(grepl("0.13 (0.06, 2.68)", p$data$txt, fixed = TRUE))
  options(rtfreporter.rounding = "r")
  expect_true(grepl("0.12 (0.06, ", forest_hr(hr)$data$txt, fixed = TRUE))
})

test_that("forest_hr(): a conf.high of 1000 or more, or infinite, prints NE and draws no point or line", {
  skip_if_not_installed("ggplot2", "3.5.2")
  one <- function(hi) data.frame(analysis_id = "HR", variable = "TRT01A", variable_level = "Drug X",
                                 stat_name = c("estimate", "conf.low", "conf.high"),
                                 stat = c(2, 0.5, hi), stringsAsFactors = FALSE)
  for (hi in c(1000, 5e6, Inf)) {
    p <- forest_hr(one(hi))
    expect_identical(trimws(p$data$txt), "NE")
    expect_true(all(is.na(p$data[c("estimate", "conf.low", "conf.high")])))
  }
  # (just under the limit: drawn and printed)
  p <- forest_hr(one(999))
  expect_false(identical(trimws(p$data$txt), "NE"))
  expect_false(anyNA(p$data[c("estimate", "conf.low", "conf.high")]))
})

# Two conditions' HR rows: the overall row of 30 events, a subgroup of 6
.fcf_hr_rows <- function() {
  one <- function(sub, lvl, arm, st) data.frame(
    analysis_id = "HR", group1 = "subgroup", group1_level = sub, group2 = "subgroup_lvl", group2_level = lvl,
    variable = "TRT01A", variable_level = arm, stat_name = names(st), stat = unname(st),
    stringsAsFactors = FALSE)
  rbind(one("ALL", "ALL", "Control", c(n_obs = 20, n_event = 16)),
        one("ALL", "ALL", "Drug X", c(estimate = 0.8, conf.low = 0.5, conf.high = 1.25, n_obs = 20, n_event = 14)),
        one("SEX", "F", "Control", c(n_obs = 5, n_event = 4)),
        one("SEX", "F", "Drug X", c(estimate = 0.6, conf.low = 0.05, conf.high = 12, n_obs = 4, n_event = 2)))
}
.fcf_heading <- function(p) {
  ys <- ggplot2::ggplot_build(p)$plot$scales$get_scales("y")
  c(utils::tail(ys$labels, 1L), utils::tail(ys$secondary.axis$labels, 1L))
}
.fcf_layer <- function(p, geom) Filter(function(l) inherits(l$geom, geom), p$layers)

test_that("SR1228 SR1261 SR1262: x_min and x_max are the axis's ends, with an arrow on an interval beyond them", {
  skip_if_not_installed("ggplot2", "3.5.2")
  hr <- .fcf_hr_rows()
  p0 <- forest_hr(hr)
  expect_length(.fcf_layer(p0, "GeomSegment"), 0L)
  p <- forest_hr(hr, list(x_min = 0.2, x_max = 4))
  r <- ggplot2::ggplot_build(p)$layout$panel_params[[1L]]$x.range
  expect_equal(10^r, c(0.2, 4))
  a <- .fcf_layer(p, "GeomSegment")[[1L]]$data
  # (the subgroup's interval, 0.05 to 12, both ends; the overall row none)
  expect_equal(a$xend, c(0.2, 4))
  expect_length(unique(a$y), 1L)
  # what is shown only: the text and the rows' estimates are the same
  expect_identical(p$data$txt, p0$data$txt)
  expect_equal(p$data$conf.high, p0$data$conf.high)
  # one end: the other its mirror about 1
  r <- ggplot2::ggplot_build(forest_hr(hr, list(x_max = 5)))$layout$panel_params[[1L]]$x.range
  expect_equal(10^r, c(0.2, 5))
  expect_error(forest_hr(hr, list(x_min = 4, x_max = 0.2)), "x_min, 4, is not below x_max, 0.2.", fixed = TRUE)
  expect_error(forest_hr(hr, list(x_max = 0.8)), "x_min, 1.25 (not given: the other end's mirror about 1), is not",
               fixed = TRUE)
  expect_error(forest_hr(hr, list(x_min = 0)), "x_min is a number above 0")
})

test_that("SR1229, SR1230: the axis title, the columns' headings and texts", {
  skip_if_not_installed("ggplot2", "3.5.2")
  hr <- .fcf_hr_rows()
  p <- forest_hr(hr, list(x_label = "HR (log scale)", hr_header = "Hazard ratio", n_text = FALSE,
                          hr_cell = "{estimate:.1f} [{conf.low:.2f}-{conf.high:.1f}]",
                          overall_label = "Overall", heading = "Subgroup"))
  expect_identical(p$labels$x %||% ggplot2::get_labs(p)$x, "HR (log scale)")
  expect_identical(trimws(.fcf_heading(p)), c("Subgroup", "Hazard ratio"))
  expect_identical(p$data$label[1L], "Overall")
  # (the room of "1.2" against "12.0" stands before the bracket: SR1495)
  expect_identical(trimws(p$data$txt), c("0.8  [0.50-1.2]", "0.6 [0.05-12.0]"))
  expect_match(.fcf_heading(forest_hr(hr))[2L], "^N ")
  # the defaults: no heading over the names, the N column, the overall row "All subjects" (SR1230)
  p0 <- forest_hr(hr)
  expect_identical(trimws(.fcf_heading(p0)[1L]), "")
  expect_identical(p0$data$label[1L], "All subjects")
  expect_error(forest_hr(hr, list(hr_cell = "{hr:.2f}")), "hr_cell of the forest plot: {hr} is not", fixed = TRUE)
})

test_that("SR1231: a row with fewer events than min_events is NC, with its N; NE stays NE", {
  skip_if_not_installed("ggplot2", "3.5.2")
  hr <- .fcf_hr_rows()
  p <- forest_hr(hr, list(min_events = 10, n_by_arm = c("Drug X", "Control")))
  expect_match(p$data$txt[1L], "0.80 (0.50, 1.25)", fixed = TRUE)
  # (n/N takes the tables' form, "2/ 4" under "12/14": the slash and the digits line up, SR1495)
  expect_match(p$data$txt[2L], "^ *9 +2/ *4 +4/ *5 +NC")
  expect_true(is.na(p$data$estimate[2L]))
  # (6 events: shown at 6)
  expect_match(forest_hr(hr, list(min_events = 6))$data$txt[2L], "0.60 (0.05, 12.00)", fixed = TRUE)
  hr$stat[hr$stat_name == "conf.high" & hr$group1_level == "SEX"] <- NA
  expect_match(forest_hr(hr, list(min_events = 6))$data$txt[2L], "NE")
})

test_that("SR1232: the point, the interval's line and the line at 1 are the figure style's", {
  skip_if_not_installed("ggplot2", "3.5.2")
  hr <- .fcf_hr_rows()
  look <- function(p) {
    pt <- .fcf_layer(p, "GeomPoint")[[1L]]$aes_params
    ln <- .fcf_layer(p, "GeomVline")[[1L]]$aes_params
    list(pt$shape, pt$size, ln$linetype, ln$colour)
  }
  expect_equal(look(forest_hr(hr)), list(15, 2.5, "dashed", "grey50"))
  st <- tfl_fig_style()
  st$settings$value[st$settings$type %in% "forest" & st$settings$key == "point_shape"] <- "diamond"
  st$settings$value[st$settings$type %in% "forest" & st$settings$key == "ref_line_colour"] <- "red"
  old <- options(tflspec.fig_style = st)
  on.exit(options(old), add = TRUE)
  expect_equal(look(forest_hr(hr)), list(23, 2.5, "dashed", "red"))
  # the interval's line and the frame are the style's too (SR1232): the line's width and the ends' width,
  # the panel's border of the theme "boxed", gone with another theme
  options(old)
  box <- function(p) .fcf_layer(p, "GeomErrorbar")[[1L]]
  expect_equal(box(forest_hr(hr))$aes_params$linewidth, 0.5)
  expect_equal(box(forest_hr(hr))$geom_params$width, 0.25)
  expect_s3_class(forest_hr(hr)$theme$panel.border, "element_rect")
  st <- tfl_fig_style()
  st$settings$value[st$settings$type %in% "forest" & st$settings$key == "line_width"] <- "1.2"
  st$settings$value[st$settings$type %in% "forest" & st$settings$key == "errorbar_width"] <- "0.4"
  st$settings$value[st$settings$type %in% NA & st$settings$key == "theme"] <- "minimal"
  options(tflspec.fig_style = st)
  p <- forest_hr(hr)
  expect_equal(box(p)$aes_params$linewidth, 1.2)
  expect_equal(box(p)$geom_params$width, 0.4)
  expect_false(inherits(p$theme$panel.border, "element_rect"))
})

test_that("SR1227 SR1226: strata stratify the overall row's model only; the numbers are coxph's", {
  skip_on_cran()
  for (p in c("survival", "haven", "cards", "cardx", "broom.helpers")) skip_if_not_installed(p)
  adam <- tfl_example_adam()
  d <- withr::local_tempdir()
  dir.create(file.path(d, "adam"))
  for (x in c("ADSL", "ADTTE")) {
    haven::write_xpt(.ai_chr(adam[[x]]), file.path(d, "adam", paste0(tolower(x), ".xpt")))
  }
  .test_study_init(d, adam = "adam", study_id = "SAMPLE-01")
  copy_series_templates(d, series = "tflspec_v1")
  dir.create(file.path(d, "spec", "outputs"), showWarnings = FALSE, recursive = TRUE)
  writeLines(c("id: F-9", "kind: figure", "label: Forest", "template:", "  name: tflspec_v1/f_forest_hr",
               "  population: FAS", "  param: OS", "  by: TRT01P", "  ref_group: Drug A", "  strata: [SEX]",
               "  conf_level: 0.9", "  subgroup_vars: [AGEGR1]", "  conditions:",
               "    - {subgroup: AGEGR1, subgroup_lvl: \"<65\", where: !r AGEGR1 == \"<65\"}"),
             file.path(d, "spec", "outputs", "F-9.yml"))
  st <- tfl_read_study_spec(d)
  ard <- suppressMessages(tfl_build_ard(st, d, output_id = "F-9", save = FALSE))
  adtte <- merge(adam$ADTTE[adam$ADTTE$PARAMCD == "OS", setdiff(names(adam$ADTTE), c("TRT01P", "SEX", "AGEGR1"))],
                 adam$ADSL[adam$ADSL$FASFL == "Y", c("USUBJID", "TRT01P", "SEX", "AGEGR1")], by = "USUBJID")
  adtte$ARM <- relevel(factor(adtte$TRT01P), ref = "Drug A")
  want <- function(f, data) unname(summary(survival::coxph(f, data = data), conf.int = 0.9)$conf.int[1L, c(1L, 3L, 4L)])
  got <- .forest_hr_rows(ard)
  expect_equal(unlist(got[1L, c("estimate", "conf.low", "conf.high")], use.names = FALSE),
               want(survival::Surv(AVAL, CNSR == 0) ~ ARM + survival::strata(SEX), adtte), tolerance = 1e-6)
  expect_equal(unlist(got[2L, c("estimate", "conf.low", "conf.high")], use.names = FALSE),
               want(survival::Surv(AVAL, CNSR == 0) ~ ARM, adtte[adtte$AGEGR1 == "<65", ]), tolerance = 1e-6)
  expect_identical(as.integer(got$n_obs[1L]), nrow(adtte))
})

test_that("SR1224: km_curves() takes the common arguments, each once", {
  skip_if_not_installed("ggplot2", "3.5.2")
  skip_if_not_installed("ggsurvfit")
  skip_if_not_installed("survival")
  skip_if_not_installed("cards")
  d <- .fcf_adtte()
  fit <- ggsurvfit::survfit2(survival::Surv(AVAL, CNSR == 0) ~ TRT01A, data = d)
  ard <- .fcf_bign(d)
  km <- function(...) km_curves(fit, ard, list(...))
  built <- function(p) ggplot2::ggplot_build(p)
  geoms <- function(p) unname(vapply(p$layers, function(l) class(l$geom)[1L], ""))
  labs_of <- function(p) as.character(built(p)$plot$scales$get_scales("colour")$get_labels())
  # (nothing given: the figure as before: a step, a censor point, no reference line)
  p0 <- km()
  expect_identical(geoms(p0), c("GeomStep", "GeomPoint"))
  labs0 <- labs_of(p0)
  expect_match(labs0, "\\(N=20\\)")
  expect_null(p0$labels$colour)
  # the axes: only what is shown
  p <- km(x_min = 50, x_max = 300, y_min = 0.2, y_max = 0.9, x_breaks = c(50, 150, 300), y_breaks = c(0.2, 0.9))
  lim <- built(p)$layout$coord$limits
  expect_equal(lim$x, c(50, 300))
  expect_equal(lim$y, c(0.2, 0.9))
  expect_equal(unname(built(p)$layout$panel_params[[1L]]$x$breaks[1:3]), c(50, 150, 300))
  # the legend: its place, its title, the N
  p <- km(legend_position = "right", legend_title = "Arm", legend_n = FALSE)
  expect_identical(p$theme$legend.position, "right")
  expect_identical(p$labels$colour, "Arm")
  expect_identical(labs_of(p), c("Control", "Drug X"))
  # the groups' looks: colours, censor shapes, line types
  p <- km(colours = c(Control = "#112233", `Drug X` = "#445566"), shapes = c(Control = 3, `Drug X` = 1),
          linetypes = c(Control = "solid", `Drug X` = "dashed"))
  expect_identical(unname(built(p)$plot$scales$get_scales("colour")$palette(2L)), c("#112233", "#445566"))
  sh <- built(p)$plot$scales$get_scales("shape")
  expect_false(is.null(sh))
  expect_identical(unname(sh$palette(2L)), c(3, 1))
  expect_true("GeomPoint" %in% geoms(p))
  expect_false(is.null(built(p)$plot$scales$get_scales("linetype")))
  # the reference lines
  p <- km(ref_x = c(100, 200), ref_y = 0.5)
  expect_identical(sum(geoms(p) == "GeomVline"), 1L)
  expect_identical(sum(geoms(p) == "GeomHline"), 1L)
  expect_equal(p$layers[[which(geoms(p) == "GeomVline")]]$data$xintercept %||%
                 p$layers[[which(geoms(p) == "GeomVline")]]$geom_params$xintercept %||%
                 p$layers[[which(geoms(p) == "GeomVline")]]$aes_params$xintercept, c(100, 200))
  # the old name stops
  expect_error(km(legend = "inside"), "unknown params legend.*legend_position")
})

test_that("SR1224: forest_hr() draws more reference lines besides the one at 1", {
  skip_if_not_installed("ggplot2", "3.5.2")
  skip_if_not_installed("survival")
  skip_if_not_installed("cardx")
  hr <- .fcf_hr(.fcf_adtte())
  vl <- function(p) sum(vapply(p$layers, function(l) class(l$geom)[1L], "") == "GeomVline")
  p0 <- forest_hr(hr, list(compare = "Drug X"))
  p1 <- forest_hr(hr, list(compare = "Drug X", ref_x = c(0.8, 1.25)))
  expect_identical(vl(p0), 1L)
  expect_identical(vl(p1), 2L)
})

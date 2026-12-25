# Moved out of tests/testthat/test-fig-forest.R (attic).

test_that("the forest template is in parts, with its analyses, and its design checks clean", {
  tp <- tfl_fig_templates()
  expect_true(tp$parts[tp$template == "forest_hr"])
  d <- tfl_fig_template("forest_hr", data = "ADTTE", param = "TTDE", pop = "SAFFL", group = "TRT01A",
                        subgroups = "SEX, AGEGR1", comparison = "Xanomeline High Dose")
  an <- attr(d, "analyses")
  expect_identical(an$analyses$analysis_id, c("HR", "HR_SEX", "HR_AGEGR1"))
  # (the statistics steps are data steps of the design: ard_stats, then the code)
  expect_identical(vapply(d$data, `[[`, "", "step"), c("read", "param", "ard_stats", "code"))
  expect_identical(vapply(d$layers, `[[`, "", "layer"), c("vline", "errorbar_h", "point", "text_column"))
  pr <- tfl_check_fig_design(d)
  expect_equal(nrow(pr), 0L)
  code <- paste(tfl_fig_design_code(d, "F1", setup = TRUE, save = FALSE, name = "plot"), collapse = "\n")
  expect_match(code, 'filter(TRT01A == "Xanomeline High Dose")', fixed = TRUE)
  # the text column named for what it is, not its layer's position
  expect_match(code, "plot <- plot + p_text + plot_layout(widths = c(0.6, 0.4))", fixed = TRUE)
  expect_match(code, "geom_errorbar(
    data = est,
    aes(y = y, xmin = conf.low, xmax = conf.high),",
               fixed = TRUE)
  # no title on the subgroup axis; no palette nothing uses
  expect_match(code, "labs(y = NULL)", fixed = TRUE)
  expect_false(grepl("pal <- ", code, fixed = TRUE))
  # no comparison: every arm but the reference; no subgroups: all subjects
  d2 <- tfl_fig_template("forest_hr", group = "TRT01P", subgroups = "")
  expect_false(grepl("filter(TRT01P ==", paste(tfl_fig_design_code(d2, "F1", save = FALSE), collapse = "\n"), fixed = TRUE))
  expect_identical(attr(d2, "analyses")$analyses$analysis_id, "HR")
  # no arm chosen: every other arm, each row saying which
  expect_match(.forest_est_code("TRT01P", character()), 'level = paste("All subjects", TRT01P, sep = ": ")', fixed = TRUE)
  expect_match(.forest_est_code("TRT01P", character(), "B"), 'level = "All subjects"', fixed = TRUE)
  expect_false(grepl("heading row", .forest_est_code("TRT01P", character()), fixed = TRUE))
  expect_match(.forest_est_code("TRT01P", "SEX"), "a heading row above each subgroup", fixed = TRUE)
  # bold headings: the axis's labels as plotmath, a code step of their own
  # (`out: y_labels`; the rows' step keeps `est` only), only when asked and
  # with subgroups
  expect_false(grepl("y_labels", .forest_est_code("TRT01P", "SEX"), fixed = TRUE))
  steps <- function(sub, bold) .tpl_forest_design("TRT01P", sub, look = list(bold_headings = bold))$stats
  outs <- function(s) vapply(s, function(st) st$out %||% NA_character_, "")
  bold <- steps("SEX", TRUE)
  expect_identical(vapply(bold, `[[`, "", "step"), c("ard_stats", "code", "code"))
  expect_identical(outs(bold)[2:3], c("est", "y_labels"))
  expect_match(bold[[3L]]$code,
               "y_labels <- as.expression(Map(function(l, h) if (h) bquote(bold(.(l))) else l,", fixed = TRUE)
  expect_false(grepl("y_labels", bold[[2L]]$code, fixed = TRUE))
  expect_length(steps("SEX", FALSE), 2L)
  expect_length(steps(character(), TRUE), 2L)
})

test_that("the forest analyses code and the KM template code never compare data with a blank", {
  # (study$adam holds a blank as NA: is.na() is the only form that is not warned about)
  an <- tfl_fig_forest_analyses("ADTTE", "OS", "FASFL", "TRT01P", c("SEX", "AGEGR1"))$analyses
  km <- tfl_template_expand("km", km_survival_args(by = "TRT01A"))
  code <- c(an$code, .fig_steps_code(km$data$steps)$code,
            vapply(km$data$steps, function(s) as.character(s$expr %||% ""), ""))
  expect_false(any(grepl("(==|!=) *\"\"", code)))
  expect_true(any(grepl("is.na(", code, fixed = TRUE)))
})

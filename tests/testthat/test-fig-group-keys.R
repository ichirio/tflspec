# SR1410: a figure's colours, shapes and linetypes name a group by its value or its
# label in the report's code list.  Fictional data only.

fgk_cl <- c(B = "Placebo ctl", A = "Drug X", Z = "Drug Z")

test_that("SR1410 tfl_group_keys() takes a group's value or its label; a key that is neither stops, naming the groups", {
  g <- c("A", "B")
  # by value, by label, a mix: the keys become the values
  expect_identical(tfl_group_keys(c(A = "red", B = "blue"), g, "TRT01A", codelist = fgk_cl), c(A = "red", B = "blue"))
  expect_identical(tfl_group_keys(c(`Drug X` = "red", `Placebo ctl` = "blue"), g, "TRT01A", codelist = fgk_cl),
                   c(A = "red", B = "blue"))
  expect_identical(tfl_group_keys(list(`Drug X` = "red", B = "blue"), g, "TRT01A", codelist = fgk_cl),
                   list(A = "red", B = "blue"))
  # no keys, nothing
  expect_null(tfl_group_keys(NULL, g, "TRT01A", codelist = fgk_cl))
  # a group the code list has, this report's data has not: no error (a study writes its colours once)
  expect_identical(tfl_group_keys(c(`Drug Z` = "green", `Drug X` = "red", B = "blue"), g, "TRT01A", codelist = fgk_cl),
                   c(Z = "green", A = "red", B = "blue"))
  # neither a value nor a label: an error that names the groups
  expect_error(tfl_group_keys(c(`Drug Q` = "red"), g, "TRT01A", "shapes", codelist = fgk_cl),
               "`shapes` names \"Drug Q\": the groups of TRT01A are A (Drug X), B (Placebo ctl).", fixed = TRUE)
  # no code list: the values only
  expect_error(tfl_group_keys(c(Q = "red"), g, "TRT01A"), "the groups of TRT01A are A, B.", fixed = TRUE)
  # a text that is one group's value and another's label: the value wins
  expect_identical(tfl_group_keys(c(B = "red"), "B", "V", codelist = c(A = "B", B = "A")), c(B = "red"))
  # a group named twice (by its value and its label) stops
  expect_error(tfl_group_keys(c(A = "red", `Drug X` = "blue"), g, "TRT01A", codelist = fgk_cl), "twice")
})

fgk_km <- function(...) {
  skip_if_not_installed("ggplot2", "3.5.2")
  skip_if_not_installed("ggsurvfit")
  skip_if_not_installed("survival")
  set.seed(20261224)
  d <- data.frame(TRT01A = rep(c("B", "A"), each = 20L), AVAL = round(stats::rexp(40L, 1 / 200)) + 1,
                  CNSR = stats::rbinom(40L, 1L, 0.3))
  fit <- ggsurvfit::survfit2(survival::Surv(AVAL, CNSR == 0) ~ TRT01A, data = d)
  p <- km_curves(fit, NULL, list(time_unit = "days", legend_n = FALSE, ...), codelists = list(TRT01A = fgk_cl))
  suppressWarnings(ggplot2::ggplot_build(p))$plot$scales
}

test_that("SR1410 km_curves(): colours keyed by the groups' labels go to the groups", {
  sc <- fgk_km(colours = list(`Drug X` = "red", `Placebo ctl` = "blue"))$get_scales("colour")
  expect_identical(unname(sc$map(c("A", "B"))), c("red", "blue"))
  # by the values, as before
  sc <- fgk_km(colours = list(A = "red", B = "blue"))$get_scales("colour")
  expect_identical(unname(sc$map(c("A", "B"))), c("red", "blue"))
  expect_error(fgk_km(colours = list(`Drug Q` = "red")), "`colours` names \"Drug Q\": the groups of TRT01A are A (Drug X), B (Placebo ctl).", fixed = TRUE)
})

test_that("SR1410 km_curves(): shapes keyed by the groups' labels go to the groups", {
  sc <- fgk_km(shapes = list(`Drug X` = 17, `Placebo ctl` = 15))$get_scales("shape")
  expect_identical(unname(sc$map(c("A", "B"))), c(17, 15))
  expect_error(fgk_km(shapes = list(`Drug Q` = 17)), "`shapes` names \"Drug Q\"", fixed = TRUE)
})

test_that("SR1410 km_curves(): linetypes keyed by the groups' labels go to the groups", {
  sc <- fgk_km(linetypes = list(`Drug X` = "dashed", `Placebo ctl` = "dotted"))$get_scales("linetype")
  expect_identical(unname(sc$map(c("A", "B"))), c("dashed", "dotted"))
  expect_error(fgk_km(linetypes = list(`Drug Q` = "dashed")), "`linetypes` names \"Drug Q\"", fixed = TRUE)
})

test_that("SR1410 tfl_group_keys(): values with no names go by the order of the groups as they are; of a partly named set only the names there are checked", {
  g <- c("A", "B")
  expect_identical(tfl_group_keys(c("black", "black"), g, "TRT01A"), c("black", "black"))
  expect_identical(tfl_group_keys(list("dashed", "dotdash"), g, "TRT01A", "linetypes"), list("dashed", "dotdash"))
  expect_identical(tfl_group_keys(c("red"), g, "TRT01A"), "red")
  x <- tfl_group_keys(c(A = "red", "blue"), g, "TRT01A")
  expect_identical(names(x), c("A", ""))
  expect_error(tfl_group_keys(c(Q = "red", "blue"), g, "TRT01A"), "names \"Q\"", fixed = FALSE)
})

test_that("SR1224 SR1563: a group that colours, shapes or linetypes do not name looks as with nothing given", {
  g <- c("A", "B", "C")
  keys <- function(x, arg, ...) tfl_group_keys(x, g, "TRT01A", arg, ...)
  pal <- tfl_fig_palettes()[["treatment"]]
  expect_identical(keys(c(B = "dashed"), "linetypes"), c(A = "solid", B = "dashed", C = "solid"))
  expect_equal(keys(c(B = "triangle"), "shapes"), c(A = 19, B = 17, C = 19))
  expect_equal(keys(c(B = "triangle"), "shapes", rest = "plus"), c(A = 3, B = 17, C = 3))
  expect_identical(keys(c(B = "black"), "colours"), c(A = pal[[1L]], B = "black", C = pal[[3L]]))
  expect_identical(keys(list(B = "dashed"), "linetypes"), c(A = "solid", B = "dashed", C = "solid"))
  expect_identical(keys(c(B = 2), "linetypes"), c(A = "solid", B = "dashed", C = "solid"))
  # a character of the font is a mark too; a style's blank mark is none
  expect_equal(keys(c(B = "triangle"), "shapes", rest = "|"), c(A = 124, B = 17, C = 124))
  expect_equal(keys(c(B = "|"), "shapes"), c(A = 19, B = 124, C = 19))
  expect_equal(keys(c(B = 124), "shapes"), c(A = 19, B = 124, C = 19))
  expect_equal(keys(c(B = "triangle"), "shapes", rest = NA), c(A = NA, B = 17, C = NA))
  expect_error(keys(c(B = "tringle"), "shapes"), "is not a point shape", fixed = TRUE)
  # a partly named set beside a code list with line types: the list fills it
  cl_trt01a_linetype <- c(B = "dotted")
  expect_identical(tfl_group_keys(c(A = "dashed", "solid"), g, "TRT01A", "linetypes"),
                   c(A = "dashed", B = "dotted", C = "solid"))
})

# every point and line of the figure `p` has its look: a group ggplot2 has no
# value for is not drawn (a shape, a line type) or grey50 (a colour)
fgk_all_drawn <- function(p, info) {
  for (d in suppressWarnings(ggplot2::ggplot_build(p))$data) {
    if (!nrow(d)) next
    for (a in intersect(c("shape", "linetype", "colour"), names(d))) expect_false(anyNA(d[[a]]), info = paste(info, a))
    expect_false("grey50" %in% d$colour, info = info)
  }
}
fgk_one_group <- c("  linetypes: {Control: dashed}", "  shapes: {Control: triangle}", "  colours: {Control: black}")

test_that("SR1224 SR1563: f_km and f_scatter_ref: with one group named, every group is drawn", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("ggsurvfit")
  d <- withr::local_tempdir()
  data <- tplfig_study(d, c("adsl", "adtte", "adlb"), "FGK-1")
  plot_of <- function(...) {
    f <- file.path(d, "spec", "outputs", "F-1.yml")
    writeLines(c("id: F-1", "kind: figure", "label: A figure", "template:", ...), f)
    st <- tfl_read_study_spec(d)
    suppressMessages(tfl_content_run(tfl_resolve_output(tfl_read_output(f), st), data, study = st))
  }
  km <- c("  name: tflspec_v1/f_km", "  population: ITT", "  param: OS", "  by: TRT01A")
  for (x in fgk_one_group) fgk_all_drawn(plot_of(km, x), paste("f_km", x))
  # (the censor mark of the group not named is the figure style's)
  shape <- unlist(lapply(ggplot2::ggplot_build(plot_of(km, fgk_one_group[[2L]]))$data, `[[`, "shape"))
  expect_setequal(shape, c(17, 3))
  sc <- c("  name: tflspec_v1/f_scatter_ref", "  from: ADLB", "  by: TRT01A", "  x: BASE", "  y: AVAL",
          "  where: !r 'PARAMCD == \"ALT\" & AVISIT == \"CYCLE 2 DAY 1\"'")
  for (x in fgk_one_group[2:3]) fgk_all_drawn(plot_of(sc, x), paste("f_scatter_ref", x))
})

test_that("SR1224 SR1563: f_trend and f_box: with one group named, every group is drawn", {
  bds_skip()
  skip_if_not_installed("patchwork")
  d <- bds_study(withr::local_tempdir())
  f <- file.path(d, "spec", "outputs", "F-1.yml")
  for (n in c("f_trend", "f_box")) {
    tpl <- c("id: F-1", "kind: figure", "label: Systolic blood pressure", "template:", paste0("  name: tflspec_v1/", n),
             "  population: SAF", "  from: ADVS", "  param: SYSBP", "  by: TRT01A", "  value: AVAL")
    ard <- bds_run(d, "F-1", tpl, rtf = FALSE)$ard
    for (x in if (n == "f_box") fgk_one_group[2:3] else fgk_one_group) {
      writeLines(c(tpl, x), f)
      st <- tfl_read_study_spec(d)
      p <- tfl_content_run(tfl_resolve_output(tfl_read_output(f), st), list(ard = ard), study = st)
      fgk_all_drawn(p[[1L]], paste(n, x))
    }
  }
})

test_that("SR1224 SR1563: km_curves(): with one group named, every group is drawn", {
  expect_identical(unname(fgk_km(linetypes = list(`Drug X` = "dashed"))$get_scales("linetype")$map(c("A", "B"))),
                   c("dashed", "solid"))
  expect_false(anyNA(fgk_km(shapes = list(`Drug X` = 17))$get_scales("shape")$map(c("A", "B"))))
})

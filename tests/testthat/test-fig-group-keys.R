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
  # a group with no key has none; no keys, nothing
  expect_identical(tfl_group_keys(c(`Drug X` = "red"), g, "TRT01A", codelist = fgk_cl), c(A = "red"))
  expect_null(tfl_group_keys(NULL, g, "TRT01A", codelist = fgk_cl))
  # a group the code list has, this report's data has not: no error (a study writes its colours once)
  expect_identical(tfl_group_keys(c(`Drug Z` = "green", `Drug X` = "red"), g, "TRT01A", codelist = fgk_cl),
                   c(Z = "green", A = "red"))
  # neither a value nor a label: an error that names the groups
  expect_error(tfl_group_keys(c(`Drug Q` = "red"), g, "TRT01A", "shapes", codelist = fgk_cl),
               "`shapes` names \"Drug Q\": the groups of TRT01A are A (Drug X), B (Placebo ctl).", fixed = TRUE)
  # no code list: the values only
  expect_error(tfl_group_keys(c(Q = "red"), g, "TRT01A"), "the groups of TRT01A are A, B.", fixed = TRUE)
  # a text that is one group's value and another's label: the value wins
  expect_identical(tfl_group_keys(c(B = "red"), c("A", "B"), "V", codelist = c(A = "B", B = "A")), c(B = "red"))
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

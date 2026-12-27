# Branches no other test reaches in the figure code that entered `next`
# from 2026-11-24 (A2-2: a figure's analysis set is its report's data
# population; forest_hr's subgroup headings; the AI's checks): the
# subjects part, the template designs' join and parameter steps, a template
# report's analysis set, and the AI's listing and figure checks.  Fictional
# data only.

cov_fig_spec <- function(populations, adata = NULL) {
  tfl_ard_spec(c(list(
    datasets = data.frame(dataset = c("ADSL", "ADTTE"), path = c("adsl.rds", "adtte.rds")),
    populations = populations,
    analyses = data.frame(output_id = "T-1", analysis_id = "A1", method = "categorical",
                          dataset = "ADSL", population_id = "SAF", by = "TRT01A",
                          variables = "SEX")),
    if (!is.null(adata)) list(analysis_data = adata)))
}

# ---- the subjects part (R/fig_model.R) --------------------------------------------

test_that("a set made under the report's own subjects row is read from that row", {
  x <- cov_fig_spec(data.frame(population_id = "SAF", dataset = "ADSL", where = "SAFFL == \"Y\""),
                    adata = data.frame(output_id = "F-1", data_id = "adsl_saf", from = "ADSL",
                                       population_id = "SAF"))
  sj <- .fig_subjects_part(x, "F-1", "SAF", data = "adsl_saf")
  expect_identical(sj$subjects$dataset, "ADSL")
  expect_true(any(grepl("^adsl_saf <- ", unlist(sj$code))))
})

test_that("two rows of the set, each with a condition: the set's subjects are made beside them", {
  two <- data.frame(output_id = "F-1", data_id = c("adsl_old", "adsl_young"), from = "ADSL",
                    population_id = "SAF", where = c("AGE >= 65", "AGE < 65"))
  x <- cov_fig_spec(data.frame(population_id = "SAF", dataset = "ADSL", where = "SAFFL == \"Y\""), adata = two)
  sj <- .fig_subjects_part(x, "F-1", "SAF", data = two$data_id)
  expect_false(sj$subjects$object %in% two$data_id)
  made <- grep(paste0("^", sj$subjects$object, " <- "), unlist(sj$code), value = TRUE)
  expect_match(paste(made, collapse = " "), "SAFFL == \"Y\"", fixed = TRUE)
  expect_false(any(grepl("AGE", made)))
})

test_that("a condition on the report's subjects row: the figure's subjects are those it keeps of the set", {
  for (where in c("SAFFL == \"Y\"", NA)) {
    x <- cov_fig_spec(data.frame(population_id = "SAF", dataset = "ADSL", where = where),
                      adata = data.frame(output_id = "F-1", data_id = "adsl_sub", from = "ADSL",
                                         population_id = "SAF", where = "AGE >= 65"))
    sj <- .fig_subjects_part(x, "F-1", "SAF", data = "adsl_sub")
    expect_identical(sj$subjects$object, "adsl_sub")
    env <- list2env(list(adsl = data.frame(USUBJID = 1:4, SAFFL = c("Y", "Y", "N", "Y"), AGE = c(70, 50, 80, 66))),
                    parent = asNamespace("dplyr"))
    code <- unlist(sj$code)
    code <- code[!grepl("readRDS", code)]
    eval(parse(text = code[seq(grep("^adsl_sub <- ", code)[1L], length(code))]), env)
    expect_identical(env$adsl_sub$USUBJID, if (is.na(where)) c(1L, 3L, 4L) else c(1L, 4L))
  }
})

test_that("the subjects part's lines start with no blank line and never two in a row", {
  expect_identical(.fig_subjects_lines(c("", "# ---- data ----", "", "a <- 1", "", "", "b <- 2")),
                   c("a <- 1", "", "b <- 2"))
})

test_that("a set whose ARD definition cannot be made says why", {
  expect_match(.fig_subjects_no_ard("F-1", "SAF", "no data.yml"),
               "F-1: the report's analysis set SAF: .* which cannot be made \\(no data.yml\\)")
  expect_match(.fig_subjects_no_ard("F-1", "SAF"), "and the study has none")
})

cov_study <- function(env = parent.frame()) {
  root <- tempfile("cov1124-fig")
  dir.create(root)
  do.call(on.exit, list(bquote(unlink(.(root), recursive = TRUE)), add = TRUE), envir = env)
  as_study(root)
}

test_that("a figure's subjects are made from a study given as its folder", {
  skip_if_not_installed("haven")
  d <- cov_study()
  f <- spec_output("figure", "F-9", content = list(tfl_item("ggplot", list(mapping = list(x = "AGE", y = "AGE"))),
                                                  tfl_item("geom_point", list())))
  f$data <- list(source = "code", population = "SAF", steps = list(list(step = "read", dataset = "ADSL")))
  sj <- .fig_output_subjects(f, d, "the test")
  expect_identical(sj$subjects$dataset, "ADSL")
})

test_that("a study with no ARD definition stops the figure of a set", {
  f <- spec_output("figure", "F-9", content = list(tfl_item("ggplot", list(mapping = list(x = "AGE", y = "AGE"))),
                                                  tfl_item("geom_point", list())))
  f$data <- list(source = "code", population = "SAF")
  st <- structure(list(), class = "tfl_study_spec")
  e <- tryCatch(local({
    local_mocked_bindings(.ard_spec_of_study = function(...) list(spec = NULL))
    .fig_output_subjects(f, st, "the test")
  }), error = identity)
  expect_s3_class(e, "tfl_fig_subjects")
  expect_match(conditionMessage(e), "and the study has none")
})

test_that("a figure run with a study given as its folder reads the study", {
  skip_if_not_installed("haven")
  d <- cov_study()
  f <- spec_output("figure", "F-9", content = list(tfl_item("ggplot", list(mapping = list(x = "AGE", y = "AGE"))),
                                                  tfl_item("geom_point", list())))
  p <- suppressMessages(spec_content_run(f, data.frame(AGE = c(30, 40)), study = d))
  expect_s3_class(p, "ggplot")
})

# ---- a template report's analysis set (R/tpl_resolve.R) -------------------------

test_that("a template with no set parameter takes no set on the data map", {
  # (A2-T: the set parameter is found from the template, NA none)
  rep <- list(id = "T-1", data = list(population = "SAF"))
  expect_error(.tr_report_set(rep, list(), NA_character_, "tpl_x", "who"),
               "who: tpl_x takes no analysis set \\(it fills none from an argument\\); the report's data says SAF")
})

test_that("a population argument of !unset against the data's set stops, saying none", {
  rep <- list(id = "T-1", data = list(population = "SAF"))
  expect_error(.tr_report_set(rep, list(population = tfl_unset()), "population", "tpl_x", "who"),
               "the set is written twice: the template argument `population` \\(none\\) and the report's data \\(SAF\\)")
})

test_that("a population argument the same as the data's set is kept", {
  rep <- list(id = "T-1", data = list(population = "SAF"))
  r <- .tr_report_set(rep, list(population = "SAF"), "population", "tpl_x", "who")
  expect_null(r$data)
  expect_identical(r$given, list(population = "SAF"))
})

test_that("the walks' study has no report the check calls an error", {
  skip_if_not_installed("haven")
  d <- cov_study()
  p <- suppressMessages(tfl_check_spec(d))
  expect_identical(p[p$level == "error", c("output_id", "message")], p[0L, c("output_id", "message")])
})

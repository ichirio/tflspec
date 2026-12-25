# An analysis's keys reach the ARD program through the sheets (the YAML
# file -> .sheets_of_study() -> tfl_ard_code()): a key outside the analyses
# sheet's columns is the function's argument, in args (#924); a map on a
# column its pieces (#925); `subjects_in: none` keeps all (#927).  The
# smallest case of each issue.  Fictional data only (the package's sample
# ADaM data).

# The ARD program of T-14-1-1 with the analysis `a` (and the data row
# `data`) added to it, or the error's message
yk_code <- function(d, a = NULL, data = NULL) {
  f <- file.path(d, "spec", "outputs", "T-14-1-1.yml")
  o0 <- tfl_read_output(f)
  on.exit(tfl_write_output(o0, f), add = TRUE)
  o <- o0
  if (!is.null(a)) o$ard$analyses[[length(o$ard$analyses) + 1L]] <- a
  if (!is.null(data)) o$ard$analysis_data[[length(o$ard$analysis_data) + 1L]] <- data
  tfl_write_output(o, f)
  st <- tfl_read_study_spec(d)
  tryCatch(paste(suppressWarnings(suppressMessages(
    tfl_ard_code(st, output_id = "T-14-1-1", save = FALSE))), collapse = "\n"),
    error = function(e) paste("ERROR:", conditionMessage(e)))
}

yk_study <- function() {
  root <- tempfile("tflspec-yk")
  dir.create(root)
  as_study(root)
}

yk_base <- list(id = "WALK", method = "cards::ard_summary", data = "adsl_sub", by = "TRT01A",
                variables = "AGE")

test_that("an analysis's function arguments outside the sheet's columns reach the ARD program (#924)", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- yk_study()
  on.exit(unlink(dirname(d), recursive = TRUE), add = TRUE)
  without <- yk_code(d, yk_base)
  with <- yk_code(d, c(yk_base, list(stat_label = list(AGE = list(mean = "Average")))))
  expect_false(startsWith(with, "ERROR:"))
  expect_false(identical(with, without))
  expect_match(with, "stat_label = list(AGE = list(mean = \"Average\"))", fixed = TRUE)
  # an argument named as the analysis's own key (ard_categorical_ci's
  # method) goes in args
  ci <- list(id = "WALK", method = "cardx::ard_categorical_ci", data = "adsl_sub", by = "TRT01A",
             variables = "SEX")
  expect_match(yk_code(d, c(ci, list(args = tfl_r("method = \"wilson\"")))),
               "method = \"wilson\"", fixed = TRUE)
  # a key args gives too stops, naming the key and the analysis
  twice <- yk_code(d, c(yk_base, list(stat_label = list(AGE = list(mean = "A")),
                                      args = tfl_r("stat_label = list(AGE = list(mean = \"B\"))"))))
  expect_match(twice, "^ERROR: analysis WALK \\(report T-14-1-1\\): `stat_label` is written as a key and in args")
})

test_that("an analysis's formats, derive and analysis_ids maps reach the ARD program (#925)", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- yk_study()
  on.exit(unlink(dirname(d), recursive = TRUE), add = TRUE)
  without <- yk_code(d, yk_base)
  with <- yk_code(d, c(yk_base, list(formats = list(mean = 2L, sd = 3L))))
  expect_false(startsWith(with, "ERROR:"))
  expect_false(identical(with, without))
  # (the same as the sequence form the sheet's column says)
  expect_identical(with, yk_code(d, c(yk_base, list(formats = list("mean=2", "sd=3")))))
  der <- yk_code(d, c(yk_base, list(derive = list(AGEX = tfl_r("AGE * 2")))))
  expect_match(der, "AGEX = AGE * 2", fixed = TRUE)
  ids <- yk_code(d, c(yk_base, list(analysis_ids = list(AGE = "AGE_ID"))))
  expect_match(ids, "\"AGE_ID\"", fixed = TRUE)
  expect_false(grepl("\"WALK\"", ids, fixed = TRUE))
  # what cannot be carried stops, naming the key and the analysis
  expect_match(yk_code(d, c(yk_base, list(formats = list(mean = list(1L, 2L))))),
               "^ERROR: analysis WALK \\(report T-14-1-1\\): `formats` is a map of single values")
  expect_match(yk_code(d, c(yk_base, list(analysis_ids = list(SEX = "S")))),
               "^ERROR: analysis WALK \\(report T-14-1-1\\): `analysis_ids` .* SEX is not one")
})

test_that("a data row's subjects_in: none keeps all, as a blank does (#927)", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- yk_study()
  on.exit(unlink(dirname(d), recursive = TRUE), add = TRUE)
  none <- yk_code(d, data = list(id = "adae_x", from = "ADAE", subjects_in = "none"))
  expect_false(startsWith(none, "ERROR:"))
  expect_identical(none, yk_code(d, data = list(id = "adae_x", from = "ADAE")))
})

test_that("SR0865: a value or a model item's code: !r is the object, under its name, not in the ARD", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- yk_study()
  on.exit(unlink(dirname(d), recursive = TRUE), add = TRUE)
  val <- yk_code(d, list(id = "NSUBJ", type = "value", data = "adsl_sub",
                         code = tfl_r("nrow(data)")))
  expect_false(startsWith(val, "ERROR:"))
  nm <- "nsubj"
  expect_match(val, sprintf("# NSUBJ: a value, kept as %s (not in the ARD)\n%s <- nrow(adsl_sub)",
                            nm, nm), fixed = TRUE)
  mod <- yk_code(d, list(id = "FIT", type = "model", data = "adsl_sub",
                         code = tfl_r("stats::lm(AGE ~ SEX, data = data)")))
  expect_false(startsWith(mod, "ERROR:"))
  expect_match(mod, paste0("# FIT: a model, kept as fit \\(not in the ARD\\)\n",
                           "fit <- (stats::)?lm\\(AGE ~ SEX, data = adsl_sub\\)"))
  # (neither is bound into the report's ARD)
  bound <- function(txt) regmatches(txt, regexpr("ard <- bind_items\\([^)]*\\)", txt))
  expect_false(grepl(nm, bound(val), fixed = TRUE))
  expect_false(grepl("\\bfit\\b", bound(mod)))
})

test_that("SR0886: a value or a model item with method: custom stops the ARD program, saying the fix", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- yk_study()
  on.exit(unlink(dirname(d), recursive = TRUE), add = TRUE)
  for (ty in c("value", "model")) {
    got <- yk_code(d, list(id = "age_stats", type = ty, method = "custom", data = "adsl_sub",
                           code = tfl_r("nrow(data)")))
    expect_match(got, sprintf(paste0("item `age_stats`: a `type: %s` item cannot have `method: custom`. ",
                                     "To make an object, delete `method:`; to make an ARD, delete `type:`."),
                              ty), fixed = TRUE)
    expect_true(startsWith(got, "ERROR:"))
  }
})

test_that("SR0886: tfl_check_spec() gives a value item with method: custom as an error", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- yk_study()
  on.exit(unlink(dirname(d), recursive = TRUE), add = TRUE)
  f <- file.path(d, "spec", "outputs", "T-14-1-1.yml")
  o <- tfl_read_output(f)
  o$ard$analyses[[length(o$ard$analyses) + 1L]] <-
    list(id = "age_stats", type = "value", method = "custom", data = "adsl_sub",
         code = tfl_r("nrow(data)"))
  tfl_write_output(o, f)
  ch <- tfl_check_spec(d, output_id = "T-14-1-1")
  hit <- ch[grepl("a `type: value` item cannot have `method: custom`", ch$message, fixed = TRUE), ]
  expect_identical(nrow(hit), 1L)
  expect_identical(hit$level, "error")
  expect_match(hit$message, "item `age_stats`:.*delete `method:`.*delete `type:`")
})

test_that("an analysis's nested formats through the sheets; a wrong one names its analysis (SR1185, SR1188)", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- yk_study()
  on.exit(unlink(dirname(d), recursive = TRUE), add = TRUE)
  own <- yk_code(d, c(yk_base, list(formats = list(mean = 2, AGE = list(sd = 3)))))
  expect_identical(own, yk_code(d, c(yk_base, list(formats = list(mean = 2, "AGE:sd" = 3)))))
  expect_match(yk_code(d, c(yk_base, list(formats = list(AGE = list(sd = 1.5))))),
               "^ERROR: analysis WALK \\(report T-14-1-1\\): formats: AGE:sd: a number of decimals")
  # the sheet's text is the map's, and reads back as it
  an <- .output_analysis_rows(list(id = "T", ard = list(analyses = list(
    c(yk_base, list(formats = list(mean = 2, AUCLST = list(mean = "4s"))))))))$analyses[[1L]]
  expect_identical(an$formats, "mean=2 | PARAMCD:AUCLST:mean=4s")
  expect_identical(tfl_formats(an$formats), an$formats)
})

test_that("a wrong format of one report does not stop another report's ARD", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- yk_study()
  on.exit(unlink(dirname(d), recursive = TRUE), add = TRUE)
  f <- file.path(d, "spec", "outputs", "T-14-1-1.yml")
  o <- tfl_read_output(f)
  o2 <- o
  o2$id <- "T-OTHER"
  tfl_write_output(o2, file.path(d, "spec", "outputs", "T-OTHER.yml"))
  o$ard$analyses[[length(o$ard$analyses) + 1L]] <- c(yk_base, list(formats = list(mean = 1.5)))
  tfl_write_output(o, f)
  st <- tfl_read_study_spec(d)
  expect_gt(length(suppressMessages(tfl_ard_code(st, output_id = "T-OTHER", save = FALSE))), 1L)
  expect_error(suppressMessages(tfl_ard_code(st, output_id = "T-14-1-1", save = FALSE)), "formats")
})

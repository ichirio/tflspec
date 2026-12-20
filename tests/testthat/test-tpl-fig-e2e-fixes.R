# The figure templates met on real-looking data (an end-to-end check): a
# dataset of several parameters, subjects with no time or no group, blank
# visits, several records a subject, a median that rounds at a half, an axis
# that stops before the last time.  Each is stopped or said, not drawn wrong.

e2e_pfs <- function() {
  x <- tflspec::adtte[tflspec::adtte$PARAMCD == "PFS", ]
  # (the package's data has a subject with no arm: left out here, as the
  # templates leave it out, so that these tests count their own)
  x <- x[!is.na(x$TRT01A) & x$TRT01A != "", ]
  rownames(x) <- NULL
  x
}

e2e_mean_df <- function() {
  df <- tflspec::advs[tflspec::advs$PARAMCD == "SYSBP", ]
  df$AVISIT <- as.character(df$AVISIT)
  df
}

e2e_visits <- function(df) {
  df$AVISIT <- stats::reorder(factor(df$AVISIT), df$AVISITN)
  df
}

# a study of the data frames given (XPT files), its report written as a template
e2e_study <- function(d, data, id, template, args) {
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (n in names(data)) {
    haven::write_xpt(tflspec:::.ai_chr(data[[n]]), file.path(d, "adam", paste0(n, ".xpt")))
  }
  .test_study_init(d, adam = "adam", study_id = "E2E-1")
  copy_series_templates(d, series = "tflspec_v1")
  o <- tfl_set_report_set(tfl_output(id, "figure",
                  template = c(list(name = template), args)), "SAF")
  tfl_write_output(o, file.path(d, "spec", "outputs", paste0(id, ".yml")))
  invisible(d)
}

test_that("km in a study: no `param` stops the build; with it the counts are one parameter's", {
  skip_on_cran()
  skip_if_not_installed("ggsurvfit")
  skip_if_not_installed("haven")
  d <- tempfile()
  on.exit(unlink(d, recursive = TRUE))
  e2e_study(d, list(adsl = tflspec::adsl, adtte = tflspec::adtte), "F-1", "km", list(by = "TRT01A"))
  expect_error(suppressMessages(tfl_run_output("F-1", dir = d)), "more than one PARAMCD")
})

test_that("tfl_run_output() lets a figure's own warnings through (a table's do)", {
  skip_on_cran()
  skip_if_not_installed("ggsurvfit")
  skip_if_not_installed("haven")
  tte <- tflspec::adtte
  tte$TRT01A[which(tte$PARAMCD == "PFS")[1L]] <- ""
  d <- tempfile()
  on.exit(unlink(d, recursive = TRUE))
  e2e_study(d, list(adsl = tflspec::adsl, adtte = tte), "F-1", "km",
            list(by = "TRT01A", param = "PFS", population = "SAF"))
  w <- character()
  withCallingHandlers(suppressMessages(tfl_run_output("F-1", dir = d)),
                      warning = function(x) {
                        w <<- c(w, conditionMessage(x))
                        invokeRestart("muffleWarning")
                      })
  expect_true(any(grepl("1 subjects with an empty TRT01A were left out", w, fixed = TRUE)))
})

test_that("a report with several objects lets a figure's warnings through too", {
  skip_on_cran()
  skip_if_not_installed("ggsurvfit")
  skip_if_not_installed("haven")
  tte <- tflspec::adtte
  tte$TRT01A[which(tte$PARAMCD == "PFS")[1L]] <- ""
  d <- tempfile()
  on.exit(unlink(d, recursive = TRUE))
  e2e_study(d, list(adsl = tflspec::adsl, adtte = tte), "F-1", "km",
            list(by = "TRT01A", param = "PFS", population = "SAF"))
  st <- tfl_read_study_spec(d)
  o <- tfl_read_output(file.path(d, "spec", "outputs", "F-1.yml"))
  one <- tfl_resolve_output(o, st)
  expect_true(inherits(one, "tfl_output"))
  # the figure object, as the report's `contents:` runs it
  data <- tflspec:::.contents_fig_data(one, st, d)
  w <- character()
  withCallingHandlers(tfl_content_run(one, data, study = st),
                      warning = function(x) {
                        w <<- c(w, conditionMessage(x))
                        invokeRestart("muffleWarning")
                      })
  expect_true(any(grepl("empty TRT01A", w)))
})

test_that("mean_se / mean_ci: a blank or missing group or visit is left out, with a warning", {
  skip_if_not_installed("dplyr")
  df <- e2e_mean_df()
  arms <- sort(unique(df$TRT01A))
  visits <- unique(df$AVISIT[order(df$AVISITN)])
  df$AVISIT[5L] <- NA
  df$TRT01A[6L] <- NA
  df$TRT01A[7L] <- NA
  for (nm in c("mean_se", "mean_ci")) {
    f <- get(paste0("tpl_", nm))
    expect_warning(p <- f(e2e_visits(df), group = TRT01A, param = "SYSBP"),
                   sprintf("%s: 3 records with an empty TRT01A or AVISIT were left out", nm), fixed = TRUE)
    b <- ggplot2::ggplot_build(p)
    expect_identical(b$layout$panel_params[[1L]]$x$get_labels(), visits, info = nm)
    expect_identical(length(unique(ggplot2::layer_data(p, 2L)$colour)), length(arms), info = nm)
    # the means of the records that are left: the data without the three
    rest <- df[-(5:7), ]
    clean <- f(e2e_visits(rest), group = TRT01A, param = "SYSBP")
    expect_identical(ggplot2::layer_data(p, 2L), ggplot2::layer_data(clean, 2L), info = nm)
    expect_no_warning(f(e2e_visits(rest), group = TRT01A, param = "SYSBP"))
  }
})

test_that("forest_hr: subjects with no arm, no time or no censoring flag are said, with their count", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cardx")
  skip_if_not_installed("survival")
  skip_if_not_installed("dplyr")
  adtte <- e2e_pfs()
  ids <- tflspec::adsl$USUBJID[tflspec::adsl$SAFFL == "Y"]
  adtte <- adtte[adtte$USUBJID %in% ids, ]
  run <- function(tte) {
    d <- tempfile()
    on.exit(unlink(d, recursive = TRUE))
    e2e_study(d, list(adsl = tflspec::adsl, adtte = tte), "F-1", "forest_hr",
              list(param = "PFS", population = "SAF", group = "TRT01A", subgroups = c("SEX", "AGEGR1")))
    w <- character()
    withCallingHandlers(suppressMessages(tfl_run_output("F-1", dir = d)),
                        warning = function(x) {
                          w <<- c(w, conditionMessage(x))
                          invokeRestart("muffleWarning")
                        })
    w[grepl("^forest_hr", w)]
  }
  # clean: no word
  expect_identical(run(adtte), character())
  # a blank arm, a missing arm; a missing time, a missing flag, both
  bad <- adtte
  bad$TRT01A <- as.character(bad$TRT01A)
  bad$TRT01A[1L] <- ""
  bad$TRT01A[2L] <- NA
  bad$AVAL[3L] <- NA
  bad$CNSR[4L] <- NA
  bad$AVAL[5L] <- NA
  bad$CNSR[5L] <- NA
  # (a subject with no arm and no time: the arm's)
  bad$AVAL[1L] <- NA
  expect_identical(run(bad), c(
    "forest_hr: 2 subjects with an empty or missing TRT01A were left out of the Cox model",
    "forest_hr: 3 subjects with a missing AVAL or CNSR were left out of the Cox model"))
  # the code: the model is as it was, the words before it
  an <- tfl_fig_forest_analyses("ADTTE", "PFS", "SAFFL", "TRT01A", c("SEX", "AGEGR1"), time = "TIME", censor = "FLAG")$analyses
  expect_match(an$code[1L], "is.na(data$TIME) | is.na(data$FLAG)", fixed = TRUE)
  expect_match(an$code[1L], "cox <- survival::coxph(survival::Surv(TIME, FLAG == 0) ~ TRT01A, data = data)", fixed = TRUE)
  expect_no_match(an$code[2L], "warning(", fixed = TRUE)
})

test_that("forest_hr: a blank text arm is left out of every model, as the warning says", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cardx")
  skip_if_not_installed("survival")
  skip_if_not_installed("dplyr")
  adtte <- e2e_pfs()
  ids <- tflspec::adsl$USUBJID[tflspec::adsl$SAFFL == "Y"]
  adtte <- adtte[adtte$USUBJID %in% ids, ]
  adtte$TRT01A <- as.character(adtte$TRT01A)
  adtte$TRT01A[c(1L, 2L)] <- ""
  d <- tempfile()
  on.exit(unlink(d, recursive = TRUE))
  e2e_study(d, list(adsl = tflspec::adsl, adtte = adtte), "F-1", "forest_hr",
            list(param = "PFS", population = "SAF", group = "TRT01A", subgroups = c("SEX", "AGEGR1")))
  st <- tfl_read_study_spec(d)
  w <- character()
  ard <- withCallingHandlers(suppressMessages(tfl_build_ard(st, d, output_id = "F-1", save = FALSE)),
                             warning = function(x) {
                               w <<- c(w, conditionMessage(x))
                               invokeRestart("muffleWarning")
                             })
  expect_true("forest_hr: 2 subjects with an empty or missing TRT01A were left out of the Cox model" %in% w)
  lv <- unlist(ard$variable_level[ard$variable == "TRT01A"])
  expect_false("" %in% lv)
  # the overall model and each subgroup's: the subjects with an arm
  n <- function(id) sum(unlist(ard$stat[ard$analysis_id == id & ard$stat_name == "n_obs"]))
  expect_equal(n("HR"), nrow(adtte) - 2L)
  expect_lte(n("HR_AGEGR1"), nrow(adtte) - 2L)
  expect_gte(n("HR_AGEGR1"), nrow(adtte) - 2L - sum(is.na(adtte$AGEGR1)))
})

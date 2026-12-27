# t_response (SR1472): a RECIST category among the responders that nobody has counts 0, by the
# data; any other value that is not there stops the report.  The package's fictional adsl
# and adrs, the best overall response rewritten.

rz_study <- function(change, env = parent.frame()) {
  d <- file.path(withr::local_tempdir(.local_envir = env), "s")
  suppressMessages(tplfig_study(d, c("adsl", "adrs"), id = "RZ-1"))
  arm <- NULL
  for (n in c("adsl", "adrs")) {
    f <- list.files(d, paste0("^", n, "[.]xpt$"), recursive = TRUE, full.names = TRUE)
    x <- as.data.frame(haven::read_xpt(f))
    if (n == "adsl") arm <- stats::setNames(as.character(x$TRT01P), x$USUBJID)
    else x$AVALC[x$PARAMCD %in% "BOR"] <- change(x$AVALC[x$PARAMCD %in% "BOR"], arm[x$USUBJID[x$PARAMCD %in% "BOR"]])
    suppressWarnings(haven::write_xpt(x, f, version = 5))
  }
  suppressMessages(copy_series_templates(d, "tflspec_v1/t_response"))
  d
}
rz_run <- function(d, ..., codelist = NULL, say = NULL) {
  f <- file.path(d, "spec", "outputs", "R-1.yml")
  writeLines(c("id: R-1", "kind: table", "label: Response",
               if (length(codelist)) c("codelists:", "  AVALC:", paste0("    - {value: ", codelist, "}")),
               "template:", "  name: tflspec_v1/t_response", "  param: BOR", "  by: TRT01P", "  population: ITT",
               "  ref_group: Control", paste0("  ", c(...))), f)
  st <- tfl_read_study_spec(d)
  a <- suppressWarnings(withCallingHandlers(tfl_build_ard(st, dir = d, output_id = "R-1", save = FALSE),
    message = function(m) {
      if (!is.null(say)) say$text <- c(say$text, conditionMessage(m))
      invokeRestart("muffleMessage")
    }))
  o <- tfl_resolve_output(tfl_read_output(f), st)
  p <- tfl_content_run(o, a[setdiff(names(a), c("output_id", "population_id"))], study = st)
  t <- as.data.frame(suppressMessages(rtfreporter::plan_apply(p, "table")))
  rownames(t) <- make.unique(as.character(t$label))
  t[c("Control", "Drug X")]
}
rz_stop <- function(...) tryCatch({
  rz_run(...)
  "no stop"
}, error = conditionMessage)
rz_all <- "stats: [rate, diff, odds_ratio, pvalue]"
rz_no_cr <- function(x, arm) ifelse(x == "CR", "PR", x)
rz_nobody <- function(x, arm) ifelse(x %in% c("CR", "PR"), "PD", ifelse(x == "NE", "SD", x))

test_that("SR1472: a category nobody has counts 0: no CR, and nobody responded at all", {
  skip_if_not_installed("cardx")
  skip_if_not_installed("haven")
  # PR and no CR: the table of PR alone
  d <- rz_study(rz_no_cr)
  t <- rz_run(d, rz_all)
  expect_identical(t, rz_run(d, rz_all, "responders: [PR]"))
  expect_match(t["Responders, n (%)", "Drug X"], "^[1-9]")
  # nobody responded: 0 with its exact interval
  t <- rz_run(rz_study(rz_nobody), rz_all)
  expect_identical(unname(unlist(t["Responders, n (%)", ])), c("0", "0"))
  up <- vapply(c(78L, 82L), function(n) 100 * stats::binom.test(0L, n)$conf.int[2L], 0)
  expect_identical(unname(unlist(t["95% CI", ])), sprintf("(0.0, %.1f)", up))
  # the difference is 0 with its method's interval; no odds ratio and no test can be made
  expect_match(t["Difference, % (95% CI)", "Drug X"], "^ *0[.]0 [(]-")
  expect_identical(trimws(unlist(t[c("Odds ratio (95% CI)", "p-value"), "Drug X"])), c("NE", "NE"))
})

test_that("SR1472: one arm with no responder", {
  skip_if_not_installed("cardx")
  skip_if_not_installed("haven")
  t <- rz_run(rz_study(function(x, arm) ifelse(arm == "Control", "PD", x)), rz_all)
  expect_identical(t["Responders, n (%)", "Control"], "0")
  expect_match(t["Responders, n (%)", "Drug X"], "^[1-9]")
  expect_identical(trimws(t["Odds ratio (95% CI)", "Drug X"]), "NE")
  expect_match(t["p-value", "Drug X"], "[0-9]")
})

test_that("SR1472: a value of no scale stops as before, and so does RECIST's where the data have other words", {
  skip_if_not_installed("cardx")
  skip_if_not_installed("haven")
  words <- suppressWarnings(rz_study(function(x, arm) unname(c(CR = "Complete Response", PR = "Partial Response", SD = "Stable Disease",
                                              PD = "Progressive Disease", NE = "Not Evaluable")[x])))
  expect_match(rz_stop(words), "CR, PR is not a value of AVALC", fixed = TRUE)
  d <- rz_study(rz_no_cr)
  expect_match(rz_stop(d, "responders: [CR, Pr]"), "`responders`: Pr is not a value of AVALC; its values are NE, PD, PR, SD.",
               fixed = TRUE)
  # a code list that names the category: 0, its row among the categories, as before
  t <- rz_run(d, "stats: [rate, categories]", codelist = c("CR", "PR", "SD", "PD", "NE"))
  expect_identical(t["CR", "Drug X"], "0")
  # the check that builds the report says what the run says
  says <- function(...) {
    stop <- rz_stop(...)
    p <- suppressWarnings(suppressMessages(tfl_check_spec(..1, "R-1", build = TRUE)))
    p <- p$message[p$level %in% "error"]
    if (length(p)) expect_true(endsWith(p, stop)) else expect_identical(stop, "no stop")
    length(p)
  }
  expect_identical(says(d), 0L)
  expect_identical(says(d, "responders: [CR, Pr]"), 1L)
  expect_identical(says(words), 1L)
})

# SR1550: a responder that counts 0 while the data have the category spelled another way stops,
# naming both; other values that are no category are said, not counted
rz_map <- function(...) {
  m <- c(...)
  function(x, arm) { y <- unname(m[x]); ifelse(is.na(y), x, y) }
}
rz_say <- function(d, ...) {
  say <- new.env()
  t <- rz_run(d, rz_all, ..., say = say)
  list(table = t, text = say$text)
}

test_that("SR1550: a category in another spelling stops, naming both", {
  skip_if_not_installed("cardx")
  skip_if_not_installed("haven")
  # Pr, SD, PD
  e <- rz_stop(rz_study(rz_map(CR = "SD", PR = "Pr", NE = "PD")), rz_all)
  expect_match(e, "`responders`: CR, PR is not a value of AVALC, but the data have \"Pr\" (PR): a category spelled another way.", fixed = TRUE)
  expect_match(e, "write the value as the data have it in `responders`", fixed = TRUE)
  expect_match(e, "Its values are \"PD\", \"Pr\", \"SD\".", fixed = TRUE)
  # a blank in front
  expect_match(rz_stop(rz_study(rz_map(CR = "SD", PR = " PR", NE = "PD")), rz_all), "but the data have \" PR\" (PR)", fixed = TRUE)
  # the long name, with SD
  expect_match(rz_stop(rz_study(rz_map(CR = "SD", PR = "Partial Response", PD = "SD", NE = "SD")), rz_all),
               "but the data have \"Partial Response\" (PR)", fixed = TRUE)
  # the long name of a category that is no responder
  expect_match(rz_stop(rz_study(rz_map(SD = "Stable Disease", CR = "PD", PR = "PD", NE = "PD")), rz_all),
               "but the data have \"Stable Disease\" (SD)", fixed = TRUE)
  # CR and SD, no PR, but Pr
  expect_match(rz_stop(rz_study(rz_map(PR = "Pr", PD = "SD", NE = "SD")), rz_all), "PR is not a value of AVALC, but the data have \"Pr\" (PR)", fixed = TRUE)
  # the report's own responders: the value as written counts them
  d <- rz_study(rz_map(CR = "SD", PR = "Pr", NE = "PD"))
  expect_match(rz_run(d, rz_all, "responders: [Pr]")["Responders, n (%)", "Drug X"], "^[1-9]")
  # the check that builds the report says what the run says
  d2 <- rz_study(rz_map(CR = "SD", PR = "Pr", NE = "PD"))
  stop <- rz_stop(d2, rz_all)
  p <- suppressWarnings(suppressMessages(tfl_check_spec(d2, "R-1", build = TRUE)))
  p <- p$message[p$level %in% "error"]
  expect_length(p, 1L)
  expect_true(endsWith(p, stop))
})

test_that("SR1550: other values of no category count 0 with a message; none when every responder is there", {
  skip_if_not_installed("cardx")
  skip_if_not_installed("haven")
  for (v in c("cPR", "PR confirmed")) {
    r <- rz_say(rz_study(rz_map(CR = "SD", PR = v, NE = "SD")))
    expect_identical(r$table["Responders, n (%)", "Drug X"], "0")
    expect_length(r$text, 1L)
    expect_match(r$text, v, fixed = TRUE)
    expect_match(r$text, "not counted as responders", fixed = TRUE)
  }
  r <- rz_say(rz_study(rz_map(CR = "NON-CR/NON-PD", PR = "NON-CR/NON-PD", SD = "PD", NE = "PD")))
  expect_identical(r$table["Responders, n (%)", "Control"], "0")
  expect_match(r$text, "NON-CR/NON-PD", fixed = TRUE)
  # PR and SD, no CR: a number and no word
  r <- rz_say(rz_study(rz_no_cr))
  expect_match(r$table["Responders, n (%)", "Drug X"], "^[1-9]")
  expect_null(r$text)
  # CR and PR both there, and NON-CR/NON-PD: no word
  r <- rz_say(rz_study(rz_map(NE = "NON-CR/NON-PD")))
  expect_null(r$text)
})

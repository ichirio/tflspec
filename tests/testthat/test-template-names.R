# A template names its objects; a report does not rename them (spec 5-2-1-7, SR1538),
# the unknown names of a template's cards (spec 1-8-2-1, SR1536), an unused param (1-8-2-2, SR1537).

tn_report <- function(root, nm = "t_summary") {
  d <- ep_study(root)
  st <- suppressMessages(tfl_read_study_spec(d))
  f <- file.path(d, "spec", "outputs", paste0("X-", nm, ".yml"))
  tfl_write_output(ep_with_rows(tfl_report_params(tfl_read_output(f), st, "full")), f)
  list(st = st, o = tfl_read_output(f))
}

test_that("a report row of a template item's id with another name stops, and says how to mend it (SR1538)", {
  skip_on_cran()
  x <- tn_report(withr::local_tempdir())
  x$o$ard$analyses <- c(x$o$ard$analyses, list(list(id = "BIGN", name = "my_ard")))
  e <- expect_error(tfl_resolve_output(x$o, x$st), "analysis BIGN is the template's")
  expect_match(conditionMessage(e), "remove `name: my_ard`, or give your own card another id", fixed = TRUE)
  expect_match(conditionMessage(e), x$o$id, fixed = TRUE)
})

test_that("a report's own item keeps any name, and a row of a template item's id without one is merged (SR1538)", {
  skip_on_cran()
  x <- tn_report(withr::local_tempdir())
  own <- x$o
  own$ard$analyses <- c(own$ard$analyses, list(list(id = "MINE", name = "my_ard", method = "categorical",
                                                    data = "adsl_sub", variables = "SEX")))
  r <- tfl_resolve_output(own, x$st)
  expect_true("my_ard" %in% vapply(r$ard$analyses, function(a) a$name %||% "", ""))
  lab <- x$o
  lab$ard$analyses <- c(lab$ard$analyses, list(list(id = "BIGN", label = "Subjects")))
  r <- tfl_resolve_output(lab, x$st)
  expect_identical(r$ard$analyses[[1L]]$label, "Subjects")
})

test_that("a template report's stage results are the template's names; a code report's rename stays (SR1538)", {
  skip_on_cran()
  x <- tn_report(withr::local_tempdir())
  ob <- tfl_output_objects(x$o)
  res <- ob[ob$where %in% c("analysis", "content") & is.na(ob$id), , drop = FALSE]
  expect_true(nrow(res) > 0L)
  expect_false(any(res$changeable))
  expect_error(tfl_output_rename(x$o, "ard", "my_ard"), "the template's name: the report cannot change it")
  code <- tfl_output("F-1", "figure", template = NULL, content = list(
    tfl_plot("km", list(tfl_item("ggsurvfit", list(x = "fit")))),
    tfl_plot("risk", list(tfl_item("tfl_risk_panel", list(fit = "fit")))),
    tfl_item("wrap_plots", list(plots = list("km", "risk")))))
  r <- tfl_output_rename(code, "km", "km_os")
  expect_identical(r$content[[3L]]$args$plots[[1L]], "km_os")
})

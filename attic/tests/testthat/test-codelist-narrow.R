# Moved out of tests/testthat/test-codelist-narrow.R (attic).

test_that("a code-listed demog table: the ARD holds F, the table shows Female (plan_labels)", {
  skip_on_cran()
  skip_if_not_installed("cards")
  skip_if_not_installed("rtfreporter")
  saf <- as.data.frame(tflspec::adsl[tflspec::adsl$SAFFL == "Y", ])
  saf$SEX <- as.character(saf$SEX)
  ard <- cards::bind_ard(
    cards::ard_tabulate(saf, variables = TRT01A),
    cards::ard_summary(saf, by = TRT01A, variables = AGE),
    cards::ard_tabulate(saf, by = TRT01A, variables = SEX))
  expect_true("F" %in% unlist(ard$variable_level))
  expect_false("Female" %in% unlist(ard$variable_level))
  cl <- list(SEX = c(F = "Female", M = "Male"))
  plan <- suppressMessages(tfl_tpl(ard, "demog", population = "SAF", by = "TRT01A",
                                   continuous = "AGE", categorical = "SEX",
                                   count_cell = "{n} ({p})", codelists = cl))
  tb <- suppressMessages(rtfreporter::plan_apply(plan, "table"))
  lab <- as.character(tb$label)
  expect_true(all(c("Female", "Male") %in% lab))
  expect_false(any(c("F", "M") %in% lab))
  # the same from the report's code lists as the YAML holds them, and the items
  rows <- list(SEX = list(list(value = "F", label = "Female"), list(value = "M", label = "Male")))
  x <- tfl_template_expand("demog", list(population = "SAF", by = "TRT01A", continuous = "AGE",
                                         categorical = "SEX"), codelists = rows)
  pl <- Filter(function(it) it$fn == "plan_labels", x$content)
  expect_length(pl, 1L)
  expect_identical(pl[[1L]]$args$SEX, c(F = "Female", M = "Male"))
  # the report's own text for a code wins; the rest of the list is added
  own <- tfl_template_expand("demog", list(population = "SAF", by = "TRT01A", continuous = "AGE",
                                           categorical = "SEX", labels = c(SEX = "Sex")),
                             codelists = rows)
  pl <- Filter(function(it) it$fn == "plan_labels", own$content)
  expect_length(pl, 1L)
  expect_identical(unname(pl[[1L]]$args$variable[["SEX"]]), "Sex")
  expect_identical(pl[[1L]]$args$SEX, c(F = "Female", M = "Male"))
})

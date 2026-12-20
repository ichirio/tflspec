# Moved out of tests/testthat/test-header-n-sources.R (attic).

test_that("stat_block, on the report's own ARD: the ORR and its population", {
  hn_skip()
  adsl <- tflspec::adsl[tflspec::adsl$ITTFL == "Y", ]
  bor <- tflspec::adrs[tflspec::adrs$PARAMCD == "BOR" & tflspec::adrs$USUBJID %in% adsl$USUBJID, ]
  bor$RESP <- factor(ifelse(bor$AVALC %in% c("CR", "PR"), "Y", "N"), levels = c("Y", "N"))
  ard <- cards::bind_ard(
    cards::ard_tabulate(adsl, variables = "TRT01P"),
    cards::ard_strata(bor, .by = TRT01P, .f = function(.x) {
      cardx::ard_categorical_ci(.x, variables = RESP, value = RESP ~ "Y")
    }))
  p <- tfl_tpl(ard, "stat_block", variable = "RESP", by = "TRT01P",
               cells = list(N = "{N}", "ORR (%)" = "{n} ({estimate:.1f%})"))
  expect_no_error(suppressWarnings(suppressMessages(rtfreporter::plan_apply(p))))
})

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

test_that("every table template, as its example: no two counts for one column", {
  hn_skip()
  for (tpl in c("ae_disc_soc_pt", "ae_eair", "ae_max_grade", "ae_overview", "ae_pt_freq",
                "ae_ser_soc_pt", "ae_soc_pt", "ancova", "demog", "disposition",
                "hierarchical", "lab_abnormal", "lab_shift", "orr", "param_change", "shift",
                "stf_t02_demog", "summary")) {
    hn_expect_ok(tpl)
  }
})

test_that("total = TRUE: the Total column adds no count", {
  hn_skip()
  for (tpl in c("demog", "summary", "hierarchical", "ae_soc_pt")) {
    hn_expect_ok(tpl, total = TRUE, label = paste(tpl, "total"))
  }
  hn_expect_ok("stf_t02_demog", total = FALSE, label = "stf_t02_demog total = FALSE")
})

test_that("subset: the same subjects in every analysis", {
  hn_skip()
  for (tpl in c("demog", "shift")) {
    hn_expect_ok(tpl, subset = "SEX == \"F\"", label = paste(tpl, "subset"))
  }
})

test_that("header_n: each source the template offers", {
  hn_skip()
  for (h in c("set", "none")) {
    hn_expect_ok("ae_soc_pt", header_n = h, label = paste("ae_soc_pt header_n", h))
  }
  hn_expect_ok("hierarchical", header_n = "none", label = "hierarchical header_n none")
  for (h in c("tested", "none")) {
    hn_expect_ok("lab_shift", header_n = h, label = paste("lab_shift header_n", h))
  }
  hn_expect_ok("ae_overview", header_n = "denominator", label = "ae_overview header_n denominator")
  hn_expect_ok("orr", header_n = "denominator", label = "orr header_n denominator")
})

test_that("denominator: a number, named numbers, \"data\", another analysis set", {
  hn_skip()
  named <- c("Drug X" = 60, Control = 55)
  hn_expect_ok("ae_soc_pt", denominator = 60, label = "ae_soc_pt denominator number")
  hn_expect_ok("ae_soc_pt", denominator = named, label = "ae_soc_pt denominator named")
  hn_expect_ok("ae_soc_pt", denominator = "data", label = "ae_soc_pt denominator data")
  hn_expect_ok("ae_soc_pt", denominator = "adsl_itt", label = "ae_soc_pt denominator adsl_itt")
  hn_expect_ok("ae_soc_pt", denominator = "data", header_n = "tested",
               label = "ae_soc_pt denominator data, header_n tested")
  hn_expect_ok("ae_soc_pt", denominator = "data", total = TRUE,
               label = "ae_soc_pt denominator data, total")
  hn_expect_ok("ae_pt_freq", denominator = named, label = "ae_pt_freq denominator named")
  hn_expect_ok("ae_max_grade", denominator = "data", label = "ae_max_grade denominator data")
  # one number with total = TRUE stops (D2b); named numbers sum to the Total
  hn_expect_ok("ae_ser_soc_pt", denominator = named, total = TRUE,
               label = "ae_ser_soc_pt denominator named, total")
  hn_expect_ok("hierarchical", denominator = "data", label = "hierarchical denominator data")
})

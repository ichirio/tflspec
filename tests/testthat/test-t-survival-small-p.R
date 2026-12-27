# A log-rank p-value below the last decimal is printed as "<0.0001" (and "<0.01" with 2 decimals), on the cell as
# it is printed, the way t_response and f_km print it; a p-value above it is its number.  (The review of the numbers,
# part 1.)

ts_small_p <- function(dec, slower = TRUE) {
  d <- ts_study()
  adtte <- haven::read_xpt(file.path(d, "adam", "adtte.xpt"))
  # (Drug X lives ten times as long: a p-value far below 0.0001)
  if (slower) adtte$AVAL[adtte$TRT01P == "Drug X"] <- adtte$AVAL[adtte$TRT01P == "Drug X"] * 10
  # (no difference between the groups: the same kind of times for both, a p-value far above 0.01)
  if (!slower) {
    set.seed(11)
    adtte$AVAL <- stats::rexp(nrow(adtte), 0.1)
  }
  haven::write_xpt(adtte, file.path(d, "adam", "adtte.xpt"))
  ts_report(d, "T-SP", c("param: PFS", "by: TRT01P", "population: ITT", "ref_group: Control", "stats: [hr, pvalue]",
                         paste0("formats: {pvalue: ", dec, "}")))
  r <- ts_build(d, "T-SP")[[1L]]
  tab <- as.data.frame(rtfreporter::plan_apply(r$plan, "table"))
  list(p = ts_stat(r$ard, "LOGRANK", "Drug X", "p.value"), cell = trimws(tab[["Drug X"]][tab$label == "p-value"]))
}

test_that("SR1488 a small log-rank p-value is printed as <0.0001, and as <0.01 with two decimals", {
  skip_if_not_installed("haven")
  for (x in list(list(4, "<0.0001"), list(2, "<0.01"))) {
    r <- ts_small_p(x[[1L]])
    expect_lt(r$p, 10^-x[[1L]])
    expect_identical(r$cell, x[[2L]], info = x[[1L]])
  }
})

test_that("SR1488 a p-value that the decimals can show is printed as its number", {
  skip_if_not_installed("haven")
  r <- ts_small_p(4, slower = FALSE)
  expect_gte(r$p, 10^-4)
  expect_identical(r$cell, sprintf("%.4f", r$p))
  r2 <- ts_small_p(2, slower = FALSE)
  expect_identical(r2$cell, sprintf("%.2f", r2$p))
})

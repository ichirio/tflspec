# Moved out of tests/testthat/test-template-subset-n.R (attic).

test_that("denominator = \"data\": the records' subjects, within the subset", {
  sn_skip()
  s <- sn_study(withr::local_tempdir())
  sub <- "PART == \"Part 1\""
  for (form in list(ae_soc_args, hierarchical = function(...) list(...), ae_ser_args, ae_disc_args)) {
    tpl <- "hierarchical"
    a <- form(population = "SAF", subset = sub, denominator = "data")
    a$hierarchy <- c("AEBODSYS", "AEDECOD")
    # (the records, narrowed to the subset, one row a subject, are the denominator)
    x <- tfl_template_expand(tpl, a)
    expect_identical(x$ard$analyses[[1L]]$denominator, sub("_sub$", "_den", x$ard$analysis_data[[2L]]$id))
    expect_match(x$ard$analysis_data[[3L]]$code, "dplyr::distinct(adae_sub, USUBJID, TRT01A)", fixed = TRUE)
    expect_identical(as.character(x$ard$analysis_data[[1L]]$where), sub)
  }
  # the header N of the TEAE table (hierarchical): Part 1's subjects with a record kept
  x <- sn_rtf(s$dir, "T-N2", "hierarchical", ae_soc_args(population = "SAF", subset = sub,
                                                where = "TRTEMFL == \"Y\"", denominator = "data"))
  ae <- tflspec::adae
  p1 <- s$adsl$USUBJID[s$adsl$SAFFL == "Y" & s$adsl$PART == "Part 1"]
  ae <- ae[ae$TRTEMFL == "Y" & ae$USUBJID %in% p1, ]
  n <- tapply(ae$USUBJID, ae$TRT01A, function(u) length(unique(u)))
  expect_identical(sn_n(x, names(n)), as.integer(n))
  # the default: the subset's subjects, record or none
  y <- sn_rtf(s$dir, "T-N2", "hierarchical", ae_soc_args(population = "SAF", subset = sub))
  m <- table(s$adsl$TRT01A[s$adsl$USUBJID %in% p1])
  expect_identical(sn_n(y, names(m)), as.integer(m))
})

test_that("pk_conc with subset builds; BLQ is printed for a BLQ record only; one `by` has a heading", {
  sn_skip()
  s <- sn_study(withr::local_tempdir())
  sub <- "PART == \"Part 1\""
  pc <- pk_adpc(s$adsl)
  p1 <- s$adsl$USUBJID[s$adsl$PART == "Part 1"]
  x <- sn_rtf(s$dir, "T-N5", "pk_conc", list(population = "SAF", subset = sub,
                                             blq = "BLQFL == \"Y\""))
  # (the BLQ records of Part 1's subjects print BLQ; a time point with no
  # record, or a value missing and not BLQ, prints nothing)
  want <- sum(pc$BLQFL == "Y" & pc$USUBJID %in% p1)
  expect_identical(lengths(regmatches(x, gregexpr("BLQ", x))), want)
  expect_false(any(grepl(pc$USUBJID[!pc$USUBJID %in% p1][1L], x, fixed = TRUE)))
  # one by variable: the default heading, and the variable's own name
  for (h in list(NULL, "{TRT01A}")) {
    a <- list(population = "SAF", by = "TRT01A", blq = "BLQFL == \"Y\"")
    if (!is.null(h)) a$heading <- h
    y <- sn_rtf(s$dir, "T-N6", "pk_conc", a)
    expect_match(y, "Control|Drug X")
  }
  e <- tfl_template_expand("pk_conc", list(population = "SAF", blq = "BLQFL == \"Y\""))
  expect_identical(as.character(e$ard$analysis_data[[2L]]$derive),
                   "ATPT = reorder_by(ATPT, ATPTN) | AVAL = ifelse((BLQFL == \"Y\") %in% TRUE, -Inf, AVAL)")
})

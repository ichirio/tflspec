# tflspec#1462 point 7: the any row of a hierarchy ("Subjects with at least
# one event") counts a subject whose only record has no term (SR0752).

op_env <- function() {
  e <- new.env()
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = e)
  e
}

any_n <- function(ard) {
  ov <- ard[ard$variable %in% "..ard_hierarchical_overall.." & ard$stat_name == "n", ]
  n <- vapply(ov$stat, function(z) z[[1L]], 0)
  # (by arm: the group1 level; worst adds a level in group2: the sum is the arm's)
  tapply(n, vapply(ov$group1_level, function(z) as.character(z[[1L]]), ""), sum)
}

test_that("SR0752 the any row counts a subject whose only record has no term", {
  skip_if_not_installed("cards")
  e <- op_env()
  ae <- data.frame(USUBJID = c("S1", "S2", "S3", "S4"), TRT = c("A", "A", "B", "B"),
                   SOC = c("X", NA, "X", "Y"), PT = c("x1", NA, "x1", "y1"),
                   stringsAsFactors = FALSE)
  den <- data.frame(USUBJID = paste0("S", 1:5), TRT = c("A", "A", "B", "B", "B"),
                    stringsAsFactors = FALSE)
  ard <- e$ard_hierarchical_or_none(ae, by = "TRT", variables = c("SOC", "PT"), id = "USUBJID",
                                    denominator = den, over_variables = TRUE)
  n <- any_n(ard)
  # arm A: S1 and S2 (S2's term is missing); arm B: S3, S4
  expect_identical(unname(n[["A"]]), 2)
  expect_identical(unname(n[["B"]]), 2)
  # the SOC rows are as cards gives them: S2 is in none
  soc <- ard[ard$variable %in% "SOC" & ard$stat_name == "n", ]
  expect_identical(sum(vapply(soc$stat, function(z) z[[1L]], 0)), 3)
})

test_that("the worst-grade any row counts such a subject too", {
  skip_if_not_installed("cards")
  e <- op_env()
  ae <- data.frame(USUBJID = c("S1", "S2", "S3", "S4"), TRT = c("A", "A", "B", "B"),
                   SOC = c("X", NA, "X", "Y"), PT = c("x1", NA, "x1", "y1"),
                   SEV = factor(c("MILD", "SEVERE", "MILD", "MILD"), levels = c("MILD", "SEVERE")),
                   stringsAsFactors = FALSE)
  den <- data.frame(USUBJID = paste0("S", 1:5), TRT = c("A", "A", "B", "B", "B"),
                    stringsAsFactors = FALSE)
  ard <- e$ard_hierarchical_worst(ae, by = TRT, variables = c(SOC, PT), worst = SEV,
                                  id = USUBJID, denominator = den, over_variables = TRUE)
  n <- any_n(ard)
  expect_identical(unname(n[["A"]]), 2)
  expect_identical(unname(n[["B"]]), 2)
})

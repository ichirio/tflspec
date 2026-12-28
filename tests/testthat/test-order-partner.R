# tflspec#1462 point 6: a variable a report shows as rows, columns or pages
# (its by, strata, variables) is put in the order of its numeric partner
# (AVISIT by AVISITN) when it has no code list: a step of the analysis data,
# after the report's own derive, so the data the user's code sees stay text.

op_env <- function() {
  e <- new.env()
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = e)
  e
}

op_bv <- function(extra = character()) {
  c("id: T-1", "kind: table", "label: Vital signs by visit",
    "template:", "  name: tflspec_v1/t_by_visit", "  population: SAF", "  from: ADVS",
    "  param: [SYSBP]", "  by: [TRT01A]", extra)
}

test_that("order_levels(one_to_one = TRUE): the named variables in their partner's order; others as they are", {
  e <- op_env()
  d <- data.frame(AVISIT = c("Week 4", "Baseline", "Week 12", "Week 8", "Week 4"),
                  AVISITN = c(4, 0, 12, 8, 4),
                  PARAM = c("ALT", "AST", "ALT", "AST", "ALT"), PARAMN = c(2, 1, 2, 1, 2),
                  stringsAsFactors = FALSE)
  r <- e$order_levels(d, "AVISIT", one_to_one = TRUE)
  expect_identical(levels(r$AVISIT), c("Baseline", "Week 4", "Week 8", "Week 12"))
  # not named: as it is (the order belongs where the variable is used)
  expect_identical(r$PARAM, d$PARAM)
  # a text made by a derive has no partner: as it is
  d$SEV2 <- d$PARAM
  expect_identical(e$order_levels(d, "SEV2", one_to_one = TRUE)$SEV2, d$SEV2)
})

test_that("a partner that is not one to one leaves the order and says so", {
  e <- op_env()
  d <- data.frame(AVISIT = c("Week 4", "Baseline", "Week 12", "Week 8"),
                  AVISITN = c(4, 0, 4, 8), stringsAsFactors = FALSE)
  expect_message(r <- e$order_levels(d, "AVISIT", one_to_one = TRUE),
                 "AVISIT is not put in the order of AVISITN")
  expect_identical(r$AVISIT, d$AVISIT)
  d$AVISITN <- c(4, 0, 12, NA)
  expect_message(r <- e$order_levels(d, "AVISIT", one_to_one = TRUE), "not one number")
  expect_identical(r$AVISIT, d$AVISIT)
  d$AVISITN <- c(4, 0, 12, 12)
  expect_message(e$order_levels(d, "AVISIT", one_to_one = TRUE), "not one number")
})

test_that("the program orders the visits after the derive, only where the report shows them", {
  skip_if_not_installed("haven")
  d <- withr::local_tempdir()
  bds_study(d)
  f <- file.path(d, "spec", "outputs", "T-1.yml")
  writeLines(op_bv(c("data:", "  - id: rec_sub", "    derive: !r 'AVISIT = sub(\"CYCLE \", \"C\", AVISIT)'")), f)
  st <- tfl_read_study_spec(d)
  tfl_write_output(tfl_template_to_spec(tfl_read_output(f), st), f)
  code <- suppressMessages(tfl_ard_code(tfl_read_study_spec(d), output_id = "T-1", save = FALSE, part = "all"))
  txt <- paste(code, collapse = "\n")
  step <- regmatches(txt, regexpr("[|]>\n  order_levels\\(c\\([^)]*\\), one_to_one = TRUE\\)", txt))
  expect_length(step, 1L)
  expect_match(step, "AVISIT", fixed = TRUE)
  # the values it analyses (AVAL) are not categories: not named
  expect_false(grepl("AVAL", step, fixed = TRUE))
  # the report's derive comes first
  derive_at <- regexpr("mutate(AVISIT = ", txt, fixed = TRUE)
  expect_gt(derive_at, 0L)
  expect_gt(regexpr(step, txt, fixed = TRUE), derive_at)
})

test_that("the data check names a partner that is not one to one, for a variable the report shows", {
  skip_if_not_installed("haven")
  d <- withr::local_tempdir()
  bds_study(d)
  vs <- tflspec:::.ai_chr(bds_advs())
  vs$AVISITN[vs$AVISIT == "CYCLE 3 DAY 1"] <- vs$AVISITN[vs$AVISIT == "CYCLE 2 DAY 1"][1L]
  vs$PARAMN <- 1
  haven::write_xpt(vs, file.path(d, "adam", "advs.xpt"))
  f <- file.path(d, "spec", "outputs", "T-1.yml")
  writeLines(op_bv(), f)
  ck <- suppressMessages(suppressWarnings(tfl_check_spec(d)))
  row <- ck[ck$item == "data ADVS AVISIT", , drop = FALSE]
  expect_identical(nrow(row), 1L)
  expect_identical(row$level, "warning")
  expect_match(row$message, "not one to one", fixed = TRUE)
  # PARAM is in the data with its partner not one to one, but the report does not show it
  expect_identical(sum(ck$item == "data ADVS PARAM"), 0L)
})

test_that("the data check is quiet for one value with no number, and says it for two values with a missing number", {
  skip_if_not_installed("haven")
  d <- withr::local_tempdir()
  bds_study(d)
  vs <- tflspec:::.ai_chr(bds_advs())
  f <- file.path(d, "spec", "outputs", "T-1.yml")
  writeLines(op_bv(), f)
  one <- vs
  one$AVISIT <- "OVERALL"
  one$AVISITN <- NA_real_
  haven::write_xpt(one, file.path(d, "adam", "advs.xpt"))
  ck <- suppressMessages(suppressWarnings(tfl_check_spec(d)))
  expect_identical(sum(ck$item == "data ADVS AVISIT"), 0L)
  two <- vs
  two$AVISIT <- ifelse(seq_len(nrow(two)) %% 2L == 0L, "OVERALL", "LAST")
  two$AVISITN <- ifelse(two$AVISIT == "OVERALL", NA_real_, 1)
  haven::write_xpt(two, file.path(d, "adam", "advs.xpt"))
  ck <- suppressMessages(suppressWarnings(tfl_check_spec(d)))
  row <- ck[ck$item == "data ADVS AVISIT", , drop = FALSE]
  expect_identical(nrow(row), 1L)
  expect_match(row$message, "a value has no number", fixed = TRUE)
})

# a report of its own: ADVS made by `then` (a relabelled visit), shown by it and by AVISIT
op_then <- function(then = TRUE, arrange = FALSE) {
  c("spec_version: 3", "id: T-9", "kind: table", "label: SYSBP by visit label",
    "template:", "  name: [tflspec_v1/page_standard, tflspec_v1/style_table]",
    "data:", "  - id: adsl_saf", "    from: ADSL", "    population: SAF",
    "  - id: advs_saf", "    from: ADVS", "    subjects_in: adsl_saf",
    "    where: !r PARAMCD == \"SYSBP\"",
    if (arrange) "    arrange: [AVISIT]",
    if (then) "    then: !r dplyr::mutate(VISL = ifelse(AVISIT == \"BASELINE\", \"Base\", AVISIT))",
    "analysis:", "  - id: BIGN", "    method: categorical", "    data: adsl_saf", "    variables: [TRT01A]",
    "  - id: SYSBP", "    method: continuous", "    data: advs_saf",
    paste0("    by: [", if (then) "VISL, ", "AVISIT]"), "    variables: [AVAL]", "    statistics: ['N', mean]")
}

op_code <- function(lines) {
  d <- withr::local_tempdir(.local_envir = parent.frame())
  bds_study(d)
  writeLines(lines, file.path(d, "spec", "outputs", "T-9.yml"))
  list(d = d, code = paste(suppressMessages(tfl_ard_code(tfl_read_study_spec(d), output_id = "T-9",
                                                          save = FALSE, part = "all")), collapse = "\n"))
}

test_that("a data row's `then` never sees a factor the step made; the variables it makes are ordered", {
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  r <- op_code(op_then(then = TRUE))
  ard <- suppressMessages(tfl_build_ard(tfl_read_study_spec(r$d), dir = r$d, output_id = "T-9", save = FALSE))
  a <- as.data.frame(ard)
  s <- a[a$variable %in% "AVAL" & a$stat_name == "N", ]
  visl <- unique(vapply(s$group1_level, function(z) as.character(z[[1L]]), ""))
  # the relabelled visits are text, not factor codes
  expect_true("Base" %in% visl)
  expect_false(any(grepl("^[0-9]+$", visl)))
  # the step comes after `then` (nothing before it: no arrange on the variable)
  expect_false(grepl("order_levels(c(\"AVISIT\"), one_to_one = TRUE)", sub("(?s)^.*?advs_saf <-", "", r$code, perl = TRUE) |>
                       (\(z) sub("(?s)mutate\\(VISL.*$", "", z, perl = TRUE))(), fixed = TRUE))
  expect_match(r$code, "mutate\\(VISL[^|]*\\) \\|>\\s+order_levels\\(c\\(\"VISL\", \"AVISIT\"\\), one_to_one = TRUE\\)", perl = TRUE)
})

test_that("arrange and `then` on an ordered variable: order, arrange, text again, then, order again", {
  skip_if_not_installed("haven")
  r <- op_code(op_then(then = TRUE, arrange = TRUE))
  at <- function(p) regexpr(p, r$code, fixed = TRUE)[[1L]]
  first <- at("order_levels(\"AVISIT\", one_to_one = TRUE)")
  arr <- at("arrange(AVISIT)")
  txt <- at("order_levels(\"AVISIT\", back_to_text = TRUE)")
  thn <- at("mutate(VISL")
  again <- at("order_levels(c(\"VISL\", \"AVISIT\"), one_to_one = TRUE)")
  prog <- substring(r$code, regexpr("advs_saf <- ", r$code, fixed = TRUE), regexpr("advs_saf <- ", r$code, fixed = TRUE) + 900L)
  expect_true(all(c(first, arr, txt, thn, again) > 0L), info = prog)
  expect_true(first < arr && arr < txt && txt < thn && thn < again, info = prog)
  # no `then`: as before (the step once, no text step)
  r2 <- op_code(op_then(then = FALSE, arrange = TRUE))
  prog2 <- sub("(?s)# ---- analyses.*$", "", sub("(?s)^.*?advs_saf <- ", "", r2$code, perl = TRUE), perl = TRUE)
  expect_false(grepl("back_to_text", prog2, fixed = TRUE))
  expect_identical(lengths(regmatches(prog2, gregexpr("one_to_one = TRUE", prog2, fixed = TRUE))), 1L)
})

test_that("order_levels(back_to_text): only the variables the step ordered are text again", {
  e <- op_env()
  d <- data.frame(AVISIT = c("Week 4", "Baseline", "Week 12"), AVISITN = c(4, 0, 12),
                  SEX = factor(c("F", "M", "F")), stringsAsFactors = FALSE)
  d <- e$order_levels(d, c("AVISIT", "SEX"), one_to_one = TRUE)
  expect_true(is.factor(d$AVISIT))
  d <- dplyr::arrange(d, AVISIT)
  t <- e$order_levels(d, c("AVISIT", "SEX"), back_to_text = TRUE)
  expect_identical(t$AVISIT, c("Baseline", "Week 4", "Week 12"))
  expect_true(is.factor(t$SEX))
})

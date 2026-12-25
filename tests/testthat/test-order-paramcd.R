# tflspec#1462 / SR1377: PARAMCD follows PARAMN (ADaM's partner of the
# parameter code), like PARAM; one place says which column is a variable's partner.

op_env <- function() {
  e <- new.env()
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = e)
  e
}

test_that("the partner of a variable: its name and N; PARAMCD's is PARAMN", {
  expect_identical(tflspec:::.partner_name(c("AVISIT", "PARAMCD", "PARAM", "TRT01A")),
                   c("AVISITN", "PARAMN", "PARAMN", "TRT01AN"))
  e <- op_env()
  expect_identical(e$.partner_name("PARAMCD"), "PARAMN")
  expect_identical(e$.partner_name("AVISIT"), "AVISITN")
})

test_that("SR1377 order_levels(): PARAMCD in PARAMN's order, named or as an arm-less category", {
  e <- op_env()
  d <- data.frame(PARAMCD = c("HGB", "ALT", "AST", "ALT"), PARAMN = c(3, 1, 2, 1), stringsAsFactors = FALSE)
  expect_identical(levels(e$order_levels(d, "PARAMCD")$PARAMCD), c("ALT", "AST", "HGB"))
  d$PARAMN <- c(1, 3, 2, 3)
  expect_identical(levels(e$order_levels(d, "PARAMCD", one_to_one = TRUE)$PARAMCD), c("HGB", "AST", "ALT"))
})

test_that("PARAMN with two numbers for a code: today's order and the message", {
  e <- op_env()
  d <- data.frame(PARAMCD = c("HGB", "ALT", "AST", "ALT"), PARAMN = c(3, 1, 2, 4), stringsAsFactors = FALSE)
  expect_message(r <- e$order_levels(d, "PARAMCD", one_to_one = TRUE), "PARAMCD is not put in the order of PARAMN")
  expect_identical(r$PARAMCD, d$PARAMCD)
})

test_that("a lab table's blocks by PARAMCD are in PARAMN's order; the check names a partner not one to one", {
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  d <- withr::local_tempdir()
  dir.create(file.path(d, "adam"), recursive = TRUE)
  lb <- tflspec::adlb
  lb <- lb[lb$PARAMCD %in% c("ALT", "AST", "HGB"), ]
  lb$PARAMN <- c(ALT = 3, AST = 2, HGB = 1)[lb$PARAMCD]
  for (x in list(list("adsl", tflspec::adsl), list("adlb", lb))) {
    haven::write_xpt(tflspec:::.ai_chr(x[[2L]]), file.path(d, "adam", paste0(x[[1L]], ".xpt")))
  }
  .test_study_init(d, adam = "adam", study_id = "PC-1")
  copy_series_templates(d, series = "tflspec_v1")
  writeLines(c("spec_version: 3", "id: T-9", "kind: table", "label: Lab by parameter",
               "template:", "  name: [tflspec_v1/page_standard, tflspec_v1/style_table]",
               "data:", "  - id: adsl_saf", "    from: ADSL", "    population: SAF",
               "  - id: adlb_saf", "    from: ADLB", "    subjects_in: adsl_saf",
               "analysis:", "  - id: BIGN", "    method: categorical", "    data: adsl_saf", "    variables: [TRT01A]",
               "  - id: LAB", "    method: continuous", "    data: adlb_saf", "    by: [PARAMCD]",
               "    variables: [AVAL]", "    statistics: ['N', mean]"),
             file.path(d, "spec", "outputs", "T-9.yml"))
  a <- as.data.frame(suppressMessages(tfl_build_ard(tfl_read_study_spec(d), dir = d, output_id = "T-9", save = FALSE)))
  s <- a[a$variable %in% "AVAL" & a$stat_name == "N", ]
  expect_identical(unique(vapply(s$group1_level, function(z) as.character(z[[1L]]), "")), c("HGB", "AST", "ALT"))
  # a code with two numbers: the check says so, for the variable the report shows
  lb$PARAMN[lb$PARAMCD == "AST"][1L] <- 9
  haven::write_xpt(tflspec:::.ai_chr(lb), file.path(d, "adam", "adlb.xpt"))
  ck <- suppressMessages(suppressWarnings(tfl_check_spec(d)))
  row <- ck[ck$item == "data ADLB PARAMCD", , drop = FALSE]
  expect_identical(nrow(row), 1L)
  expect_match(row$message, "not one to one", fixed = TRUE)
})

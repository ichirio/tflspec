# The missing row of a nested variable (a variable under one level of another,
# `nest`): it counts the subjects of the parent's level whose own value is
# missing, and only them.  No `nest`: nothing changes.

item_spec <- function(r, extra = list()) {
  sp <- tfl_ard_spec(exact_spec(r))
  for (k in names(extra)) sp$analyses[[k]] <- extra[[k]]
  sp
}

nest_data <- function(blank = FALSE) {
  adam <- exact_data()
  a <- adam$ADSL
  a$EOSSTT <- ifelse(seq_len(nrow(a)) %% 3L == 0L, "DISCONTINUED", "ONGOING")
  a$DCSREAS <- ifelse(a$EOSSTT == "DISCONTINUED", "DEATH", NA_character_)
  if (blank) a$DCSREAS[which(a$EOSSTT == "DISCONTINUED")[1L]] <- NA_character_
  adam$ADSL <- a
  adam
}

nest_spec <- function(under = "DCSREAS = EOSSTT: DISCONTINUED") {
  item_spec(
    list(method = "categorical", population_id = "SAF", by = "TRTA", variables = "EOSSTT | DCSREAS"),
    c(list(missing_row = "TRUE"), if (!is.null(under)) list(missing_under = under)))
}

nest_missing_n <- function(adam, under) {
  dir <- exact_dir(adam)
  on.exit(unlink(dir, recursive = TRUE))
  ard <- suppressMessages(tfl_build_ard(nest_spec(under), dir = dir, output_id = "T", save = FALSE))
  one <- function(x) vapply(x, function(z) if (length(z)) as.character(z[[1L]]) else NA_character_, "")
  v <- one(ard$variable); lv <- one(ard$variable_level); st <- one(ard$stat_name)
  n <- vapply(ard$stat, function(z) if (length(z)) as.numeric(z[[1L]]) else NA_real_, 0)
  list(n = sum(n[v %in% "DCSREAS" & lv %in% "Missing" & st %in% "n"], na.rm = TRUE),
       levels = unique(lv[v %in% "DCSREAS"]))
}

test_that("level_rows() and missing_level(only =): the parent's level by code or by label, the missing row of that level only", {
  e <- new.env()
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = e)
  parent <- factor(c("DISCONTINUED", "ONGOING", "DISCONTINUED", "ONGOING"))
  expect_identical(e$level_rows(parent, "DISCONTINUED"), c(TRUE, FALSE, TRUE, FALSE))
  # (the table's label of a code: the study's list, code as name)
  expect_identical(e$level_rows(parent, "Discontinued", c(DISCONTINUED = "Discontinued", ONGOING = "Ongoing")),
                   c(TRUE, FALSE, TRUE, FALSE))
  expect_identical(e$level_rows(parent, "Discontinued"), rep(FALSE, 4L))
  why <- c("DEATH", NA, NA, NA)
  got <- e$missing_level(why, "Missing", only = e$level_rows(parent, "DISCONTINUED"))
  expect_identical(as.character(got), c("DEATH", NA, "Missing", NA))
  expect_identical(levels(got), c("DEATH", "Missing"))
  # no subject of the level has a missing value: the value as it is, no level
  full <- c("DEATH", NA, "DEATH", NA)
  expect_identical(e$missing_level(full, "Missing", only = e$level_rows(parent, "DISCONTINUED")), full)
  # without `only` as before
  expect_identical(as.character(e$missing_level(why)), c("DEATH", "Missing", "Missing", "Missing"))
})

test_that("the item's missing_under writes `only =` for the nested variable alone; none: the line as before", {
  skip_if_not_installed("cards")
  flat <- function(sp) gsub("\\s+", " ", paste(tfl_ard_code(sp, output_id = "T", save = FALSE), collapse = "\n"))
  txt <- flat(nest_spec())
  expect_match(txt, "DCSREAS = missing_level( DCSREAS, \"Missing\", in_group(TRTA), only = level_rows(EOSSTT, \"DISCONTINUED\") )",
               fixed = TRUE)
  expect_false(grepl("EOSSTT = missing_level( EOSSTT, \"Missing\", in_group(TRTA), only", txt, fixed = TRUE))
  plain <- flat(nest_spec(NULL))
  expect_false(grepl("only = level_rows(", plain, fixed = TRUE))
})

test_that("the parent's level as the table prints it becomes the code the data hold", {
  a <- data.frame(output_id = "T", missing_under = c("DCSREAS = EOSSTT: Discontinued", "DCSREAS = EOSSTT: ONGOING", NA),
                  stringsAsFactors = FALSE)
  lists <- list(EOSSTT = c(DISCONTINUED = "Discontinued", ONGOING = "Ongoing"))
  got <- .missing_under_codes(a, lists)
  expect_identical(got, c("DCSREAS = EOSSTT: DISCONTINUED", "DCSREAS = EOSSTT: ONGOING", NA))
  # the report's own list goes before the study's
  own <- data.frame(output_id = c("T", "U"), variable = "EOSSTT", value = c("DISCONTINUED", "ONGOING"),
                    label = "Stopped", stringsAsFactors = FALSE)
  b <- data.frame(output_id = "T", missing_under = "DCSREAS = EOSSTT: Stopped", stringsAsFactors = FALSE)
  expect_identical(.missing_under_codes(b, lists, own), "DCSREAS = EOSSTT: DISCONTINUED")
  # no list for the parent: the text is the code
  expect_identical(.missing_under_codes(a, list()), a$missing_under)
})

test_that("SR1462: the ARD counts the subjects of the parent's level with no value, and only them", {
  skip_if_not_installed("cards")
  # a reason blanked for one discontinued subject: one in the missing row (the ongoing ones are not)
  blank <- nest_missing_n(nest_data(blank = TRUE), "DCSREAS = EOSSTT: DISCONTINUED")
  expect_equal(blank$n, 1)
  # without `nest`: the ongoing subjects count too
  old <- nest_missing_n(nest_data(blank = TRUE), NULL)
  expect_gt(old$n, 1L)
  # every discontinued subject has a reason: no missing row at all
  full <- nest_missing_n(nest_data(), "DCSREAS = EOSSTT: DISCONTINUED")
  expect_false("Missing" %in% full$levels)
})

test_that("SR1462: a report with `nest` and no missing value gives the ARD it gave without it", {
  skip_if_not_installed("cards")
  adam <- nest_data()
  adam$ADSL$DCSREAS[is.na(adam$ADSL$DCSREAS)] <- "NOT DISCONTINUED"
  dir <- exact_dir(adam)
  on.exit(unlink(dir, recursive = TRUE))
  build <- function(under) as.data.frame(suppressMessages(
    tfl_build_ard(nest_spec(under), dir = dir, output_id = "T", save = FALSE)))
  expect_identical(build("DCSREAS = EOSSTT: DISCONTINUED"), build(NULL))
})

nest_study <- function() {
  d <- file.path(withr::local_tempdir(.local_envir = parent.frame()), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  haven::write_xpt(tflspec:::.ai_chr(tflspec::adsl), file.path(d, "adam", "adsl.xpt"))
  .test_study_init(d, adam = "adam", study_id = "NM-1")
  copy_series_templates(d, series = "tflspec_v1")
  o <- tfl_set_report_set(spec_output("table", "T-NM", label = "Disposition",
    ard = list(analysis_data = list(list(id = "adsl_sub", from = "ADSL", population = "SAF")),
               analyses = list(list(id = "DCS", method = "cards::ard_tabulate", data = "adsl_sub",
                                    by = "TRT01A", variables = "DCSREAS", missing_row = TRUE,
                                    missing_under = "DCSREAS = EOSSTT: DISCONTINUED"))),
    content = list(tfl_item("table_plan", list(cols = "TRT01A")))), "SAF")
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-NM.yml"))
  d
}

test_that("SR1462: the parent's level by the label of the report's own code list: the missing row is there", {
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  d <- nest_study()
  f <- file.path(d, "adam", "adsl.xpt")
  a <- haven::read_xpt(f)
  a$DCSREAS[which(a$SAFFL == "Y" & a$EOSSTT == "DISCONTINUED")[1L]] <- ""
  haven::write_xpt(a, f)
  o <- file.path(d, "spec", "outputs", "T-NM.yml")
  y <- sub("EOSSTT: DISCONTINUED", "EOSSTT: Stopped", readLines(o), fixed = TRUE)
  writeLines(c(y, "codelists:", "  EOSSTT:", "    - {value: DISCONTINUED, label: Stopped}",
               "    - {value: ONGOING, label: Ongoing}"), o)
  ard <- as.data.frame(suppressMessages(suppressWarnings(
    tfl_build_ard(tfl_read_study_spec(d), dir = d, output_id = "T-NM", save = FALSE))))
  level <- vapply(ard$variable_level, function(z) if (length(z)) as.character(z[[1L]]) else NA_character_, "")
  expect_identical(sum(as.numeric(unlist(ard$stat[level %in% "Missing" & ard$stat_name %in% "n"]))), 1)
})

nest_df <- function(outside = FALSE) {
  df <- data.frame(USUBJID = paste0("S", 1:4), SAFFL = "Y",
                   TRT01A = c("Drug X", "Placebo", "Drug X", "Placebo"),
                   EOSSTT = c("DISCONTINUED", "DISCONTINUED", "ONGOING", "ONGOING"),
                   DCSREAS = c("DEATH", "DEATH", NA, NA), stringsAsFactors = FALSE)
  if (outside) df$DCSREAS[3] <- "DEATH"
  df
}

test_that("SR1463: tfl_check_spec(adam = ): a value outside the parent's level is a note, nothing else changes", {
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  d <- nest_study()
  base <- check_spec_no_cl(d, "T-NM", adam = FALSE)
  # no subject outside the level has a value: no row
  expect_identical(check_spec_no_cl(d, "T-NM", adam = list(ADSL = nest_df())), base)
  p <- check_spec_no_cl(d, "T-NM", adam = list(ADSL = nest_df(outside = TRUE)))
  n <- p[grepl("outside EOSSTT", p$message, fixed = TRUE), ]
  expect_identical(nrow(n), 1L)
  expect_identical(n$level, "note")
  expect_identical(n$output_id, "T-NM")
  expect_match(n$message, "1 subject of ADSL has a value of DCSREAS outside EOSSTT = DISCONTINUED (S3: DEATH)", fixed = TRUE)
  expect_match(n$message, "values are counted as they are", fixed = TRUE)
  expect_identical(nrow(p), nrow(base) + 1L)
})

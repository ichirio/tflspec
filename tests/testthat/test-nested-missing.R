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
  ard <- as.data.frame(ard)
  m <- ard[ard$variable == "DCSREAS" & ard$variable_level %in% "Missing" & ard$stat_name == "n", ]
  list(n = sum(unlist(m$stat)), levels = unique(unlist(ard$variable_level[ard$variable == "DCSREAS"])))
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
  txt <- paste(tfl_ard_code(nest_spec(), output_id = "T", save = FALSE), collapse = "\n")
  expect_match(txt, "DCSREAS = missing_level(DCSREAS, \"Missing\", in_group(TRTA), only = level_rows(EOSSTT, \"DISCONTINUED\"))",
               fixed = TRUE)
  expect_match(txt, "EOSSTT = missing_level(EOSSTT, \"Missing\", in_group(TRTA))", fixed = TRUE)
  plain <- paste(tfl_ard_code(nest_spec(NULL), output_id = "T", save = FALSE), collapse = "\n")
  expect_false(grepl("level_rows", plain, fixed = TRUE))
  expect_match(plain, "DCSREAS = missing_level(DCSREAS, \"Missing\", in_group(TRTA))", fixed = TRUE)
})

test_that("the parent's level as the table prints it becomes the code the data hold", {
  a <- data.frame(output_id = "T", missing_under = c("DCSREAS = EOSSTT: Discontinued", "DCSREAS = EOSSTT: ONGOING", NA),
                  stringsAsFactors = FALSE)
  lists <- list(EOSSTT = c(DISCONTINUED = "Discontinued", ONGOING = "Ongoing"))
  got <- .missing_under_codes(a, lists)
  expect_identical(got, c("DCSREAS = EOSSTT: DISCONTINUED", "DCSREAS = EOSSTT: ONGOING", NA))
  # no list for the parent: the text is the code
  expect_identical(.missing_under_codes(a, list()), a$missing_under)
})

test_that("the ARD counts the subjects of the parent's level with no value, and only them", {
  skip_if_not_installed("cards")
  # a reason blanked for one discontinued subject: one in the missing row (the ongoing ones are not)
  blank <- nest_missing_n(nest_data(blank = TRUE), "DCSREAS = EOSSTT: DISCONTINUED")
  expect_identical(blank$n, 1L)
  # without `nest`: the ongoing subjects count too
  old <- nest_missing_n(nest_data(blank = TRUE), NULL)
  expect_gt(old$n, 1L)
  # every discontinued subject has a reason: no missing row at all
  full <- nest_missing_n(nest_data(), "DCSREAS = EOSSTT: DISCONTINUED")
  expect_false("Missing" %in% full$levels)
})

test_that("a report with `nest` and no missing value gives the ARD it gave without it", {
  skip_if_not_installed("cards")
  adam <- nest_data()
  adam$ADSL$DCSREAS[is.na(adam$ADSL$DCSREAS)] <- "NOT DISCONTINUED"
  dir <- exact_dir(adam)
  on.exit(unlink(dir, recursive = TRUE))
  build <- function(under) as.data.frame(suppressMessages(
    tfl_build_ard(nest_spec(under), dir = dir, output_id = "T", save = FALSE)))
  expect_identical(build("DCSREAS = EOSSTT: DISCONTINUED"), build(NULL))
})

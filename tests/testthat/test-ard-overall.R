# `analyses$overall`: the analysis again without its by, as cards' own
# overall rows (no group) -- what a table reads as its Total column (#212).

overall_spec <- function(rows) {
  S <- .ard_spec_sheets
  tfl_ard_spec(list(
    study = exact_sheet(list(list(key = "id", value = "USUBJID")), S$study),
    datasets = exact_sheet(list(list(dataset = "ADSL", path = "adam/ADSL.rds")),
                           S$datasets),
    populations = exact_sheet(list(list(population_id = "SAF", dataset = "ADSL",
                                        where = "SAFFL == \"Y\"")), S$populations),
    analyses = exact_sheet(lapply(rows, function(r) {
      r$output_id <- r$output_id %||% "T"
      r
    }), S$analyses)))
}

test_that("overall binds the call without its by under it: cards' overall rows", {
  skip_on_cran()
  skip_if_not_installed("cards")
  adam <- exact_data()
  dir <- exact_dir(adam)
  sp <- overall_spec(list(
    list(analysis_id = "SEX", method = "categorical", dataset = "ADSL",
         population_id = "SAF", by = "ARM", variables = "SEX",
         denominator = "population", overall = "TRUE")))
  txt <- paste(tfl_ard_code(sp, part = "body"), collapse = "\n")
  # each call piped from its data, the Total's said
  expect_match(txt, "# (and the Total column: the same call without `by`)", fixed = TRUE)
  # (a blank text value counted as missing, first)
  # (and the unused levels of a category with no code list dropped, after it)
  blank <- paste0("mutate(\n      across(where(is.character), ~ na_if(.x, \"\")),\n",
                  "      across(any_of(\"SEX\") & where(is.factor), droplevels)\n    ) |>")
  expect_match(txt, paste0(".ard_sex <- bind_rows(\n  adsl_sub |>\n    ", blank, "\n    ard_or_none(\n      ard_tabulate,\n      by = ARM,"),
               fixed = TRUE)
  # (the Total on the subjects of the groups only: a value of `by`, in its
  # data and its denominator)
  shown <- "filter(!is.na(ARM), !ARM %in% \"\")"
  expect_match(txt, paste0("),\n  adsl_sub |>\n    ", shown, " |>\n    ", blank,
                           "\n    ard_or_none(\n      ard_tabulate,\n      variables = SEX,"), fixed = TRUE)
  expect_match(txt, "denominator = filter(adsl_sub, !is.na(ARM), !ARM %in% \"\"),", fixed = TRUE)

  ard <- suppressMessages(tfl_build_ard(sp, dir = dir, save = FALSE))
  pop <- subset(adam$ADSL, SAFFL == "Y")
  hand <- dplyr::bind_rows(
    cards::ard_tabulate(pop, by = ARM, variables = SEX, denominator = pop),
    cards::ard_tabulate(pop, variables = SEX, denominator = pop))
  expect_identical(exact_numbers(ard), exact_numbers(hand))
  # the overall rows: no group, all the subjects
  all <- ard[is.na(ard$group1) & ard$stat_name == "n", ]
  expect_equal(sum(unlist(all$stat)), nrow(pop))
  expect_true(all(ard$analysis_id == "SEX"))
})

test_that("a blank or FALSE overall writes the program it wrote before", {
  skip_if_not_installed("cards")
  row <- list(analysis_id = "SEX", method = "categorical", dataset = "ADSL",
              population_id = "SAF", by = "ARM", variables = "SEX")
  before <- tfl_ard_code(overall_spec(list(row)), part = "body")
  # (a FALSE written is a change of the definition: its fingerprint only)
  no_fp <- function(x) sub("definition = \"[0-9a-f]+\"", "", x)
  expect_identical(no_fp(tfl_ard_code(overall_spec(list(c(row, overall = "FALSE"))),
                                      part = "body")), no_fp(before))
  expect_false(any(grepl("bind_rows(", before, fixed = TRUE)))
  # and its fingerprint: a column blank in every row does not count
  expect_identical(
    tfl_ard_spec_hash(overall_spec(list(row)), "T"),
    tfl_ard_spec_hash(overall_spec(list(c(row, overall = NA))), "T"))
})

test_that("a stack's overall is ard_stack(.overall = TRUE)", {
  skip_on_cran()
  skip_if_not_installed("cards")
  adam <- exact_data()
  dir <- exact_dir(adam)
  sp <- overall_spec(list(
    list(analysis_id = "DEMO", method = "cards::ard_stack", dataset = "ADSL",
         population_id = "SAF", by = "ARM", overall = "yes"),
    list(analysis_id = "CAT", parent = "DEMO", method = "categorical",
         variables = "SEX")))
  txt <- paste(tfl_ard_code(sp, part = "body"), collapse = "\n")
  expect_match(txt, "    .overall = TRUE\n  ) |>", fixed = TRUE)
  ard <- suppressMessages(tfl_build_ard(sp, dir = dir, save = FALSE))
  expect_true(any(is.na(ard$group1) & ard$variable == "SEX"))
})

test_that("SR1099: a stack's overall counts the subjects of the groups only, the groups' counts as they were", {
  skip_on_cran()
  skip_if_not_installed("cards")
  adam <- exact_data()
  adam$ADSL$ARM[which(adam$ADSL$SAFFL == "Y")[1:5]] <- NA
  dir <- exact_dir(adam)
  sp <- overall_spec(list(
    list(analysis_id = "DEMO", method = "cards::ard_stack", dataset = "ADSL",
         population_id = "SAF", by = "ARM", overall = "yes"),
    list(analysis_id = "CAT", parent = "DEMO", method = "categorical",
         variables = "SEX")))
  txt <- paste(tfl_ard_code(sp, part = "body"), collapse = "\n")
  expect_match(txt, "filter(adsl_sub, !is.na(ARM), !ARM %in% \"\")", fixed = TRUE)
  ard <- suppressMessages(tfl_build_ard(sp, dir = dir, save = FALSE))
  pop <- subset(adam$ADSL, SAFFL == "Y")
  shown <- subset(pop, !is.na(ARM))
  num <- function(r) as.numeric(unlist(r$stat))
  sex <- ard[ard$variable == "SEX" & ard$stat_name %in% c("n", "N"), ]
  ov <- sex[is.na(sex$group1), ]
  expect_identical(unique(num(ov[ov$stat_name == "N", ])), as.numeric(nrow(shown)))
  expect_identical(sum(num(ov[ov$stat_name == "n", ])), as.numeric(nrow(shown)))
  # (the groups' counts as they were: the arm of each subject counted)
  grp <- sex[!is.na(sex$group1) & sex$stat_name == "n", ]
  hand <- table(shown$ARM, shown$SEX)
  expect_identical(sum(num(grp)), as.numeric(sum(hand)))
})

test_that("overall is checked: a by to leave out, its own row, a yes or no", {
  skip_if_not_installed("cards")
  msg <- function(rows) {
    e <- tryCatch(overall_spec(rows), error = function(e) conditionMessage(e))
    if (is.character(e)) e else ""
  }
  expect_match(msg(list(list(analysis_id = "A", method = "categorical",
                             dataset = "ADSL", variables = "SEX", overall = "TRUE"))),
               "without its `by`, and it has none", fixed = TRUE)
  expect_match(msg(list(list(analysis_id = "A", method = "categorical",
                             dataset = "ADSL", by = "ARM", variables = "SEX",
                             overall = "maybe"))),
               "`overall` is TRUE or FALSE", fixed = TRUE)
  expect_match(msg(list(
    list(analysis_id = "DEMO", method = "cards::ard_stack", dataset = "ADSL",
         by = "ARM"),
    list(analysis_id = "CAT", parent = "DEMO", method = "categorical",
         variables = "SEX", overall = "TRUE"))),
    "the overall is the parent's", fixed = TRUE)
  expect_match(msg(list(list(analysis_id = "A", method = "custom", by = "ARM",
                             code = "cards::ard_tabulate(data, variables = SEX)",
                             overall = "TRUE"))),
               "takes no `overall`", fixed = TRUE)
  expect_match(msg(list(list(analysis_id = "A", method = "cards::ard_stack",
                             dataset = "ADSL", by = "ARM", overall = "TRUE",
                             args = ".overall = TRUE"))),
               "`.overall` is given twice", fixed = TRUE)
})

# An ARD definition of ADSL and ADAE, its analyses' rows and their calls
# (ards: a call a row, its keys)
overall_spec2 <- function(rows, calls = list()) {
  S <- .ard_spec_sheets
  tfl_ard_spec(c(list(
    study = exact_sheet(list(list(key = "id", value = "USUBJID")), S$study),
    datasets = exact_sheet(list(list(dataset = "ADSL", path = "adam/ADSL.rds"),
                                list(dataset = "ADAE", path = "adam/ADAE.rds")),
                           S$datasets),
    populations = exact_sheet(list(list(population_id = "SAF", dataset = "ADSL",
                                        where = "SAFFL == \"Y\"")), S$populations),
    analyses = exact_sheet(lapply(rows, function(r) {
      r$output_id <- r$output_id %||% "T"
      r
    }), S$analyses)),
    if (length(calls)) list(ards = exact_sheet(lapply(calls, function(r) {
      r$output_id <- r$output_id %||% "T"
      r
    }), c(S$ards, "by", "variables")))))
}

test_that("a subjects analysis's overall: the subjects with a record of all the groups, over all the groups' subjects (#1147)", {
  skip_on_cran()
  skip_if_not_installed("cards")
  adam <- exact_data()
  dir <- exact_dir(adam)
  sp <- overall_spec2(list(
    list(analysis_id = "SER", method = "subjects", dataset = "ADAE",
         population_id = "SAF", where = "AESER == \"Y\"", by = "TRT01A",
         variables = "ANYSER", overall = "TRUE")))
  txt <- paste(tfl_ard_code(sp, part = "body"), collapse = "\n")
  # the subjects flagged once, then counted by the groups and without them
  expect_match(txt, "# (and the Total column: the same call without `by`)", fixed = TRUE)
  expect_match(txt, ".ard_ser_subjects <- ", fixed = TRUE)
  expect_match(txt, ".ard_ser <- bind_rows(\n  .ard_ser_subjects |>", fixed = TRUE)
  ard <- as.data.frame(suppressMessages(tfl_build_ard(sp, dir = dir, save = FALSE)))
  pop <- subset(adam$ADSL, SAFFL == "Y")
  ser <- unique(adam$ADAE$USUBJID[adam$ADAE$AESER %in% "Y"])
  stat <- function(rows, nm) as.numeric(unlist(rows$stat[rows$stat_name == nm]))
  # the overall rows: no group; n the subjects of all the groups with a
  # serious event, N every subject of the analysis set
  ov <- ard[is.na(ard$group1), ]
  expect_equal(stat(ov, "n"), sum(pop$USUBJID %in% ser))
  expect_equal(stat(ov, "N"), nrow(pop))
  expect_equal(stat(ov, "p"), sum(pop$USUBJID %in% ser) / nrow(pop))
  # each group's as before: the same rows as the call by the groups alone
  by_grp <- ard[!is.na(ard$group1), ]
  one <- overall_spec2(list(
    list(analysis_id = "SER", method = "subjects", dataset = "ADAE",
         population_id = "SAF", where = "AESER == \"Y\"", by = "TRT01A",
         variables = "ANYSER")))
  expect_identical(exact_numbers(by_grp),
                   exact_numbers(suppressMessages(tfl_build_ard(one, dir = dir, save = FALSE))))
  expect_true(all(ard$analysis_id == "SER"))
})

test_that("an item of calls: its overall is each call again without the item's by, the call's other by kept (#1147)", {
  skip_on_cran()
  skip_if_not_installed("cards")
  adam <- exact_data()
  dir <- exact_dir(adam)
  sp <- overall_spec2(
    list(list(analysis_id = "AG", method = "categorical", dataset = "ADSL",
              population_id = "SAF", by = "ARM", variables = "AGEGR1",
              denominator = "population", overall = "TRUE")),
    list(list(analysis_id = "AG", row = "1", by = "ARM | SEX", variables = "AGEGR1"),
         list(analysis_id = "AG", row = "2", variables = "SEX")))
  txt <- paste(tfl_ard_code(sp, part = "body"), collapse = "\n")
  # two calls and their two Totals, each a call of its own
  expect_identical(lengths(regmatches(txt, gregexpr("the Total column, a call again without ARM",
                                                    txt, fixed = TRUE))), 2L)
  expect_match(txt, "# AG: its 4 calls, one analysis", fixed = TRUE)
  ard <- suppressMessages(tfl_build_ard(sp, dir = dir, save = FALSE))
  pop <- subset(adam$ADSL, SAFFL == "Y")
  hand <- dplyr::bind_rows(
    cards::ard_tabulate(pop, by = c(ARM, SEX), variables = AGEGR1, denominator = pop),
    cards::ard_tabulate(pop, by = ARM, variables = SEX, denominator = pop),
    cards::ard_tabulate(pop, by = SEX, variables = AGEGR1, denominator = pop),
    cards::ard_tabulate(pop, variables = SEX, denominator = pop))
  keyed <- function(a) {
    v <- exact_numbers(a)
    sort(paste(names(v), v))
  }
  expect_identical(keyed(ard), keyed(hand))
  # the Total's percentages: over every subject of the analysis set
  ov <- as.data.frame(ard)
  ov <- ov[ov$variable == "SEX" & is.na(ov$group1) & ov$stat_name == "N", ]
  expect_true(all(as.numeric(unlist(ov$stat)) == nrow(pop)))
})
